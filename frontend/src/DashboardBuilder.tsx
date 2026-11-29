import {studioFetch as fetch} from './datasetStorage'
import { useEffect, useMemo, useRef, useState, type PointerEvent, type CSSProperties, type SetStateAction } from 'react'
import './DashboardBuilder.css'

type ChartType = 'bar' | 'stacked' | 'line' | 'area' | 'pie' | 'scatter' | 'kpi' | 'html' | 'slicer'
type Aggregation = 'sum' | 'average' | 'median' | 'min' | 'max'
type YAxisMode = 'count' | 'numeric'
type SortMode = 'label_asc' | 'value_desc' | 'value_asc'
type Filter = { column: string; value: string; values?: string[]; mode?: 'include' | 'exclude' }
type Tile = { id: string; type: ChartType; title: string; category: string; series: string;
  measures: string[]; yAxisMode: YAxisMode; tooltips: string[]; aggregation: Aggregation; filters: Filter[];
  htmlCode: string; color: string; showLabels: boolean; showLegend: boolean; topN: number; sort: SortMode;
  orientation: 'horizontal' | 'vertical'; background: string; fontSize: number; decimalPlaces: number; showGrid: boolean;
  showPoints: boolean; donut: boolean; lineWidth: number; pointSize: number; areaOpacity: number; donutSize: number; barThickness: number; scatterSize: number; kpiDecimals: number; kpiPrefix: string; kpiSuffix: string; slicerValues: string[]; slicerMode?: 'include' | 'exclude'; x: number; y: number; w: number; h: number }
type DashboardPage = { id: string; name: string; tiles: Tile[] }
type ProjectSnapshot = { name: string; pages: DashboardPage[]; pageId: string }
type Point = { label: string; series: string; measure: string; value: number; count: number; tooltip: string }
type ChartResponse = { status: string; points: Point[]; total_rows: number; group_count: number; error?: string }
type Props = { file: File; sheet: string; columns: string[]; columnTypes: Record<string, string>; totalRows: number }
const chartTypes: {type:ChartType; name:string; icon:string; description:string}[] = [
  {type:'bar',name:'Clustered bar',icon:'▥',description:'Side-by-side comparisons'},
  {type:'stacked',name:'Stacked bar',icon:'▤',description:'Show group composition'},
  {type:'line',name:'Line chart',icon:'⌁',description:'Multiple trend lines'},
  {type:'area',name:'Area chart',icon:'▰',description:'Filled time series'},
  {type:'pie',name:'Pie chart',icon:'◕',description:'One share of a whole'},
  {type:'scatter',name:'Scatter plot',icon:'⠿',description:'Two numerical measures'},
  {type:'kpi',name:'KPI card',icon:'123',description:'One aggregated measure'},
  {type:'html',name:'HTML visual',icon:'</>',description:'Custom HTML, CSS and JS'},
  {type:'slicer',name:'Slicer / Filter',icon:'☑',description:'Filter every chart with checkboxes'},
]
const htmlStarter = `<style>
  body { font-family: Arial, sans-serif; margin: 12px; color: #234155; }
  h3 { margin: 0 0 14px; font-size: 16px; }
  .bar { display: grid; grid-template-columns: 100px 1fr 65px; gap: 8px;
    align-items: center; margin: 8px 0; font-size: 12px; }
  .track { background: #e7f0f3; height: 15px; border-radius: 4px; }
  .fill { background: #1687a5; height: 100%; border-radius: 4px; }
  b { text-align: right; }
</style>
<h3>My custom visual</h3>
<div id="chart"></div>
<script>
  // Aggregated data from R. Never includes all original worksheet records.
  const points = window.dashboardData.points || [];
  const selected = points.slice(0, 12);
  const maximum = Math.max(1, ...selected.map(item => Math.abs(item.value)));
  const root = document.getElementById('chart');
  // Use textContent instead of inserting source labels as HTML.
  selected.forEach(item => {
    const row = document.createElement('div'); row.className = 'bar';
    const title = document.createElement('span'); title.textContent = item.label;
    const track = document.createElement('div'); track.className = 'track';
    const fill = document.createElement('div'); fill.className = 'fill';
    fill.style.width = (Math.abs(item.value) / maximum * 100) + '%';
    track.append(fill);
    const value = document.createElement('b'); value.textContent = item.value.toLocaleString();
    row.append(title, track, value); root.append(row);
  });
</script>`

const palette = ['#1687a5','#da8c30','#6e59ad','#22a183','#d35976','#304f80','#9a6e39','#7d9b37']
const pretty=(n:number)=>n.toLocaleString('en-MY',{maximumFractionDigits:2})
const chartNumber=(tile:Tile,n:number)=>Number.isFinite(n)?n.toLocaleString('en-MY',{minimumFractionDigits:tile.decimalPlaces,maximumFractionDigits:tile.decimalPlaces}):'—'
const short=(s:string,n=17)=>s.length>n?s.slice(0,n-1)+'…':s
const createId=()=>`${Date.now()}-${Math.random().toString(36).slice(2,10)}`
const str=(x:unknown)=>typeof x==='string'?x:''
function normalizedTile(x:Partial<Tile>, fallback:string, firstNumeric:string):Tile {
  const type=chartTypes.some(c=>c.type===x.type)?x.type!:'bar'
  const previousAggregation=String(x.aggregation ?? 'count')
  const mode: YAxisMode = x.yAxisMode === 'numeric' || x.yAxisMode === 'count'
    ? x.yAxisMode : previousAggregation === 'count' ? 'count' : 'numeric'
  const numericAggregation:Aggregation = ['sum','average','median','min','max'].includes(previousAggregation)
    ? previousAggregation as Aggregation : 'sum'
  const legacyMeasure = (x as Partial<Tile> & {measure?:unknown}).measure
  const rawMeasures = Array.isArray(x.measures) ? x.measures
    : typeof legacyMeasure === 'string' ? [legacyMeasure] : [firstNumeric]
  const measures = Array.from(new Set(rawMeasures.filter((v):v is string=>typeof v==='string' && v.length>0))).slice(0,4)
  return { id:str(x.id)||createId(), type,
    title:str(x.title)||chartTypes.find(c=>c.type===type)!.name,
    category:str(x.category)||fallback, series:str(x.series),
    measures, yAxisMode:type==='scatter'?'numeric':mode,
    tooltips:Array.isArray(x.tooltips)?x.tooltips.filter(v=>typeof v==='string'):[],
    aggregation:numericAggregation,
    filters:Array.isArray(x.filters)?x.filters.filter(v=>typeof v.column==='string').map(v=>({column:v.column,value:str(v.value), values:Array.isArray(v.values)?v.values.filter(a=>typeof a==='string'):[],mode:v.mode==='exclude'?'exclude':'include'})):[],
    htmlCode:typeof x.htmlCode==='string'?x.htmlCode:htmlStarter,
    color:str(x.color)||palette[0], showLabels:x.showLabels!==false, showLegend:x.showLegend!==false,
    topN:Math.min(100,Math.max(3,Number(x.topN)||15)),
    sort:x.sort==='value_desc'||x.sort==='value_asc'?x.sort:'label_asc',
    orientation:x.orientation==='vertical'?'vertical':'horizontal',
    background:typeof x.background==='string' && /^#[0-9a-fA-F]{6}$/.test(x.background)?x.background:'#ffffff',
    fontSize:Math.min(16,Math.max(10,Number(x.fontSize)||11)),
    decimalPlaces:Number.isFinite(x.decimalPlaces)?Math.min(8,Math.max(0,Math.round(Number(x.decimalPlaces)))):2, showGrid:x.showGrid!==false,
    showPoints:x.showPoints!==false,donut:x.donut===true,
    lineWidth:Math.min(10,Math.max(1,Number(x.lineWidth)||3)),
    pointSize:Math.min(12,Math.max(1,Number(x.pointSize)||4)),
    areaOpacity:Number.isFinite(x.areaOpacity)?Math.min(1,Math.max(0,Number(x.areaOpacity))):.16,
    donutSize:Number.isFinite(x.donutSize)?Math.min(75,Math.max(10,Number(x.donutSize))):48,
    barThickness:Number.isFinite(x.barThickness)?Math.min(100,Math.max(20,Number(x.barThickness))):80,
    scatterSize:Number.isFinite(x.scatterSize)?Math.min(16,Math.max(2,Number(x.scatterSize))):5,
    kpiDecimals:Number.isFinite(x.kpiDecimals)?Math.min(6,Math.max(0,Number(x.kpiDecimals))):2,
    kpiPrefix:str(x.kpiPrefix).slice(0,20),kpiSuffix:str(x.kpiSuffix).slice(0,20),
    slicerValues:Array.isArray(x.slicerValues)?x.slicerValues.filter(v=>typeof v==='string'):[],
    slicerMode:x.slicerMode==='exclude'?'exclude':'include',
    x:Number.isFinite(x.x)?Math.max(0,Number(x.x)):16,y:Number.isFinite(x.y)?Math.max(0,Number(x.y)):16,
    w:Number.isFinite(x.w)?Math.max(280,Number(x.w)):460,
    h:Number.isFinite(x.h)?Math.max(190,Number(x.h)):335 }
}
// HTML is isolated in an opaque-origin sandbox. The CSP disables network access,
// external scripts, forms and parent-window access. Only inline HTML/CSS/JS is allowed.
function HTMLVisual({code,data,loading,error}:{code:string;data:ChartResponse|null;loading:boolean;error:string}) {
  const doc=useMemo(()=>{
    const payload=JSON.stringify({points:data?.points??[],total_rows:data?.total_rows??0,group_count:data?.group_count??0})
      .replace(/</g,'\\u003c').replace(/>/g,'\\u003e').replace(/&/g,'\\u0026')
    return `<!doctype html><html><head><meta charset="utf-8"><meta http-equiv="Content-Security-Policy" content="default-src 'none'; img-src data:; style-src 'unsafe-inline'; script-src 'unsafe-inline'; connect-src 'none'; form-action 'none'; base-uri 'none'"></head><body><script>window.dashboardData=${payload};</script>${code}</body></html>`
  },[code,data])
  if(loading)return <p className="builder-empty-chart">Calculating data for HTML visual in R…</p>
  if(error)return <p role="alert" className="builder-empty-chart">{error}</p>
  return <iframe title="Sandboxed custom HTML visual" sandbox="allow-scripts" referrerPolicy="no-referrer" srcDoc={doc} className="builder-html-frame" />
}
function ValueCheckboxes({values,checked,onChange,emptyText='No values available',limit=80}:{values:string[];checked:string[];onChange:(items:string[])=>void;emptyText?:string;limit?:number}) {
  const [search,setSearch]=useState('')
  const visible=useMemo(()=>values.filter(v=>v.toLowerCase().includes(search.toLowerCase())).slice(0,limit),[values,search,limit])
  const changeOne=(value:string,enabled:boolean)=>onChange(enabled?Array.from(new Set([...checked,value])):checked.filter(v=>v!==value))
  return <div className="builder-v6-check-root">
    <div className="builder-v6-check-actions"><button type="button" onClick={()=>onChange(Array.from(new Set([...checked,...visible])))} disabled={!visible.length}>Select shown</button><button type="button" onClick={()=>onChange([])} disabled={!checked.length}>Clear</button></div>
    <input aria-label="Search filter values" type="search" placeholder="Search values…" value={search} onChange={e=>setSearch(e.target.value)}/>
    <div className="builder-v6-check-list">{visible.length ? visible.map(v=><label key={v}><input type="checkbox" checked={checked.includes(v)} onChange={e=>changeOne(v,e.target.checked)}/><span title={v}>{v}</span></label>):<small>{emptyText}</small>}</div>
    <small>{checked.length ? `${checked.length} selected` : 'All values (no filter)'}{values.length>limit?' · Search to see more':''}</small>
  </div>
}
function SlicerView({tile,values,onChange,onModeChange}:{tile:Tile;values:string[]|undefined;onChange:(selected:string[])=>void;onModeChange:(mode:'include'|'exclude')=>void}) {
  return <div className="builder-v6-slicer"><div className="builder-v6-slicer-label">{tile.category || 'Choose a column in Build settings'}</div>
    <div className="builder-exclude-mode" role="group" aria-label="Slicer filter behavior"><button type="button" aria-pressed={tile.slicerMode!=='exclude'} className={tile.slicerMode!=='exclude'?'active':''} onClick={()=>onModeChange('include')}>Include</button><button type="button" aria-pressed={tile.slicerMode==='exclude'} className={tile.slicerMode==='exclude'?'active':''} onClick={()=>onModeChange('exclude')}>Exclude</button></div>
    {!tile.category?<p className="builder-empty-chart">Choose a worksheet column to filter.</p>:
    !values?<p className="builder-empty-chart">Loading choices from R…</p>:<ValueCheckboxes values={values} checked={tile.slicerValues} onChange={onChange} limit={150}/>}
  </div>
}
function VerticalBarChart({tile,labels,metricIds,lookup,colors,tooltip,onCrossFilter,activeCrossFilter}:{tile:Tile;labels:string[];metricIds:string[];lookup:Map<string,Point>;colors:string[];tooltip:(p:Point|undefined)=>string;onCrossFilter?:(value:string)=>void;activeCrossFilter?:string}) {
  const crowded=labels.length>10 || metricIds.length>2
  const W=780,H=310,L=64,R=15,T=crowded?90:42,B=75,plotW=W-L-R,plotH=H-T-B
  const getValue=(label:string,id:string)=>lookup.get(label+'\u001f'+id)?.value??0
  const all=labels.flatMap(l=>metricIds.map(id=>getValue(l,id)))
  const posMax=tile.type==='stacked'?Math.max(0,...labels.map(l=>metricIds.reduce((sum,id)=>sum+Math.max(0,getValue(l,id)),0))):Math.max(0,...all)
  const negMin=tile.type==='stacked'?Math.min(0,...labels.map(l=>metricIds.reduce((sum,id)=>sum+Math.min(0,getValue(l,id)),0))):Math.min(0,...all)
  const span=posMax-negMin||1
  const py=(v:number)=>T+(posMax-v)/span*plotH
  const zeroY=py(0),cell=plotW/Math.max(1,labels.length),groupW=Math.min(cell*(tile.barThickness/100),85)
  return <div className="builder-v6-vertical-root"><svg viewBox={`0 0 ${W} ${H}`} role="img" aria-label="Vertical bar chart">
    {tile.showGrid && Array.from({length:5},(_,i)=>negMin+span*i/4).map((v,i)=><g key={i}><line x1={L} x2={W-R} y1={py(v)} y2={py(v)} stroke="#e3edf2"/><text x={L-7} y={py(v)+4} textAnchor="end" fontSize={tile.fontSize-1} fill="#648198">{chartNumber(tile,v)}</text></g>)}
    <line x1={L} x2={W-R} y1={zeroY} y2={zeroY} stroke="#849dad"/>
    {labels.map((label,i)=>{const center=L+cell*(i+.5),xStart=center-groupW/2
      let plus=0,minus=0
      return <g key={label}>
        {metricIds.map((id,k)=>{const p=lookup.get(label+'\u001f'+id);if(!p)return null
          const v=p.value
          let y,h,x,w
          if(tile.type==='stacked'){
            const prior=v>=0?plus:minus,next=prior+v;if(v>=0)plus=next;else minus=next
            y=Math.min(py(prior),py(next));h=Math.max(1,Math.abs(py(prior)-py(next)));x=xStart;w=groupW
          }else{
            w=groupW/Math.max(1,metricIds.length);x=xStart+k*w;y=Math.min(py(v),zeroY);h=Math.max(1,Math.abs(py(v)-zeroY))
          }
          return <g key={id}><rect onClick={e=>{e.stopPropagation(); onCrossFilter?.(label)}} style={{cursor:'pointer',opacity:activeCrossFilter && activeCrossFilter!==label?.4:1}} x={x+1} y={y} width={Math.max(2,w-2)} height={h} fill={colors[k%colors.length]} rx={Math.min(6,Math.max(0,w/8))}><title>{tooltip(p)}</title></rect>{tile.showLabels&&<text x={x+w/2} y={v>=0?Math.max(12,y-7):Math.min(H-B-5,y+h+13)} transform={crowded?`rotate(-55 ${x+w/2} ${v>=0?Math.max(12,y-7):Math.min(H-B-5,y+h+13)})`:undefined} textAnchor={crowded?'start':'middle'} fill="#243f52" fontWeight="600" fontSize={Math.max(8,tile.fontSize-2)}>{chartNumber(tile,v)}</text>}</g>
        })}
        <text transform={`translate(${center},${H-B+12}) rotate(35)`} textAnchor="start" fontSize={tile.fontSize-1} fill="#61788a">{short(label,15)}</text>
      </g>
    })}
  </svg>{tile.showLegend&&metricIds.length>1&&<div className="builder-v3-legend">{metricIds.map((id,i)=><span key={id}><i style={{background:colors[i%colors.length]}}/>{short(id,26)}</span>)}</div>}</div>
}
function ChartPlot({tile,data,loading,error,onCrossFilter,activeCrossFilter}:{tile:Tile;data:ChartResponse|null;loading:boolean;error:string;onCrossFilter?:(value:string)=>void;activeCrossFilter?:string}){
  const chartColors=useMemo(()=>[tile.color,...palette.filter(c=>c!==tile.color)],[tile.color])
  const points=useMemo(()=>Array.isArray(data?.points)?data.points:[],[data])
  const metricIds=useMemo(()=>Array.from(new Set(points.map(p=>p.measure+' • '+p.series))),[points])
  const labels=useMemo(()=>{
    const groups=Array.from(new Set(points.map(p=>p.label)))
    if(tile.sort==='label_asc'||tile.type==='line'||tile.type==='area')groups.sort((a,b)=>a.localeCompare(b,undefined,{numeric:true}))
    else {const totals=new Map<string,number>();points.forEach(p=>totals.set(p.label,(totals.get(p.label)||0)+p.value));groups.sort((a,b)=>tile.sort==='value_asc'?(totals.get(a)||0)-(totals.get(b)||0):(totals.get(b)||0)-(totals.get(a)||0))}
    return groups.slice(0,tile.topN)
  },[points,tile.sort,tile.topN,tile.type])
  const lookup=useMemo(()=>new Map(points.map(p=>[p.label+'\u001f'+p.measure+' • '+p.series,p])),[points])
  if(loading)return <p className="builder-empty-chart">Calculating all worksheet records in R…</p>
  if(error)return <p className="builder-empty-chart" role="alert">{error}</p>
  if(!points.length)return <p className="builder-empty-chart">No matching numeric data. Check fields and filters.</p>
  const tooltip=(p:Point|undefined)=>p?`${p.label}\n${p.measure} / ${p.series}: ${chartNumber(tile,p.value)}\n${p.count} records${p.tooltip?'\n'+p.tooltip:''}`:''
  if(tile.type==='kpi'){
    const total=points.find(p=>p.label==='Total')??points[0]
    return <div className="builder-kpi"><strong style={{color:tile.color}}>{tile.kpiPrefix}{total.value.toLocaleString('en-MY',{minimumFractionDigits:tile.decimalPlaces,maximumFractionDigits:tile.decimalPlaces})}{tile.kpiSuffix}</strong><span>{tile.yAxisMode==='count'?'Record count':`${tile.aggregation} of ${total.measure}`}</span></div>
  }
  if(tile.type==='pie'){
    const selected=points.filter(p=>p.measure===points[0]?.measure&&p.series===points[0]?.series&&labels.includes(p.label)&&p.value>0)
    const sum=selected.reduce((s,p)=>s+p.value,0)
    if(sum<=0)return <p className="builder-empty-chart">Pie charts need positive values.</p>
    let angle=-Math.PI/2
    return <div className="builder-pie-layout"><svg viewBox="0 0 210 210" role="img" aria-label="Pie chart">{selected.map((p,i)=>{
      const frac=p.value/sum,next=angle+frac*Math.PI*2,r=82,c=105
      const x1=c+r*Math.cos(angle),y1=c+r*Math.sin(angle),x2=c+r*Math.cos(next),y2=c+r*Math.sin(next)
      const shape=frac>=.999999?<circle onClick={e=>{e.stopPropagation();onCrossFilter?.(p.label)}} style={{cursor:'pointer',opacity:activeCrossFilter && activeCrossFilter!==p.label?.4:1}} key={i} cx={c} cy={c} r={r} fill={chartColors[i%chartColors.length]}><title>{tooltip(p)}</title></circle>:<path onClick={e=>{e.stopPropagation();onCrossFilter?.(p.label)}} style={{cursor:'pointer',opacity:activeCrossFilter && activeCrossFilter!==p.label?.4:1}} key={i} d={`M${c} ${c} L${x1} ${y1} A${r} ${r} 0 ${frac>.5?1:0} 1 ${x2} ${y2} Z`} fill={chartColors[i%chartColors.length]}><title>{tooltip(p)}</title></path>
      angle=next;return shape
    })}{tile.donut&&<circle cx={105} cy={105} r={82*tile.donutSize/100} fill={tile.background}/>}</svg>{tile.showLegend&&<div className="builder-pie-legend">{selected.map((p,i)=><div key={i}><i style={{background:chartColors[i%chartColors.length]}}/><span title={tooltip(p)}>{short(p.label,23)}</span>{tile.showLabels&&<b>{(p.value/sum*100).toFixed(1)}%</b>}</div>)}</div>}</div>
  }
  if(tile.type==='scatter'){
    const pair=tile.measures.slice(0,2)
    if(pair.length<2)return <p className="builder-empty-chart">Choose a numerical X-axis and Y-axis for the scatter plot.</p>
    const xs=points.filter(p=>p.measure===pair[0]),ys=points.filter(p=>p.measure===pair[1])
    const yMap=new Map(ys.map(p=>[p.label+'\u001f'+p.series,p]))
    const pairs=xs.map(p=>({x:p.value,y:yMap.get(p.label+'\u001f'+p.series)?.value,p})).filter((v):v is {x:number;y:number;p:Point}=>v.y!==undefined&&labels.includes(v.p.label))
    if(!pairs.length)return <p className="builder-empty-chart">No paired measure values.</p>
    const W=580,H=245,L=62,R=22,T=22,B=40
    const minX=Math.min(...pairs.map(p=>p.x)),maxX=Math.max(...pairs.map(p=>p.x)),minY=Math.min(...pairs.map(p=>p.y)),maxY=Math.max(...pairs.map(p=>p.y))
    const px=(x:number)=>L+(x-minX)/(maxX-minX||1)*(W-L-R)
    const py=(y:number)=>H-B-(y-minY)/(maxY-minY||1)*(H-T-B)
    return <svg className="builder-line" viewBox={`0 0 ${W} ${H}`} role="img" aria-label="Scatter plot"><line x1={L} x2={W-R} y1={H-B} y2={H-B} stroke="#9ab0bc"/><line x1={L} x2={L} y1={T} y2={H-B} stroke="#9ab0bc"/>{pairs.map((p,i)=><circle key={i} cx={px(p.x)} cy={py(p.y)} r={tile.scatterSize} fill={chartColors[Math.max(0,metricIds.indexOf(p.p.measure+' • '+p.p.series))%chartColors.length]} fillOpacity=".78"><title>{p.p.label} / {p.p.series}\n{pair[0]}: {chartNumber(tile,p.x)}\n{pair[1]}: {chartNumber(tile,p.y)}</title></circle>)}{tile.showLabels&&pairs.length<=30&&pairs.map((p,i)=><text key={'pointlabel-'+i} x={px(p.x)} y={py(p.y)-tile.scatterSize-4} textAnchor="middle" fontSize={Math.max(8,tile.fontSize-2)} fill="#526e81">{short(p.p.label,12)}</text>)}<text x={W/2} y={H-6} textAnchor="middle" fontSize="11">{short(pair[0],32)}</text><text x={L} y={12} fontSize="11">{short(pair[1],32)}</text><text x={L} y={H-23} fontSize="10">{chartNumber(tile,minX)}</text><text x={W-R} y={H-23} textAnchor="end" fontSize="10">{chartNumber(tile,maxX)}</text></svg>
  }
  if(tile.type==='bar'||tile.type==='stacked'){
    if(tile.orientation==='vertical')return <VerticalBarChart tile={tile} labels={labels} metricIds={metricIds} lookup={lookup} colors={chartColors} tooltip={tooltip} onCrossFilter={onCrossFilter} activeCrossFilter={activeCrossFilter}/>
    const max=Math.max(1,...labels.map(label=>tile.type==='stacked'?metricIds.reduce((s,id)=>s+Math.max(0,lookup.get(label+'\u001f'+id)?.value||0),0):Math.max(...metricIds.map(id=>Math.abs(lookup.get(label+'\u001f'+id)?.value||0)),0)))
    return <div className="builder-v3-bars" style={{"--builder-bar-height":`${Math.max(6,Math.round(tile.barThickness/6))}px`} as CSSProperties}>{labels.map(label=><div className="builder-v3-bar-row" key={label} onClick={e=>{e.stopPropagation();onCrossFilter?.(label)}} style={{cursor:'pointer',opacity:activeCrossFilter && activeCrossFilter!==label?.4:1}}><span title={label}>{short(label)}</span><div className="builder-v3-bar-items">{tile.type==='stacked'?<div className="builder-v3-stack">{metricIds.map((id,i)=>{const p=lookup.get(label+'\u001f'+id);if(!p||p.value<=0)return null;return <div key={id} style={{width:`${p.value/max*100}%`,background:chartColors[i%chartColors.length],borderRadius:3}} title={tooltip(p)}/>} )}</div>:metricIds.map((id,i)=>{const p=lookup.get(label+'\u001f'+id);return <div className="builder-v3-mini-bar" key={id} title={tooltip(p)}><div style={{width:`${Math.max(0,Math.abs(p?.value||0)/max*100)}%`,background:chartColors[i%chartColors.length],borderRadius:3}}/>{tile.showLabels&&<b>{p?chartNumber(tile,p.value):'—'}</b>}</div>})}</div></div>)}{tile.showLegend&&metricIds.length>1&&<div className="builder-v3-legend">{metricIds.map((id,i)=><span key={id}><i style={{background:chartColors[i%chartColors.length]}}/>{short(id,28)}</span>)}</div>}</div>
  }
  const W=580,H=260,L=58,R=18,T=23,B=53
  const visible=points.filter(p=>labels.includes(p.label))
  const ymin=Math.min(0,...visible.map(p=>p.value)),ymax=Math.max(0,...visible.map(p=>p.value)),span=ymax-ymin||1
  const px=(i:number)=>L+(W-L-R)*(labels.length<=1?.5:i/(labels.length-1))
  const py=(v:number)=>T+(ymax-v)/span*(H-T-B)
  return <div className="builder-v3-line-wrap"><svg className="builder-line" viewBox={`0 0 ${W} ${H}`} role="img" aria-label={`${tile.type} chart`}>
    {Array.from({length:5},(_,i)=>ymin+span*i/4).map((v,i)=><g key={i}>{tile.showGrid&&<line x1={L} x2={W-R} y1={py(v)} y2={py(v)} stroke="#e3edf2"/>}<text x={L-6} y={py(v)+3} textAnchor="end" fontSize={tile.fontSize-1} fill="#627789">{chartNumber(tile,v)}</text></g>)}
    {metricIds.map((id,i)=>{const values=labels.map((label,index)=>({index,p:lookup.get(label+'\u001f'+id)})).filter((v):v is {index:number;p:Point}=>v.p!==undefined)
      if(!values.length)return null
      const path=values.map((v,j)=>`${j===0?'M':'L'}${px(v.index)},${py(v.p.value)}`).join(' ')
      return <g key={id}>{tile.type==='area'&&values.length>1&&<path d={`${path} L${px(values[values.length-1].index)},${py(0)} L${px(values[0].index)},${py(0)} Z`} fill={chartColors[i%chartColors.length]} fillOpacity={tile.areaOpacity}/>}<path d={path} fill="none" stroke={chartColors[i%chartColors.length]} strokeWidth={tile.lineWidth}/>{tile.showPoints&&values.map(v=><circle key={v.index} cx={px(v.index)} cy={py(v.p.value)} r={tile.pointSize} fill={chartColors[i%chartColors.length]}><title>{tooltip(v.p)}</title></circle>)}{tile.showLabels&&values.length<=20&&values.map(v=><text key={'lbl-'+v.index} x={px(v.index)} y={py(v.p.value)-tile.pointSize-5} textAnchor="middle" fontSize={Math.max(8,tile.fontSize-2)} fill="#425e70">{chartNumber(tile,v.p.value)}</text>)}</g>})}
    {labels.map((label,i)=>(labels.length<=12||i%Math.ceil(labels.length/12)===0)&&<text key={label} x={px(i)} y={H-17} fontSize={tile.fontSize-2} textAnchor="middle" fill="#6c8090">{short(label,10)}</text>)}
  </svg>{tile.showLegend&&metricIds.length>1&&<div className="builder-v3-legend">{metricIds.map((id,i)=><span key={id}><i style={{background:chartColors[i%chartColors.length]}}/>{short(id,27)}</span>)}</div>}</div>
}
function ChartTile({tile,file,sheet,selected,onSelect,onRemove,onStartPointer,globalFilters,slicerChoices,onSlicerChange,onSlicerModeChange,onCrossFilter,activeCrossFilter}:{
  tile:Tile;file:File;sheet:string;selected:boolean;onSelect:()=>void;onRemove:()=>void;
  onCrossFilter?:(value:string)=>void;activeCrossFilter?:string;
  onStartPointer:(e:PointerEvent<HTMLElement>,mode:'move'|'resize')=>void;
  globalFilters:Filter[];slicerChoices?:string[];onSlicerChange:(values:string[])=>void;onSlicerModeChange:(mode:'include'|'exclude')=>void
}) {
  const [data,setData]=useState<ChartResponse|null>(null),[loading,setLoading]=useState(true),[error,setError]=useState('')
  const [expanded,setExpanded]=useState(false)
  useEffect(()=>{if(!expanded)return;const onKey=(event:KeyboardEvent)=>{if(event.key==='Escape')setExpanded(false)};window.addEventListener('keydown',onKey);return()=>window.removeEventListener('keydown',onKey)},[expanded])
  const globalKey=JSON.stringify(globalFilters)
  const query=useMemo(()=>new URLSearchParams({sheet,category:tile.type==='kpi'?'':tile.category,series:tile.type==='kpi'?'':tile.series,
    measures:JSON.stringify(tile.yAxisMode==='count'?[]:tile.type==='kpi'||tile.type==='pie'?tile.measures.slice(0,1):tile.type==='scatter'?tile.measures.slice(0,2):tile.measures.slice(0,4)),aggregation:tile.yAxisMode==='count'?'count':tile.aggregation,
    filters:JSON.stringify([...tile.filters.filter(f=>f.column&&(f.values?.length||f.value)),...JSON.parse(globalKey) as Filter[]].map(f=>({column:f.column,values:f.values?.length?f.values:[f.value],mode:f.mode==='exclude'?'exclude':'include'}))),
    tooltips:JSON.stringify(tile.tooltips.slice(0,3))}).toString(),[sheet,tile.type,tile.category,tile.series,tile.measures,tile.aggregation,tile.yAxisMode,tile.filters,tile.tooltips,globalKey])
  useEffect(()=>{if(tile.type==='slicer')return
    const controller=new AbortController();const timer=window.setTimeout(async()=>{
      setLoading(true);setError('')
      try{const response=await fetch(`/api/excel/chart?${query}`,{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:file,signal:controller.signal})
        const body=await response.json() as ChartResponse
        if(!response.ok)throw new Error(body.error||`R returned HTTP ${response.status}`)
        if(!Array.isArray(body.points))throw new Error('Unexpected chart response.')
        setData({...body,points:body.points.filter(p=>Number.isFinite(p.value))})
      }catch(e){if(!controller.signal.aborted)setError(e instanceof Error?e.message:'Chart unavailable.')}
      finally{if(!controller.signal.aborted)setLoading(false)}
    },250);return()=>{window.clearTimeout(timer);controller.abort()}
  },[file,query,tile.type])
  return <>{expanded && <div className="builder-v7-expand-backdrop" onClick={()=>setExpanded(false)} aria-hidden="true" />}
    <div className={`builder-tile ${selected?'selected':''} ${expanded?'builder-v7-expanded':''}`} style={{left:tile.x,top:tile.y,width:tile.w,height:tile.h,background:tile.background,zIndex:selected?3:1,fontSize:tile.fontSize}} onClick={onSelect}>
    <div className="builder-tile-head" onPointerDown={e=>{if(!expanded)onStartPointer(e,'move')}}><span title="Drag anywhere on the canvas">⠿</span><strong>{tile.title}</strong><button type="button" className="builder-v7-expand-button" title={expanded?'Exit expanded view (Esc)':'Expand visual'} aria-label={expanded?'Exit expanded view':'Expand visual'} onPointerDown={e=>e.stopPropagation()} onClick={e=>{e.stopPropagation();setExpanded(v=>!v)}}>{expanded?'⤢':'⤢'}</button><button type="button" title="Edit visual" onPointerDown={e=>e.stopPropagation()} onClick={e=>{e.stopPropagation();onSelect()}}>⚙</button><button type="button" title="Remove visual" onPointerDown={e=>e.stopPropagation()} onClick={e=>{e.stopPropagation();onRemove()}}>×</button></div>
    <div className="builder-tile-content">{tile.type==='slicer'?<SlicerView tile={tile} values={slicerChoices} onChange={onSlicerChange} onModeChange={onSlicerModeChange}/>:tile.type==='html'?<HTMLVisual code={tile.htmlCode} data={data} loading={loading} error={error}/>:<ChartPlot tile={tile} data={data} loading={loading} error={error} onCrossFilter={onCrossFilter} activeCrossFilter={activeCrossFilter}/>}</div>
    <div className="builder-tile-foot">{tile.type==='slicer'?`${tile.slicerMode==='exclude'?'Excluding':'Including'} ${tile.slicerValues.length} value(s) · filters other charts`:`${tile.yAxisMode==='count'?'Record count':tile.aggregation} · ${tile.category||'Total'} · ${data?.group_count??0} groups / ${data?.total_rows??0} filtered rows`}</div>
    {!expanded&&<div className="builder-v6-resize" title="Drag to resize" onPointerDown={e=>onStartPointer(e,'resize')}/>}
  </div></>
}
export default function DashboardBuilder({file,sheet,columns,columnTypes,totalRows}:Props){
  const storageKey=`excel-analytics-builder-v3:${file.name}-${file.size}-${file.lastModified}-${sheet}`
  const [pages,setPages]=useState<DashboardPage[]>([{id:'main',name:'Page 1',tiles:[]}])
  const [pageId,setPageId]=useState('main')
  const [active,setActive]=useState<string|null>(null),[name,setName]=useState('My Dashboard'),[ready,setReady]=useState(false)
  const tiles=pages.find(p=>p.id===pageId)?.tiles??[]
  const setTiles=(updater:SetStateAction<Tile[]>)=>setPages(old=>old.map(p=>p.id===pageId?{...p,tiles:typeof updater==='function'?(updater as (value:Tile[])=>Tile[])(p.tiles):updater}:p))
  const past=useRef<string[]>([]),future=useRef<string[]>([])
  const [historyTick,setHistoryTick]=useState(0)
  const checkpoint=()=>{past.current.push(JSON.stringify({name,pages,pageId}));if(past.current.length>40)past.current.shift();future.current=[];setHistoryTick(x=>x+1)}
  const restore=(raw:string)=>{try{const o=JSON.parse(raw) as ProjectSnapshot;setName(o.name);setPages(o.pages);setPageId(o.pageId);setActive(null)}catch{}}
  const undo=()=>{if(!past.current.length)return;future.current.push(JSON.stringify({name,pages,pageId}));restore(past.current.pop()!);setHistoryTick(x=>x+1)}
  const redo=()=>{if(!future.current.length)return;past.current.push(JSON.stringify({name,pages,pageId}));restore(future.current.pop()!);setHistoryTick(x=>x+1)}
  const [crossFilter,setCrossFilter]=useState<{column:string;value:string}|null>(null)
  const importRef=useRef<HTMLInputElement>(null)
  const [projectError,setProjectError]=useState('')
  const [tab,setTab]=useState<'build'|'format'|'filters'>('build'),[clearConfirm,setClearConfirm]=useState(false)
  const [valueLists,setValueLists]=useState<Record<string,string[]>>({})
  const canvasRef=useRef<HTMLDivElement>(null)
  const gesture=useRef<{id:string;mode:'move'|'resize';clientX:number;clientY:number;x:number;y:number;w:number;h:number}|null>(null)
  const numeric=useMemo(()=>columns.filter(c=>columnTypes[c]==='numeric'),[columns,columnTypes])
  const defaultCategory=columns.find(c=>/^(negeri|state|year|tahun|region|category|kategori)$/i.test(c))??columns[0]??''
  const defaultMeasure=numeric.find(c=>/^(nilai|value|revenue|amount|sales)$/i.test(c))??numeric.find(c=>!/^(tahun|year|id|fiscal[_ -]?year|reporting[_ -]?year)$/i.test(c))??numeric[0]??''
  useEffect(()=>{setReady(false);try{
    const legacyKey=`excel-analytics-builder-v2:${file.name}-${file.size}-${file.lastModified}-${sheet}`
    const raw=localStorage.getItem(storageKey)??localStorage.getItem(legacyKey)
    const saved=raw?JSON.parse(raw) as {tiles?:Partial<Tile>[];pages?:{id:string;name:string;tiles:Partial<Tile>[]}[];pageId?:string;name?:string}:null
    const migrate=(items:Partial<Tile>[])=>(items||[]).map((x,index)=>{
      const legacy=x as Partial<Tile>&{filterColumn?:string;filterValue?:string}
      return normalizedTile({...x,x:Number.isFinite(x.x)?x.x:16+(index%2)*480,y:Number.isFinite(x.y)?x.y:16+Math.floor(index/2)*360,filters:Array.isArray(x.filters)?x.filters:(legacy.filterColumn&&legacy.filterValue?[{column:legacy.filterColumn,value:legacy.filterValue}]:[])},defaultCategory,defaultMeasure)
    })
    const loadedPages=Array.isArray(saved?.pages)&&saved.pages.length?saved.pages.slice(0,15).map(p=>({id:p.id,name:p.name,tiles:migrate(p.tiles)})):[{id:'main',name:'Page 1',tiles:migrate(saved?.tiles??[])}]
    setPages(loadedPages)
    setPageId(loadedPages.some(p=>p.id===saved?.pageId)?saved!.pageId! : loadedPages[0].id)
    setName(str(saved?.name)||'My Dashboard')
  }catch{setPages([{id:'main',name:'Page 1',tiles:[]}]);setPageId('main');setName('My Dashboard')}
  past.current=[];future.current=[];setHistoryTick(x=>x+1);setCrossFilter(null);setActive(null);setReady(true)
  },[storageKey,defaultCategory,defaultMeasure,file.name,file.size,file.lastModified,sheet])
  useEffect(()=>{if(ready)try{localStorage.setItem(storageKey,JSON.stringify({version:10,name,pages,pageId}))}catch{/* Private mode */}},[ready,storageKey,name,pages,pageId])
  const selected=tiles.find(t=>t.id===active)??null
  const change=(patch:Partial<Tile>)=>{if(active){checkpoint();setTiles(old=>old.map(t=>t.id===active?{...t,...patch}:t))}}
  const add=(type:ChartType,position?:{x:number;y:number})=>{
    const starterMeasures=defaultMeasure?[defaultMeasure]:[]
    if(type==='scatter'){
      const second=numeric.find(c=>c!==defaultMeasure)
      if(second) starterMeasures.push(second)
    }
    const next=normalizedTile({id:createId(),type,title:chartTypes.find(t=>t.type===type)!.name,
      yAxisMode:type==='scatter'?'numeric':'count',aggregation:'sum',category:type==='slicer'?'':defaultCategory,
      measures:starterMeasures,
      x:position?.x??16+(tiles.length%2)*480,y:position?.y??16+Math.floor(tiles.length/2)*360,
      w:type==='slicer'?310:460,h:type==='slicer'?350:335},defaultCategory,defaultMeasure)
    checkpoint();setTiles(old=>[...old,next]);setActive(next.id);setTab('build')
  }
  // Pointer capture moves visuals freely in pixel coordinates, not just between grid slots.
  const startPointer=(e:PointerEvent<HTMLElement>,tile:Tile,mode:'move'|'resize')=>{
    if(e.button!==0)return
    e.preventDefault();e.stopPropagation();checkpoint();setActive(tile.id)
    e.currentTarget.setPointerCapture(e.pointerId)
    gesture.current={id:tile.id,mode,clientX:e.clientX,clientY:e.clientY,x:tile.x,y:tile.y,w:tile.w,h:tile.h}
  }
  const onCanvasPointerMove=(e:PointerEvent<HTMLDivElement>)=>{
    const g=gesture.current;if(!g)return
    const dx=e.clientX-g.clientX,dy=e.clientY-g.clientY
    const boardWidth=canvasRef.current?.clientWidth??960
    const snap=(n:number)=>Math.round(n/8)*8
    setTiles(old=>old.map(t=>t.id!==g.id?t:g.mode==='move'
      ?{...t,x:snap(Math.max(0,Math.min(boardWidth-t.w,g.x+dx))),y:snap(Math.max(0,g.y+dy))}
      :{...t,w:snap(Math.max(280,Math.min(boardWidth-t.x,g.w+dx))),h:snap(Math.max(190,g.h+dy))}))
  }
  const globalFilters=useMemo<Filter[]>(()=>[...tiles.filter(t=>t.type==='slicer'&&t.category&&t.slicerValues.length).map(t=>({column:t.category,value:'',values:t.slicerValues,mode:t.slicerMode==='exclude'?'exclude' as const:'include' as const})),...(crossFilter?[{column:crossFilter.column,value:crossFilter.value,values:[crossFilter.value]}]:[])],[tiles,crossFilter])
  const canvasHeight=Math.max(680,...tiles.map(t=>t.y+t.h+48))

  const filterCols=[...tiles.filter(t=>t.type==='slicer').map(t=>t.category),...(selected?.filters.map(f=>f.column)??[])].filter(Boolean).join('\u001f')
  useEffect(()=>{const required=filterCols.split('\u001f').filter(Boolean).filter(c=>!(c in valueLists));if(!required.length)return
    const controller=new AbortController()
    required.forEach(async c=>{try{const query=new URLSearchParams({sheet,column:c});const res=await fetch(`/api/excel/values?${query}`,{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:file,signal:controller.signal});if(!res.ok)return;const body=await res.json() as {values?:string[]};if(!controller.signal.aborted)setValueLists(old=>({...old,[c]:Array.isArray(body.values)?body.values:(typeof body.values==='string'?[body.values]:[])}))}catch{/* value suggestions optional */}})
    return()=>controller.abort()
  },[file,sheet,filterCols,valueLists])
  const exportJSON=()=>{const blob=new Blob([JSON.stringify({version:10,name,sheet,source:{name:file.name,size:file.size},pages,pageId},null,2)],{type:'application/json'}),url=URL.createObjectURL(blob),a=document.createElement('a');a.href=url;a.download='analytics-dashboard-project.json';a.click();window.setTimeout(()=>URL.revokeObjectURL(url),1000)}
  const changeChartType=(type:ChartType)=>{
    if(!selected)return
    if(type==='scatter'){
      const first=selected.measures[0]||defaultMeasure
      const second=selected.measures[1]||numeric.find(c=>c!==first)||''
      change({type, yAxisMode:'numeric', measures:[first,second].filter(Boolean)})
    } else {
      change({type, measures:type==='pie'||type==='kpi'?selected.measures.slice(0,1):selected.measures})
    }
  }
  const setYAxisMode=(mode:YAxisMode)=>{
    if(!selected)return
    change({yAxisMode:mode,measures:mode==='numeric'&&!selected.measures.length&&defaultMeasure?[defaultMeasure]:selected.measures})
  }
  const setMeasureAt=(index:number,column:string)=>{
    if(!selected)return
    const next=[...selected.measures]
    next[index]=column
    change({measures:next.filter((c,i)=>c && next.indexOf(c)===i), yAxisMode:'numeric'})
  }
  const addYMeasure=()=>{
    if(!selected||selected.measures.length>=4)return
    const next=numeric.find(c=>!selected.measures.includes(c))
    if(next)change({measures:[...selected.measures,next],yAxisMode:'numeric'})
  }
  const removeYMeasure=(index:number)=>{
    if(!selected)return
    change({measures:selected.measures.filter((_,i)=>i!==index)})
  }
  const toggleTooltip=(col:string)=>{if(!selected)return;const has=selected.tooltips.includes(col);change({tooltips:has?selected.tooltips.filter(c=>c!==col):selected.tooltips.length<3?[...selected.tooltips,col]:selected.tooltips})}
  const chooseFilter=(index:number,patch:Partial<Filter>)=>{if(!selected)return;change({filters:selected.filters.map((f,i)=>i===index?{...f,...patch}:f)})}
  const updateSlicer=(id:string,values:string[])=>{checkpoint();setTiles(old=>old.map(t=>t.id===id?{...t,slicerValues:values}:t))}

  const addPage=()=>{if(pages.length>=15)return;checkpoint();const id=createId();setPages(old=>[...old,{id,name:`Page ${old.length+1}`,tiles:[]}]);setPageId(id);setActive(null);setCrossFilter(null)}
  const renamePage=()=>{const page=pages.find(p=>p.id===pageId);if(!page)return;const next=window.prompt('Name this report page',page.name)?.trim();if(!next)return;checkpoint();setPages(old=>old.map(p=>p.id===pageId?{...p,name:next.slice(0,60)}:p))}
  const deletePage=()=>{if(pages.length<=1)return;if(!window.confirm('Delete this page and its visuals?'))return;checkpoint();const filtered=pages.filter(p=>p.id!==pageId);setPages(filtered);setPageId(filtered[0].id);setActive(null)}
  const duplicatePage=()=>{if(pages.length>=15)return;checkpoint();const current=pages.find(p=>p.id===pageId)!;const id=createId();setPages(old=>[...old,{id,name:current.name+' copy',tiles:current.tiles.map(t=>({...t,id:createId()}))}]);setPageId(id);setActive(null)}
  const addTemplate=()=>{if(tiles.length && !window.confirm('Add template visuals to this page?'))return;checkpoint();const templates:[ChartType,string,number,number][]=[['kpi','Total Records',16,16],['bar','Compare categories',505,16],['line','Trend by category',16,392],['slicer','Filter dashboard',505,392]];setTiles(old=>[...old,...templates.map(([type,title,x,y])=>normalizedTile({id:createId(),type,title,x,y,w:type==='slicer'?310:470,h:340,category:type==='slicer'?defaultCategory:defaultCategory,measures:defaultMeasure?[defaultMeasure]:[],yAxisMode:'count'},defaultCategory,defaultMeasure))])}
  const importProject=async(fileToImport:File|undefined)=>{if(!fileToImport)return;setProjectError('');try{
    if(fileToImport.size>2_000_000)throw Error('Project file exceeds 2 MB.')
    const raw=JSON.parse(await fileToImport.text()) as {pages?:DashboardPage[];tiles?:Tile[];name?:string;sheet?:string;source?:{name:string}}
    if(raw.sheet&&raw.sheet!==sheet)throw Error('The project belongs to another worksheet. Select the matching sheet first.')
    if(raw.source?.name&&raw.source.name!==file.name&&!window.confirm('This project was created for a different workbook. Load anyway?'))return
    const inputPages=Array.isArray(raw.pages)?raw.pages:Array.isArray(raw.tiles)?[{id:'main',name:'Page 1',tiles:raw.tiles}]:[]
    if(!inputPages.length||inputPages.length>15)throw Error('The project needs 1–15 valid report pages.')
    const restored=inputPages.map((p,index)=>({id:typeof p.id==='string'?p.id:createId(),name:String(p.name||`Page ${index+1}`).slice(0,60),tiles:Array.isArray(p.tiles)?p.tiles.slice(0,100).map(t=>normalizedTile(t,defaultCategory,defaultMeasure)):[]}))
    checkpoint();setPages(restored);setPageId(restored[0].id);setName(String(raw.name||'Imported Dashboard').slice(0,80));setActive(null);setCrossFilter(null)
  }catch(e){setProjectError(e instanceof Error?e.message:'Unable to import dashboard project.')}}
  const printPDF=()=>window.print()
  const exportHTML=()=>{const canvas=document.querySelector('.builder-canvas');if(!canvas)return;const clone=canvas.cloneNode(true) as HTMLElement
    clone.querySelectorAll('iframe,button,.builder-v6-resize').forEach(el=>el.remove())
    clone.querySelectorAll('.builder-tile').forEach(el=>{(el as HTMLElement).style.boxShadow='none'})
    const html=`<!doctype html><html><head><meta charset="utf-8"><title>${name.replaceAll('<','&lt;').replaceAll('>','&gt;')}</title><style>${Array.from(document.styleSheets).map(sheet=>{try{return Array.from(sheet.cssRules).map(r=>r.cssText).join('\n')}catch{return ''}}).join('\n')}body{margin:20px;background:#fff}.builder-canvas{min-width:1000px!important;position:relative!important}.builder-tile-content{overflow:hidden!important}</style></head><body><h1>${name.replaceAll('<','&lt;').replaceAll('>','&gt;')}</h1>${clone.outerHTML}</body></html>`
    const blob=new Blob([html],{type:'text/html'}),url=URL.createObjectURL(blob),a=document.createElement('a');a.href=url;a.download='dashboard-report.html';a.click();window.setTimeout(()=>URL.revokeObjectURL(url),1000)
  }
  return <div className="builder-root">
    <div className="builder-topbar"><div><h3>Dashboard Studio · Consolidated Edition</h3><p className="muted">Free-position canvas · dashboard slicers · checkbox filters · chart formatting</p></div><div className="builder-project"><input aria-label="Dashboard title" maxLength={80} value={name} onChange={e=>setName(e.target.value)}/><button type="button" onClick={undo} disabled={!past.current.length || historyTick<0} title="Undo last change">Undo</button><button type="button" onClick={redo} disabled={!future.current.length} title="Redo change">Redo</button><button type="button" onClick={()=>importRef.current?.click()}>Import project</button><button type="button" onClick={exportJSON}>Save project ↓</button><button type="button" onClick={exportHTML}>Export HTML</button><button type="button" onClick={printPDF}>Print / PDF</button><input hidden ref={importRef} type="file" accept=".json,application/json" onChange={e=>{void importProject(e.target.files?.[0]);e.target.value=''}}/></div></div>
    {projectError&&<p role="alert" className="builder-project-error">{projectError}</p>}
    <nav className="builder-pages" aria-label="Dashboard report pages">{pages.map(page=><button type="button" className={page.id===pageId?'active':''} key={page.id} onClick={()=>{setPageId(page.id);setActive(null);setCrossFilter(null)}}>{page.name}</button>)}<button type="button" onClick={addPage} disabled={pages.length>=15}>＋ New page</button><button type="button" onClick={renamePage}>Rename</button><button type="button" onClick={duplicatePage} disabled={pages.length>=15}>Duplicate</button><button type="button" onClick={deletePage} disabled={pages.length<=1}>Delete</button></nav>
    {crossFilter&&<div className="builder-crossfilter-banner">Cross-filter active: {crossFilter.column} = {crossFilter.value} <button onClick={()=>setCrossFilter(null)}>Clear filter ×</button></div>}
    <div className="builder-info-bar">Full-worksheet R aggregation · <b>{pretty(totalRows)}</b> original rows · Choose compatible measures and filter to the same unit / indicator before comparing values.</div>
    <div className="builder-shell">
      <aside className="builder-tools"><h4>Visual library</h4><p>Click or drag a visual onto the canvas.</p><div className="builder-visuals">{chartTypes.map(t=><button type="button" key={t.type} draggable onDragStart={e=>e.dataTransfer.setData('application/x-builder-chart',t.type)} onClick={()=>add(t.type)}><span className="builder-visual-icon">{t.icon}</span><span><b>{t.name}</b><small>{t.description}</small></span><span>＋</span></button>)}</div><button className="builder-v10-template" type="button" onClick={addTemplate}>＋ Insert starter dashboard template</button><div className="builder-side-note">{columns.length} columns · {pretty(totalRows)} worksheet rows<br/>Layouts autosave locally for each workbook and worksheet.</div></aside>
      <section className="builder-canvas-container"><div className="builder-canvas-head"><strong>{name||'Untitled dashboard'}</strong><span>{tiles.length} visual{tiles.length===1?'':'s'}</span></div>
      <div className="builder-canvas-viewport"><div className="builder-canvas" ref={canvasRef} style={{height:canvasHeight}} onPointerMove={onCanvasPointerMove} onPointerUp={()=>{gesture.current=null}} onPointerCancel={()=>{gesture.current=null}} onDragOver={e=>e.preventDefault()} onDrop={e=>{e.preventDefault();const type=e.dataTransfer.getData('application/x-builder-chart') as ChartType;if(chartTypes.some(c=>c.type===type)){const r=canvasRef.current?.getBoundingClientRect();add(type,r?{x:Math.max(0,e.clientX-r.left-60),y:Math.max(0,e.clientY-r.top-30)}:undefined)}}}>
      {!tiles.length&&<div className="builder-canvas-empty"><span>▦</span><h4>Start building your report</h4><p>Drag a chart or slicer onto the canvas, then move it anywhere.</p></div>}
      {tiles.map(t=><ChartTile key={t.id} tile={t} file={file} sheet={sheet} selected={t.id===active} onSelect={()=>setActive(t.id)} onRemove={()=>{checkpoint();setTiles(old=>old.filter(x=>x.id!==t.id));if(t.id===active)setActive(null)}} onStartPointer={(e,mode)=>startPointer(e,t,mode)} globalFilters={globalFilters} slicerChoices={valueLists[t.category]} onSlicerChange={values=>updateSlicer(t.id,values)} onSlicerModeChange={mode=>{checkpoint();setTiles(old=>old.map(tile=>tile.id===t.id?{...tile,slicerMode:mode}:tile))}} activeCrossFilter={crossFilter?.column===t.category?crossFilter.value:undefined} onCrossFilter={value=>setCrossFilter(old=>old?.column===t.category&&old.value===value?null:{column:t.category,value})}/>)}
      </div></div><div className="builder-canvas-bottom"><span>Drag a tile header to move it freely · drag its lower-right corner to resize · dashboard slicers affect all charts</span><button type="button" disabled={!tiles.length} onClick={()=>setClearConfirm(true)}>Clear canvas</button></div></section>
      <aside className="builder-properties"><h4>Visual settings</h4>{!selected?<p>Select a visual to change its fields, formatting and filters.</p>:<><div className="builder-settings-tabs">{(['build','format','filters'] as const).map(t=><button type="button" key={t} className={tab===t?'active':''} onClick={()=>setTab(t)}>{t==='build'?'Build':t==='format'?'Format':'Filters'}</button>)}</div><div className="builder-property-fields">
        {tab==='build'&&<>
          <label>Visual title
            <input value={selected.title} onChange={e=>change({title:e.target.value})}/>
          </label>
          <label>Chart type
            <select value={selected.type} onChange={e=>changeChartType(e.target.value as ChartType)}>
              {chartTypes.map(c=><option value={c.type} key={c.type}>{c.name}</option>)}
            </select>
          </label>

          {(selected.type==='bar'||selected.type==='stacked')&&<label>Bar direction<select value={selected.orientation} onChange={e=>change({orientation:e.target.value as 'horizontal'|'vertical'})}><option value="horizontal">Horizontal bars</option><option value="vertical">Vertical columns</option></select></label>}
          {selected.type==='slicer'?<div className="builder-v5-well"><div className="builder-v5-well-title"><strong>Filter worksheet column</strong></div>
            <select aria-label="Slicer column" value={selected.category} onChange={e=>change({category:e.target.value,slicerValues:[]})}><option value="">Choose column</option>{columns.map(c=><option key={c} value={c}>{c}</option>)}</select>
            <small>Choose Include or Exclude directly on the slicer tile. Tick values to keep or remove them across the dashboard. No selection means All.</small>
            <button type="button" className="builder-v6-button" onClick={()=>change({slicerValues:[]})}>Reset slicer selections</button></div>:<>
          <div className="builder-v5-fields-heading">Field assignments <span>Field assignments for the selected chart</span></div>

          {selected.type==='scatter'?<>
            <div className="builder-v5-well">
              <div className="builder-v5-well-title"><span className="builder-v5-field-icon">X</span><strong>X-axis · Numeric</strong></div>
              <select aria-label="Scatter X-axis numerical field" value={selected.measures[0]??''} onChange={e=>setMeasureAt(0,e.target.value)}>
                <option value="">Choose X measure</option>
                {numeric.filter(c=>c===selected.measures[0]||c!==selected.measures[1]).map(c=><option key={c} value={c}>{c}</option>)}
              </select>
            </div>
            <div className="builder-v5-well">
              <div className="builder-v5-well-title"><span className="builder-v5-field-icon">Y</span><strong>Y-axis · Numeric</strong></div>
              <select aria-label="Scatter Y-axis numerical field" value={selected.measures[1]??''} onChange={e=>setMeasureAt(1,e.target.value)}>
                <option value="">Choose Y measure</option>
                {numeric.filter(c=>c===selected.measures[1]||c!==selected.measures[0]).map(c=><option key={c} value={c}>{c}</option>)}
              </select>
            </div>
            <div className="builder-v5-well">
              <div className="builder-v5-well-title"><strong>Group by (optional)</strong></div>
              <select aria-label="Scatter grouping column" value={selected.category} onChange={e=>change({category:e.target.value})}>
                <option value="">Entire worksheet</option>
                {columns.map(c=><option value={c} key={c}>{c}</option>)}
              </select>
            </div>
            <div className="builder-v5-tip">Scatter plots use two numerical measures. The selected aggregation is applied within each group.</div>
          </>:<>
            {selected.type!=='kpi'&&<div className="builder-v5-well">
              <div className="builder-v5-well-title"><span className="builder-v5-field-icon">X</span><strong>X-axis · Category</strong></div>
              <select aria-label="X-axis column" value={selected.category} onChange={e=>change({category:e.target.value})}>
                <option value="">All records</option>
                {columns.map(c=><option value={c} key={c}>{c} ({columnTypes[c]??'text'})</option>)}
              </select>
              <small>Choose a category, date, year, or identifier for grouping.</small>
            </div>}
            <div className="builder-v5-well builder-v5-yaxis">
              <div className="builder-v5-well-title"><span className="builder-v5-field-icon">Y</span><strong>{selected.type==='kpi'?'Value / KPI':'Y-axis · Values'}</strong></div>
              <select aria-label="Y-axis type" value={selected.yAxisMode} onChange={e=>setYAxisMode(e.target.value as YAxisMode)}>
                <option value="count">Record count (number of rows)</option>
                <option value="numeric" disabled={!numeric.length}>Numeric column(s)</option>
              </select>
              {selected.yAxisMode==='numeric'&&<>
                {(selected.type==='kpi'||selected.type==='pie'?selected.measures.slice(0,1):selected.measures).map((measure,index)=><div className="builder-v5-measure-row" key={`${index}-${measure}`}>
                  <select aria-label={`Y-axis measure ${index+1}`} value={measure} onChange={e=>setMeasureAt(index,e.target.value)}>
                    <option value="">Select numerical column</option>
                    {numeric.filter(c=>c===measure||!selected.measures.includes(c)).map(c=><option value={c} key={c}>{c}</option>)}
                  </select>
                  {selected.type!=='kpi'&&selected.type!=='pie'&&<button type="button" aria-label={`Remove measure ${measure}`} title="Remove measure" onClick={()=>removeYMeasure(index)}>×</button>}
                </div>)}
                {!selected.measures.length&&<div className="builder-v5-tip">Choose a numerical field to display its values.</div>}
                {selected.type!=='kpi'&&selected.type!=='pie'&&<button className="builder-v5-add-measure" type="button" disabled={selected.measures.length>=4||selected.measures.length>=numeric.length} onClick={addYMeasure}>+ Add Y-axis measure ({selected.measures.length}/4)</button>}
              </>}
              {selected.yAxisMode==='count'&&<small>Y-axis is the number of source rows in each group. Change this selector to analyze a numerical value.</small>}
            </div>
          </>}

          {selected.type!=='kpi'&&<div className="builder-v5-well">
            <div className="builder-v5-well-title"><strong>Legend / Series</strong><span>optional</span></div>
            <select aria-label="Legend series column" value={selected.series} onChange={e=>change({series:e.target.value})}>
              <option value="">No series</option>
              {columns.map(c=><option value={c} key={c}>{c}</option>)}
            </select>
          </div>}

          <div className="builder-v5-well">
            <div className="builder-v5-well-title"><strong>Aggregation</strong></div>
            <select aria-label="Numeric aggregation" disabled={selected.yAxisMode==='count'&&selected.type!=='scatter'} value={selected.aggregation} onChange={e=>change({aggregation:e.target.value as Aggregation})}>
              {(['sum','average','median','min','max'] as Aggregation[]).map(a=><option key={a} value={a}>{({sum:'Sum',average:'Average',median:'Median',min:'Minimum',max:'Maximum'} as Record<Aggregation,string>)[a]}</option>)}
            </select>
            {selected.yAxisMode==='count'&&<small>Not applicable to Record count. The Y-axis selector above controls row counting.</small>}
            {selected.yAxisMode==='numeric'&&<small>Applied independently to each selected numerical measure.</small>}
          </div>

          {selected.type!=='kpi'&&<div className="builder-v3-fieldset">
            <strong>Additional tooltip fields (up to 3)</strong>
            {columns.map(c=><label className="builder-toggle" key={c}><input type="checkbox" checked={selected.tooltips.includes(c)} onChange={()=>toggleTooltip(c)}/> {c}</label>)}
          </div>}
          <p className="builder-field-note">Tooltips summarize values in each aggregate, not individual records. Filtering to compatible units and indicators is important before summing.</p>
          {selected.type==='html'&&<>
            <div className="builder-v4-yhint">HTML code runs inside an isolated sandbox. Aggregated R results are available as <code>window.dashboardData</code>. External scripts and network requests are disabled.</div>
            <label>HTML / CSS / JavaScript
              <textarea className="builder-html-code" spellCheck={false} value={selected.htmlCode} onChange={e=>change({htmlCode:e.target.value})}/>
            </label>
            <button className="builder-html-reset" type="button" onClick={()=>change({htmlCode:htmlStarter})}>Reset example HTML</button>
          </>}
          </>}
        </>}
        {tab==='format'&&<>
          <div className="builder-v9-heading">Appearance <small>Settings update the selected visual immediately</small></div>
          <label>Primary color<input type="color" value={selected.color} onChange={e=>change({color:e.target.value})}/></label>
          <div className="builder-palette">{palette.map(c=><button key={c} type="button" style={{background:c}} title={c} onClick={()=>change({color:c})}/>)}</div>
          <label>Visual background<input type="color" value={selected.background} onChange={e=>change({background:e.target.value})}/></label>
          {selected.type!=='slicer'&&selected.type!=='html'&&<label>Decimal places (chart values)<select value={selected.decimalPlaces} onChange={e=>change({decimalPlaces:Number(e.target.value)})}>{[0,1,2,3,4,5,6,7,8].map(n=><option key={n} value={n}>{n}</option>)}</select></label>}
          <label>Label font size<select value={selected.fontSize} onChange={e=>change({fontSize:Number(e.target.value)})}>{[10,11,12,13,14,15,16].map(n=><option key={n} value={n}>{n} px</option>)}</select></label>
          {(selected.type==='bar'||selected.type==='stacked')&&<>
            <div className="builder-v9-heading">Bar / Column</div>
            <label>Direction<select value={selected.orientation} onChange={e=>change({orientation:e.target.value as 'horizontal'|'vertical'})}><option value="horizontal">Horizontal bars</option><option value="vertical">Vertical columns</option></select></label>
            <label>Bar thickness · {selected.barThickness}%<input type="range" min="20" max="100" step="5" value={selected.barThickness} onChange={e=>change({barThickness:Number(e.target.value)})}/></label>
            {selected.orientation==='vertical'&&<label className="builder-toggle"><input type="checkbox" checked={selected.showGrid} onChange={e=>change({showGrid:e.target.checked})}/> Show gridlines</label>}
          </>}
          {(selected.type==='line'||selected.type==='area')&&<>
            <div className="builder-v9-heading">{selected.type==='line'?'Line chart':'Area chart'}</div>
            <label>Line thickness · {selected.lineWidth}px<input type="range" min="1" max="10" value={selected.lineWidth} onChange={e=>change({lineWidth:Number(e.target.value)})}/></label>
            <label className="builder-toggle"><input type="checkbox" checked={selected.showPoints} onChange={e=>change({showPoints:e.target.checked})}/> Show markers</label>
            {selected.showPoints&&<label>Marker size · {selected.pointSize}px<input type="range" min="1" max="12" value={selected.pointSize} onChange={e=>change({pointSize:Number(e.target.value)})}/></label>}
            {selected.type==='area'&&<label>Area fill opacity · {Math.round(selected.areaOpacity*100)}%<input type="range" min="0" max="100" step="5" value={Math.round(selected.areaOpacity*100)} onChange={e=>change({areaOpacity:Number(e.target.value)/100})}/></label>}
            <label className="builder-toggle"><input type="checkbox" checked={selected.showGrid} onChange={e=>change({showGrid:e.target.checked})}/> Show gridlines</label>
          </>}
          {selected.type==='pie'&&<>
            <div className="builder-v9-heading">Pie / Donut</div>
            <label className="builder-toggle"><input type="checkbox" checked={selected.donut} onChange={e=>change({donut:e.target.checked})}/> Donut chart</label>
            {selected.donut&&<label>Donut hole size · {selected.donutSize}%<input type="range" min="10" max="75" step="5" value={selected.donutSize} onChange={e=>change({donutSize:Number(e.target.value)})}/></label>}
            <label className="builder-toggle"><input type="checkbox" checked={selected.showLabels} onChange={e=>change({showLabels:e.target.checked})}/> Show slice percentages in legend</label>
          </>}
          {selected.type==='scatter'&&<>
            <div className="builder-v9-heading">Scatter plot</div>
            <label>Point radius · {selected.scatterSize}px<input type="range" min="2" max="16" value={selected.scatterSize} onChange={e=>change({scatterSize:Number(e.target.value)})}/></label>
          </>}
          {selected.type==='kpi'&&<>
            <div className="builder-v9-heading">KPI number</div>
  
            <label>Prefix<input maxLength={20} placeholder="e.g. RM " value={selected.kpiPrefix} onChange={e=>change({kpiPrefix:e.target.value})}/></label>
            <label>Suffix<input maxLength={20} placeholder="e.g. %" value={selected.kpiSuffix} onChange={e=>change({kpiSuffix:e.target.value})}/></label>
          </>}
          {selected.type==='html'&&<div className="builder-v5-tip">HTML visual content is styled in the HTML / CSS editor in Build. The visual background and frame options above also apply.</div>}
          {selected.type==='slicer'&&<div className="builder-v5-tip">Use the checkbox selection inside the slicer to filter the dashboard. Slicer choices are configured under Build.</div>}
          {!['slicer','html','pie','kpi'].includes(selected.type)&&<>
            <div className="builder-v9-heading">Labels & category order</div>
            <label className="builder-toggle"><input type="checkbox" checked={selected.showLabels} onChange={e=>change({showLabels:e.target.checked})}/> Show data labels (supported visuals)</label>
          </>}
          {!['slicer','html','kpi'].includes(selected.type)&&<>
            <label className="builder-toggle"><input type="checkbox" checked={selected.showLegend} onChange={e=>change({showLegend:e.target.checked})}/> Show legend</label>
            <label>Maximum categories<select value={selected.topN} onChange={e=>change({topN:Number(e.target.value)})}>{[5,10,15,20,30,50,100].map(n=><option key={n} value={n}>{n}</option>)}</select></label>
            <label>Sort categories<select value={selected.sort} onChange={e=>change({sort:e.target.value as SortMode})}><option value="label_asc">Label / chronological</option><option value="value_desc">Value high to low</option><option value="value_asc">Value low to high</option></select></label>
          </>}
          <div className="builder-v5-tip">Formatting is stored with each visual and autosaved to this browser. It does not change your Excel file.</div>
        </>}
        {tab==='filters'&&<><p className="builder-field-note">Tick one or more values for each column. Select Include to keep checked values or Exclude to remove checked values. Different filter columns combine with AND.</p>
        {selected.type==='slicer'?<p className="builder-v5-tip">The slicer filters every chart. Choose its column on Build, then tick values directly in the slicer tile.</p>:<>
        {selected.filters.map((f,i)=><div className="builder-v3-filter" key={i}><label>Filter column<select value={f.column} onChange={e=>chooseFilter(i,{column:e.target.value,value:'',values:[]})}><option value="">Choose column</option>{columns.map(c=><option key={c} value={c}>{c}</option>)}</select></label>
        {f.column&&<><div className="builder-exclude-mode" role="group" aria-label={`Filter behavior for ${f.column}`}><button type="button" aria-pressed={f.mode!=='exclude'} className={f.mode!=='exclude'?'active':''} onClick={()=>chooseFilter(i,{mode:'include'})}>Include</button><button type="button" aria-pressed={f.mode==='exclude'} className={f.mode==='exclude'?'active':''} onClick={()=>chooseFilter(i,{mode:'exclude'})}>Exclude</button></div><ValueCheckboxes values={valueLists[f.column]??[]} checked={f.values?.length?f.values:f.value?[f.value]:[]} onChange={values=>chooseFilter(i,{values,value:''})} emptyText="Loading choices…"/></>}
        <button type="button" onClick={()=>change({filters:selected.filters.filter((_,n)=>n!==i)})}>Remove filter</button></div>)}
        <button className="builder-v3-add-filter" type="button" disabled={selected.filters.length>=12} onClick={()=>change({filters:[...selected.filters,{column:'',value:'',values:[]}]})}>+ Add filter column</button>
        <p className="builder-field-note">A blank selection means no filter. For DTS, select compatible units and indicators before summing.</p></>}
        </>}
      </div></>}</aside>
    </div>
    {clearConfirm&&<div className="builder-modal-overlay"><div className="builder-modal" role="dialog" aria-modal="true"><h4>Clear dashboard?</h4><p>This removes saved visual layouts, not Excel records.</p><div><button type="button" onClick={()=>setClearConfirm(false)}>Cancel</button><button type="button" className="danger" onClick={()=>{checkpoint();setTiles([]);setActive(null);setClearConfirm(false)}}>Clear all visuals</button></div></div></div>}
  </div>
}
