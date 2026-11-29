import {studioFetch as fetch} from './datasetStorage'
import {useEffect,useRef,useState,type KeyboardEvent} from 'react'

type Point={row:number;value:number;flagged:boolean}
export type PlotData={ids?:number[];lo?:number|null;hi?:number|null;q1?:number|null;q3?:number|null;median?:number|null;points?:Point[];min?:number;max?:number;whiskerLow?:number;whiskerHigh?:number;totalRows?:number;totalValid?:number;totalFlagged?:number}
type ChartType='scatter'|'hist'|'box'
type Bin={index:number;lower:number;upper:number;count:number;flagged:number}
type Records={total:number;page:number;pages:number;columns:string[];rows:{row:number;values:string[];flagged:boolean}[]}
type ChartResponse={status:string;error?:string;total_valid:number;bins:Bin[];plot:PlotData;record:Records|null}
const readable=(n:number)=>n.toLocaleString('en-MY',{maximumFractionDigits:2})
const numberLabel=(n:number|null|undefined)=>n==null||!Number.isFinite(n)?'—':readable(n)
const teal='#0d9488', red='#e45665', ink='#526878', gold='#c47b14'
const rangeLabel=(b:Bin,last:boolean)=>`${readable(b.lower)} – ${readable(b.upper)} (${last?'inclusive upper':'exclusive upper'})`
const array=<T,>(v:T[]|T|null|undefined):T[]=>v==null?[]:Array.isArray(v)?v:[v]
function Plot({data,type,bins,total,column,onBin,onRow,selectedBin,selectedRow}:{data:PlotData;type:ChartType;bins:Bin[];total:number;column:string;onBin:(n:number)=>void;onRow:(n:number)=>void;selectedBin:number|null;selectedRow:number|null}){
 const points=array(data.points).filter(p=>Number.isFinite(p.value))
 if(!points.length&&type!=='hist')return <p className="ssv-hint">There are no numeric observations available for this chart.</p>
 if(type==='hist'&&!bins.length)return <p className="ssv-hint">No numeric observations are available.</p>
 const extrema=points.reduce(([a,b],p)=>[Math.min(a,p.value),Math.max(b,p.value)],[Infinity,-Infinity])
 const low=data.min??extrema[0],high=data.max??extrema[1]
 const fences=[data.lo,data.hi].filter((v):v is number=>v!=null&&Number.isFinite(v))
 const min=Math.min(low,...fences),max=Math.max(high,...fences),span=max-min||1
 const left=142,right=940,top=40,bottom=290,w=right-left,h=bottom-top
 const y=(v:number)=>bottom-(v-min)/span*h
 const x=(v:number)=>left+(v-min)/span*w
 const maxRow=data.totalRows??points.reduce((m,p)=>Math.max(m,p.row),1)
 const rowX=(r:number)=>left+(r-1)/Math.max(1,maxRow-1)*w
 const yMax=Math.max(1,...bins.map(b=>b.count))
 const activate=(e:KeyboardEvent,fn:()=>void)=>{if(e.key==='Enter'||e.key===' '){e.preventDefault();fn()}}
 return <svg className="ssv-chart-svg ssv-interactive-chart" viewBox="0 0 1000 375" role="group" aria-label={`${type} chart of ${column}`}>
  {type==='hist'&&<>
   {Array.from(new Set([0,.25,.5,.75,1].map(t=>Math.round(yMax*t)))).map(n=><g key={n}><line x1={left} x2={right} y1={bottom-n/yMax*h} y2={bottom-n/yMax*h} stroke="#dce7eb"/><text x={left-10} y={bottom-n/yMax*h+4} textAnchor="end" fontSize="13" fill={ink}>{readable(n)}</text></g>)}
   {bins.map((b,i)=>{const bw=w/bins.length,xx=left+i*bw+2,regular=b.count-b.flagged,ry=regular/yMax*h,fy=b.flagged/yMax*h;return <g key={b.index} role="button" tabIndex={0} aria-label={`${rangeLabel(b,i===bins.length-1)}: ${b.count} observations, ${b.flagged} flagged`} onClick={()=>onBin(b.index)} onKeyDown={e=>activate(e,()=>onBin(b.index))} className="ssv-chart-target" aria-pressed={selectedBin===b.index}>
    <title>{`${rangeLabel(b,i===bins.length-1)}\nFrequency: ${b.count} (${total?(100*b.count/total).toFixed(2):0}%)\nRegular: ${regular}\nFlagged: ${b.flagged}`}</title>
    <rect x={xx} y={top} width={bw-4} height={h} fill={selectedBin===b.index?'#e4f2f3':'transparent'}/><rect x={xx} y={bottom-ry} width={bw-4} height={ry} fill={teal}/><rect x={xx} y={bottom-ry-fy} width={bw-4} height={fy} fill={red}/><rect x={xx} y={bottom-ry-fy} width={bw-4} height={Math.max(1,ry+fy)} fill="none" stroke={selectedBin===b.index?'#163f58':'none'} strokeWidth="2"/>
    <text x={xx+(bw-4)/2} y={bottom-ry-fy-7} textAnchor="middle" fontSize="12" fill="#173d54">{b.count}</text>
   </g>})}
   {bins.map((b,i)=>i%Math.ceil(bins.length/8)===0?<text key={b.index} x={left+i*w/bins.length} y="312" textAnchor="middle" fontSize="12" fill={ink}>{readable(b.lower)}</text>:null)}
   <text x={right} y="312" textAnchor="middle" fontSize="12" fill={ink}>{readable(bins[bins.length-1].upper)}</text>
   <text x="510" y="355" textAnchor="middle" fill={ink} fontSize="15">{column} · value intervals</text><text transform="translate(24,165) rotate(-90)" textAnchor="middle" fill={ink} fontSize="15">Frequency (observations)</text>
  </>}
  {type==='scatter'&&<>
   {fences.length===2&&<><rect x={left} y={top} width={w} height={Math.max(0,y(fences[1])-top)} fill="#fde6e8"/><rect x={left} y={y(fences[1])} width={w} height={Math.max(0,y(fences[0])-y(fences[1]))} fill="#e5f5f2"/><rect x={left} y={y(fences[0])} width={w} height={Math.max(0,bottom-y(fences[0]))} fill="#fde6e8"/></>}
   {[0,.25,.5,.75,1].map(t=><g key={t}><line x1={left} x2={right} y1={bottom-h*t} y2={bottom-h*t} stroke="#dce7eb"/><text x={left-10} y={bottom-h*t+4} textAnchor="end" fontSize="13" fill={ink}>{readable(min+span*t)}</text></g>)}
   {fences.map((v,i)=><line key={i} x1={left} x2={right} y1={y(v)} y2={y(v)} stroke={gold} strokeWidth="2" strokeDasharray="7 5"/>)}
   {[...points].sort((a,b)=>Number(a.flagged)-Number(b.flagged)).map(p=><circle key={p.row} role="button" tabIndex={0} className="ssv-chart-target" aria-label={`Row ${p.row}, ${column}: ${readable(p.value)}${p.flagged?', flagged':''}`} onClick={()=>onRow(p.row)} onKeyDown={e=>activate(e,()=>onRow(p.row))} cx={rowX(p.row)} cy={y(p.value)} r={selectedRow===p.row?7:p.flagged?5:3.5} fill={p.flagged?red:teal} stroke={selectedRow===p.row?'#163f58':'none'} strokeWidth="2" opacity={p.flagged||selectedRow===p.row?1:.72}><title>{`Observation ${p.row}\n${column}: ${readable(p.value)}\n${p.flagged?'Flagged':'Regular'}`}</title></circle>)}
   {Array.from(new Set([0,.25,.5,.75,1].map(t=>Math.round(1+(maxRow-1)*t)))).map(r=><text key={r} x={rowX(r)} y="312" textAnchor="middle" fontSize="13" fill={ink}>{r}</text>)}
   <text x="510" y="355" textAnchor="middle" fontSize="15" fill={ink}>Observation / row number</text><text transform="translate(24,165) rotate(-90)" textAnchor="middle" fill={ink} fontSize="15">{column}</text>
  </>}
  {type==='box'&&(()=>{const q1=data.q1??low,q3=data.q3??high,med=data.median??(low+high)/2,wl=data.whiskerLow??low,wh=data.whiskerHigh??high;return <>
   {fences.length===2&&<><rect x={left} y="50" width={Math.max(0,x(fences[0])-left)} height="195" fill="#fde6e8"/><rect x={x(fences[0])} y="50" width={Math.max(0,x(fences[1])-x(fences[0]))} height="195" fill="#e5f5f2"/><rect x={x(fences[1])} y="50" width={Math.max(0,right-x(fences[1]))} height="195" fill="#fde6e8"/></>}
   {fences.map((v,i)=><line key={i} x1={x(v)} x2={x(v)} y1="50" y2="245" stroke={gold} strokeWidth="2" strokeDasharray="7 5"/>)}
   <line x1={x(wl)} x2={x(wh)} y1="150" y2="150" stroke={teal} strokeWidth="2"/>{[wl,wh].map((v,i)=><line key={i} x1={x(v)} x2={x(v)} y1="125" y2="175" stroke={teal} strokeWidth="2"/>)}
   <rect x={x(q1)} y="108" width={Math.max(1,x(q3)-x(q1))} height="84" fill="#d9f0ed" stroke={teal} strokeWidth="2"><title>{`Q1: ${readable(q1)}\nMedian: ${readable(med)}\nQ3: ${readable(q3)}`}</title></rect><line x1={x(med)} x2={x(med)} y1="108" y2="192" stroke={teal} strokeWidth="3"/>
   {points.filter(p=>p.flagged).map(p=><circle key={p.row} role="button" tabIndex={0} className="ssv-chart-target" cx={x(p.value)} cy={150+(p.row%5-2)*12} r={selectedRow===p.row?8:5} fill={red} stroke={selectedRow===p.row?'#163f58':'none'} strokeWidth="2" aria-label={`Flagged observation ${p.row}: ${readable(p.value)}`} onClick={()=>onRow(p.row)} onKeyDown={e=>activate(e,()=>onRow(p.row))}><title>{`Observation ${p.row}: ${readable(p.value)}`}</title></circle>)}
   {[0,.25,.5,.75,1].map(t=><text key={t} x={left+w*t} y="275" textAnchor="middle" fontSize="13" fill={ink}>{readable(min+span*t)}</text>)}<text x="510" y="330" textAnchor="middle" fontSize="15" fill={ink}>{column} · quartiles, observed whiskers and IQR fences</text>
  </>})()}
 </svg>
}
export default function CleaningCharts({data,title,onPick,file,sheet,column}:{data:PlotData|null;title:string;onPick:(row:number)=>void;file:File;sheet:string;column:string}){
 const [open,setOpen]=useState(false),[expanded,setExpanded]=useState(false),[kind,setKind]=useState<ChartType>('scatter')
 const [binCount,setBinCount]=useState(12),[selectedBin,setSelectedBin]=useState<number|null>(null),[selectedRow,setSelectedRow]=useState<number|null>(null),[page,setPage]=useState(1)
 const [result,setResult]=useState<ChartResponse|null>(null),[loading,setLoading]=useState(false),[error,setError]=useState('')
 const detailsRef=useRef<HTMLDivElement>(null)
 useEffect(()=>{if(!open||!column)return;const abort=new AbortController();setLoading(true);setError('');setResult(null);const query=new URLSearchParams({sheet,view:'chart',kind:'outliers',column,filter_value:String(binCount),group:selectedBin==null?'':String(selectedBin),focus:selectedRow==null?'':String(selectedRow),page:String(page)});fetch(`/api/excel/clean/ui?${query}`,{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:file,signal:abort.signal}).then(async r=>{const d=await r.json() as ChartResponse;if(!r.ok||d.status!=='ok')throw Error(d.error||'Unable to load visualization.');if(!abort.signal.aborted)setResult(d)}).catch(e=>{if(!abort.signal.aborted)setError(String(e.message||e))}).finally(()=>{if(!abort.signal.aborted)setLoading(false)});return()=>abort.abort()},[open,column,file,sheet,binCount,selectedBin,selectedRow,page])
 useEffect(()=>{if(result&&(selectedBin!==null||selectedRow!==null)){const frame=requestAnimationFrame(()=>detailsRef.current?.scrollIntoView({behavior:'smooth',block:'nearest'}));return()=>cancelAnimationFrame(frame)}},[result,selectedBin,selectedRow])
 useEffect(()=>{if(!expanded)return;const listener=(e:WindowEventMap['keydown'])=>{if(e.key==='Escape')setExpanded(false)};window.addEventListener('keydown',listener);return()=>window.removeEventListener('keydown',listener)},[expanded])
 const clear=()=>{setSelectedBin(null);setSelectedRow(null);setPage(1)}
 const chooseBin=(n:number)=>{setSelectedBin(n);setSelectedRow(null);setPage(1)}
 const chooseRow=(n:number)=>{setSelectedRow(n);setSelectedBin(null);setPage(1)}
 const plot=result?.plot??data,bins=array(result?.bins),records=result?.record,selected=bins.find(b=>b.index===selectedBin)
 const total=result?.total_valid??0
 const content=()=> <>
  {kind==='hist'&&<div className="ssv-chart-controls"><label>Number of bins <select value={binCount} onChange={e=>{clear();setBinCount(Number(e.target.value))}}>{[6,8,12,16,20].map(n=><option key={n}>{n}</option>)}</select></label><span>{result?`${readable(total)} valid numeric observations · full dataset`:'Loading full distribution…'}</span></div>}
  {error?<p role="alert" className="ssv-hint">{error}</p>:plot&&(kind!=='hist'||result)?<Plot data={plot} type={kind} bins={bins} total={total} column={column} onBin={chooseBin} onRow={chooseRow} selectedBin={selectedBin} selectedRow={selectedRow}/>:<p className="ssv-hint">Loading visualization…</p>}
  {kind!=='hist'&&plot&&<div className="ssv-chart-metrics"><span>Lower fence <strong>{numberLabel(plot.lo)}</strong></span><span>Q1 <strong>{numberLabel(plot.q1)}</strong></span><span>Median <strong>{numberLabel(plot.median)}</strong></span><span>Q3 <strong>{numberLabel(plot.q3)}</strong></span><span>Upper fence <strong>{numberLabel(plot.hi)}</strong></span><span>IQR <strong>{plot.q1!=null&&plot.q3!=null?readable(plot.q3-plot.q1):'—'}</strong></span></div>}
  <div className="ssv-legend"><span><i className="regular"/>Regular</span><span><i className="flagged"/>Flagged</span>{kind!=='hist'&&<span style={{color:gold}}>-- IQR fences</span>}<small>{kind==='hist'?'Counts use all finite numeric values. Click a bin for records.':`Click a point for record details. ${result&&plot&&array(plot.points).length<total?'Displayed points are sampled; thresholds use the full dataset.':''}`}</small></div>
  {(selectedBin!==null||selectedRow!==null)&&<div ref={detailsRef} className="ssv-chart-details"><div className="ssv-chart-toolbar"><strong>{selectedBin!==null?'Selected Bin — Observations':`Observation ${selectedRow}`}</strong><button type="button" className="ssv-btn ssv-btn-outline" onClick={clear}>Close</button></div>
   {selected&&<p>{rangeLabel(selected,selected.index===bins.length)} · {selected.count} observations · {selected.flagged} flagged · {total?(100*selected.count/total).toFixed(2):'0'}%</p>}
   {loading?<p className="ssv-hint">Loading records…</p>:records&&<><div className="ssv-table-scroll"><table><thead><tr><th>Row</th>{array(records.columns).map(c=><th key={c}>{c}</th>)}<th>Status</th><th>Action</th></tr></thead><tbody>{array(records.rows).map(r=><tr key={r.row}><td>{r.row}</td>{array(r.values).map((v,i)=><td key={i} className={r.flagged&&records.columns[i]===column?'ssv-flagged-cell':''}>{v}</td>)}<td>{r.flagged?'Flagged':'Regular'}</td><td>{r.flagged&&<button type="button" className="ssv-btn ssv-btn-outline ssv-btn-sm" onClick={()=>{setExpanded(false);onPick(r.row)}}>Locate in affected records</button>}</td></tr>)}</tbody></table></div><div className="ssv-pagination"><span>{records.total} records · Page {records.page} of {records.pages}</span><div><button className="ssv-btn ssv-btn-outline ssv-btn-sm" disabled={page<=1} onClick={()=>setPage(p=>p-1)}>Previous</button><button className="ssv-btn ssv-btn-outline ssv-btn-sm" disabled={page>=records.pages} onClick={()=>setPage(p=>p+1)}>Next</button></div></div></>}
  </div>}
 </>
 return <div className="ssv-charts"><button className="ssv-chart-toggle" type="button" onClick={()=>{setOpen(v=>!v);setExpanded(false)}} aria-expanded={open}><span>▥ &nbsp; Visualizations <small>Box Plot · Scatter Plot</small></span><span>{open?'Hide':'Show'} {open?'⌃':'⌄'}</span></button>
 {open&&<div className="ssv-chart-content"><div className="ssv-chart-toolbar"><strong>{title}</strong><div className="ssv-inline"><div className="ssv-segments">{([{id:'box',label:'Box Plot'},{id:'scatter',label:'Scatter Plot'}] as const).map(t=><button key={t.id} type="button" className={kind===t.id?'active':''} onClick={()=>{clear();setKind(t.id)}}>{t.label}</button>)}</div><button className="ssv-btn ssv-btn-outline" type="button" onClick={()=>setExpanded(true)}>⛶ Expand</button></div></div>{!expanded&&content()}</div>}
 {expanded&&<div className="ssv-modal" role="dialog" aria-modal="true" aria-label={`${title} expanded chart`}><div className="ssv-modal-inner"><div className="ssv-modal-head"><strong>{title} · {kind==='scatter'?'Scatter Plot':kind==='hist'?'Histogram':'Box Plot'}</strong><button className="ssv-btn ssv-btn-outline" type="button" onClick={()=>setExpanded(false)}>✕ Close</button></div>{content()}</div></div>}
 </div>
}
