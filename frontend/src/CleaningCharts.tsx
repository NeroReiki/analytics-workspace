import {useState} from 'react'

export type PlotData={ids?:number[];lo?:number|null;hi?:number|null;q1?:number|null;q3?:number|null;median?:number|null;points?:{row:number;value:number;flagged:boolean}[]}
type ChartType='scatter'|'hist'|'box'
const readable=(n:number)=>Number(n.toFixed(2)).toLocaleString('en-MY')
function Plot({data,type,onPick}:{data:PlotData;type:ChartType;onPick:(row:number)=>void}){
 const points=Array.isArray(data.points)?data.points:[]
 const vals=points.map(p=>p.value).filter(Number.isFinite)
 if(!vals.length)return <p className="ssv-hint">There are no numeric observations available for this chart.</p>
 const low=Math.min(...vals),high=Math.max(...vals),span=high-low||1
 const y=(v:number)=>200-(v-low)/span*165
 const maxRow=Math.max(1,...points.map(p=>p.row))
 const hist=Array.from({length:12},(_,i)=>{
  const start=low+i*span/12,end=low+(i+1)*span/12
  return points.filter(p=>p.value>=start&&(i===11?p.value<=end:p.value<end)).length
 })
 const ymax=Math.max(...hist,1)
 const q1=data.q1??low,q3=data.q3??high,med=data.median??(low+high)/2
 return <svg className="ssv-chart-svg" viewBox="0 0 660 280" role="img" aria-label={`${type} chart of numeric values and flagged observations`}>
  {type==='scatter'&&<>
   {[0,.25,.5,.75,1].map(t=><g key={t}><line x1="58" x2="610" y1={200-165*t} y2={200-165*t} stroke="#dce7eb"/><text x="52" y={204-165*t} textAnchor="end" fontSize="11" fill="#607589">{readable(low+span*t)}</text></g>)}
   <line x1="58" x2="610" y1="200" y2="200" stroke="#8aa4b0"/>
   {data.lo!=null&&data.hi!=null&&Number.isFinite(data.lo)&&Number.isFinite(data.hi)&&<rect x="58" y={Math.max(35,Math.min(200,y(Math.max(data.lo,data.hi))))} width="552" height={Math.max(0,Math.min(200,Math.max(y(data.lo),y(data.hi)))-Math.max(35,Math.min(200,Math.min(y(data.lo),y(data.hi)))))} fill="#0d9488" fillOpacity=".08"/>}
   {[data.lo,data.hi].filter((v):v is number=>v!=null&&Number.isFinite(v)).map((v,i)=><line key={i} x1="58" x2="610" y1={y(v)} y2={y(v)} stroke="#df8a18" strokeWidth="2" strokeDasharray="7 5"/>)}
   {points.map(p=><circle key={p.row} cx={65+(p.row-1)/Math.max(1,maxRow-1)*530} cy={y(p.value)} r={p.flagged?5.5:3.5} fill={p.flagged?'#e45665':'#0d9488'} opacity={p.flagged?1:.65} tabIndex={p.flagged?0:undefined} role={p.flagged?'button':undefined} onClick={()=>p.flagged&&onPick(p.row)} onKeyDown={e=>{if(p.flagged&&(e.key==='Enter'||e.key===' ')){e.preventDefault();onPick(p.row)}}}><title>{`Record ${p.row}: ${readable(p.value)}${p.flagged?' — flagged':''}`}</title></circle>)}
   <text x="330" y="246" fontSize="12" fill="#526878" textAnchor="middle">Record number</text>
  </>}
  {type==='hist'&&<>
   {[0,.25,.5,.75,1].map(t=><g key={t}><line x1="58" x2="606" y1={200-165*t} y2={200-165*t} stroke="#e0e9ed"/><text x="52" y={204-165*t} fontSize="11" textAnchor="end" fill="#526878">{Math.round(ymax*t)}</text></g>)}
   {hist.map((n,i)=><rect key={i} x={60+i*45} y={200-n/ymax*165} width="41" height={n/ymax*165} rx="2" fill="#0d9488"/>)}
   <text x="58" y="224" fontSize="11" fill="#526878">{readable(low)}</text><text x="606" y="224" textAnchor="end" fontSize="11" fill="#526878">{readable(high)}</text>
   <text x="330" y="246" fontSize="12" fill="#526878" textAnchor="middle">Value range · histogram of sampled observations</text>
  </>}
  {type==='box'&&(()=>{
   // Include both detection fences in the scale, even when a threshold is outside observed values.
   const hasLo=data.lo!==null&&data.lo!==undefined&&Number.isFinite(data.lo)
   const hasHi=data.hi!==null&&data.hi!==undefined&&Number.isFinite(data.hi)
   const lower=hasLo?Number(data.lo):low
   const upper=hasHi?Number(data.hi):high
   const domainLo=Math.min(low,lower)
   const domainHi=Math.max(high,upper)
   const domainSpan=domainHi-domainLo||1
   const xBox=(v:number)=>58+(v-domainLo)/domainSpan*540
   const bandStart=Math.min(xBox(lower),xBox(upper))
   const bandWidth=Math.abs(xBox(upper)-xBox(lower))
   // Whiskers end at observed non-outlier values, not at the IQR fences.
   const normalValues=points.filter(p=>!p.flagged).map(p=>p.value)
   const whiskerLow=normalValues.length?Math.min(...normalValues):Math.max(low,lower)
   const whiskerHigh=normalValues.length?Math.max(...normalValues):Math.min(high,upper)
   const labels=[{key:'Lower',value:lower,visible:hasLo},{key:'Upper',value:upper,visible:hasHi}]
   return <>
    {hasLo&&hasHi&&<rect x={bandStart} y="39" width={bandWidth} height="154" fill="#0d9488" fillOpacity=".10" rx="3"/>}
    {labels.filter(t=>t.visible).map(t=><g key={t.key}>
     <line x1={xBox(t.value)} x2={xBox(t.value)} y1="30" y2="196" stroke="#df8a18" strokeWidth="2" strokeDasharray="7 5"/>

    </g>)}
    <line x1={xBox(whiskerLow)} x2={xBox(whiskerHigh)} y1="119" y2="119" stroke="#0d9488" strokeWidth="2"/>
    <line x1={xBox(whiskerLow)} x2={xBox(whiskerLow)} y1="99" y2="139" stroke="#0d9488" strokeWidth="2"/>
    <line x1={xBox(whiskerHigh)} x2={xBox(whiskerHigh)} y1="99" y2="139" stroke="#0d9488" strokeWidth="2"/>
    <rect x={xBox(q1)} y="87" width={Math.max(1,xBox(q3)-xBox(q1))} height="64" fill="#0d948833" stroke="#0d9488" strokeWidth="2"/>
    <line x1={xBox(med)} x2={xBox(med)} y1="87" y2="151" stroke="#0d9488" strokeWidth="3"/>
    {points.filter(p=>p.flagged).map(p=><circle key={p.row} cx={xBox(p.value)} cy={119+(p.row%3-1)*8} r="5" fill="#e45665" onClick={()=>onPick(p.row)}><title>Record {p.row}: {readable(p.value)}</title></circle>)}
    {[0,.25,.5,.75,1].map(t=><text key={t} x={58+540*t} y="208" fontSize="11" textAnchor="middle" fill="#526878">{readable(domainLo+domainSpan*t)}</text>)}
    <text x="330" y="262" fontSize="12" fill="#526878" textAnchor="middle">Values · quartiles, whiskers and IQR fences</text>
   </>
  })()}
 </svg>
}
function ThresholdSummary({data,type}:{data:PlotData;type:ChartType}){
 if(type==='hist')return null
 const lo=data.lo,hi=data.hi
 const lower=lo!=null&&Number.isFinite(lo)?readable(lo):'Not available'
 const upper=hi!=null&&Number.isFinite(hi)?readable(hi):'Not available'
 return <div style={{display:'flex',flexWrap:'wrap',gap:'12px 24px',alignItems:'center',padding:'10px 12px',marginTop:'4px',border:'1px solid #d6e6e9',borderRadius:'9px',background:'#f4faf9',fontSize:'12px',color:'#365769'}} aria-label="Outlier detection threshold summary">
  <strong style={{color:'#244759'}}>IQR thresholds</strong>
  <span><span style={{color:'#607589'}}>Lower:</span> <strong>{lower}</strong></span>
  <span><span style={{color:'#607589'}}>Upper:</span> <strong>{upper}</strong></span>
  <span style={{color:'#607589'}}>Shaded area = between thresholds</span>
 </div>
}
export default function CleaningCharts({data,title,onPick}:{data:PlotData|null;title:string;onPick:(row:number)=>void}){
 const [open,setOpen]=useState(false)
 const [expanded,setExpanded]=useState(false)
 const [kind,setKind]=useState<ChartType>('scatter')
 return <div className="ssv-charts">
  <button className="ssv-chart-toggle" type="button" onClick={()=>{setOpen(v=>!v);setExpanded(false)}} aria-expanded={open}><span>▥ &nbsp; Visualizations <small>Box Plot · Histogram · Scatter Plot</small></span><span>{open?'Hide':'Show'} {open?'⌃':'⌄'}</span></button>
  {open&&<div className="ssv-chart-content"><div className="ssv-chart-toolbar"><strong>{title}</strong><div className="ssv-inline"><div className="ssv-segments">{([{id:'box',label:'Box Plot'},{id:'hist',label:'Histogram'},{id:'scatter',label:'Scatter Plot'}] as const).map(t=><button key={t.id} type="button" className={kind===t.id?'active':''} onClick={()=>setKind(t.id)}>{t.label}</button>)}</div><button className="ssv-btn ssv-btn-outline" type="button" onClick={()=>setExpanded(true)}>⛶ Expand</button></div></div>
    {data?<><Plot data={data} type={kind} onPick={onPick}/><ThresholdSummary data={data} type={kind}/></>:<p className="ssv-hint">Loading visualization…</p>}
    <div className="ssv-legend"><span><i className="regular"/>Regular</span><span><i className="flagged"/>Flagged</span>{(kind==='scatter'||kind==='box')&&<span style={{color:'#a45c08'}}>-- Detection thresholds (lower / upper)</span>}<small>Chart points may be sampled; record counts use the full dataset.</small></div>
   </div>}
  {expanded&&<div className="ssv-modal" role="dialog" aria-modal="true" aria-label={`${title} expanded chart`}><div className="ssv-modal-inner"><div className="ssv-modal-head"><strong>{title} · {kind==='scatter'?'Scatter Plot':kind==='hist'?'Histogram':'Box Plot'}</strong><button className="ssv-btn ssv-btn-outline" type="button" onClick={()=>setExpanded(false)}>✕ Close</button></div>{data&&<><Plot data={data} type={kind} onPick={row=>{setExpanded(false);onPick(row)}}/><ThresholdSummary data={data} type={kind}/></>}<p className="ssv-hint">Click a flagged point to locate its record in the table.</p></div></div>}
 </div>
}
