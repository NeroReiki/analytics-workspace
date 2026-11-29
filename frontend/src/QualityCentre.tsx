import {studioFetch as fetch} from './datasetStorage'
import { useEffect, useState } from 'react'
import './QualityVisuals.css'
import type { CleaningPreset } from './CleaningStudio'
import VariableIssueReview from './VariableIssueReview'
import SmartRuleReview from './SmartRuleReview'
type Kind = 'missing'|'duplicates'|'outliers'|'redundancy'|'inconsistency'|'invalid'|'smart'
type Finding = {type:Kind;column:string;row:number|null;value:string|null;detail:string}
type Point = {row:number;value:number;flagged:boolean}
type Plot = {column:string;rule:string;lower:number|null;upper:number|null;center:number|null;minimum:number|null;maximum:number|null;total:number;flagged:number;points:Point[]}
type SmartRule = {id:string;column:string;label:string;reason:string;flagged:number}
type Report = {counts:Record<Kind,number>;findings:Finding[];limit:number;total_rows:number;plots:Plot[];validation_plots:Plot[];smart_plots:(Plot & {id:string;rule_label:string})[];smart_rules:SmartRule[];columns:{name:string;numeric:boolean}[]}
// Cache scans by the actual File object, worksheet, and scan settings.
// A cleaning operation creates a new File, so stale reports are never reused.
const qualityReportCache = new WeakMap<File, Map<string, Report>>()
const MAX_QUALITY_CACHE_ENTRIES_PER_FILE = 6
const categories: {key:Kind;name:string;unit:string;help:string}[] = [
 {key:'missing',name:'Missing values',unit:'cells',help:'Information is blank or unavailable.'},
 {key:'duplicates',name:'Repeated rows',unit:'extra rows',help:'Rows contain exactly the same information.'},
 {key:'outliers',name:'Unusual values',unit:'cells',help:'Numbers noticeably different from others. They may still be correct.'},
 {key:'redundancy',name:'Possibly unnecessary columns',unit:'findings',help:'Empty, identical or constant columns may be unnecessary.'},
 {key:'inconsistency',name:'Inconsistent text',unit:'cells',help:'Different capitalization or spaces may describe the same category.'},
 {key:'smart',name:'Smart validation',unit:'possible issues',help:'Automatic suggestions based on column names, formats and patterns. These are not confirmed errors.'},
 {key:'invalid',name:'Custom rules',unit:'findings',help:'Values that break rules you specify, or non-finite numbers.'}
]
const fmt=(x:number|null)=>x===null?'No limit':x.toLocaleString('en-MY',{maximumFractionDigits:4})
function ValuePlot({plot,onPick}:{plot:Plot;onPick:(row:number)=>void}) {
 const points=Array.isArray(plot.points)?plot.points:[]
 const values=[plot.minimum,plot.maximum,plot.lower,plot.upper].filter((n):n is number=>typeof n==='number'&&Number.isFinite(n))
 if(!points.length||!values.length)return <p>No finite values to plot.</p>
 const min=Math.min(...values), max=Math.max(...values), span=max-min||1, lo=min-span*.07, hi=max+span*.07
 const y=(v:number)=>28+(hi-v)/(hi-lo)*190
 const maxRow=points.reduce((max,p)=>Math.max(max,p.row),1)
 const x=(r:number)=>92+(r-1)/Math.max(1,maxRow-1)*640
 const top=y(plot.upper??hi),bottom=y(plot.lower??lo)
 return <div className="qv-plot"><h4>{plot.column}</h4><p>{plot.flagged.toLocaleString()} flagged out of {plot.total.toLocaleString()} numeric values. Red dots need review.</p>
 <div className="qv-legend"><span>● Other values</span><span className="qv-red">● Flagged values</span><span>Shaded area: {plot.rule.toLowerCase()}</span></div>
 <svg viewBox="0 0 760 260" role="img" aria-label={`Record values for ${plot.column}. ${plot.flagged} flagged.`}>
 <rect x="92" y={top} width="640" height={Math.max(0,bottom-top)} fill="#e0f3ef"/>
 {[0,1,2,3,4].map(i=>{const v=lo+(hi-lo)*i/4;return <g key={i}><line x1="92" x2="732" y1={y(v)} y2={y(v)} stroke="#d7e2ec"/><text x="84" y={y(v)+4} textAnchor="end" fontSize="10" fill="#52657b">{fmt(v)}</text></g>})}
 {[plot.lower,plot.upper].map((v,i)=>v!==null&&<line key={i} x1="92" x2="732" y1={y(v)} y2={y(v)} stroke="#0d9488" strokeWidth="1.5" strokeDasharray="5 4"/>)}
 <line x1="92" x2="732" y1="218" y2="218" stroke="#8799ac"/>
 {points.slice().sort((a,b)=>Number(a.flagged)-Number(b.flagged)).map(p=><circle key={p.row} cx={x(p.row)} cy={y(p.value)} r={p.flagged?5:3} fill={p.flagged?'#dc2626':'#147b97'} opacity={p.flagged?1:.65} tabIndex={p.flagged?0:undefined} onClick={()=>onPick(p.row)} onKeyDown={e=>{if(e.key==='Enter'||e.key===' '){e.preventDefault();onPick(p.row)}}}><title>{`Record ${p.row}: ${fmt(p.value)}${p.flagged?' (flagged)':''}`}</title></circle>)}
 <text x="412" y="245" textAnchor="middle" fontSize="12" fill="#52657b">Record number →</text></svg>
 <p className="qv-limits">{plot.rule}: <b>{fmt(plot.lower)}</b> to <b>{fmt(plot.upper)}</b>. {points.length<plot.total?`Showing ${points.length} sampled points; counts include all records.`:'All finite values shown.'} Click a red dot to review its record.</p></div>
}
export type ReviewDecision = { key: string; label: string; at: string }
export function findingKey(f: Finding): string { return JSON.stringify([f.type,f.column,f.row,f.value,f.detail]) }
const descriptions: Record<Kind,string> = {
 missing:'Some cells are blank. Missing does not mean zero.',
 duplicates:'Identical rows may be accidental or intentional.',
 outliers:'Unusual values are not necessarily wrong.',
 redundancy:'Empty, constant or identical columns may still be meaningful.',
 inconsistency:'Capitalization and spacing can create duplicate categories.',
 invalid:'Checks you configured have highlighted these records.',
 smart:'Checks suggested from names and data patterns; verify their meaning.'
}
export default function QualityCentre({file,sheet,cleaningBusy,onResolve,onDuplicates,accepted,onAccept,onUnaccept,onAcceptMany,onUnacceptMany,initialKind='missing'}:{
 file:File;sheet:string;cleaningBusy:boolean;initialKind?:Kind;onResolve:(preset:CleaningPreset)=>void;
 onDuplicates:()=>void;accepted:ReviewDecision[];onAccept:(key:string,label:string)=>void;onUnaccept:(key:string)=>void;onAcceptMany:(decisions:{key:string;label:string}[])=>void;onUnacceptMany:(keys:string[])=>void
}) {
 const [report,setReport]=useState<Report|null>(null)
 const [error,setError]=useState(''),[busy,setBusy]=useState(false),[kind,setKind]=useState<Kind>(initialKind)
 const [method,setMethod]=useState('iqr'),[threshold,setThreshold]=useState('1.5'),[uniqueKey,setUniqueKey]=useState(''),[rangeCol,setRangeCol]=useState(''),[minimum,setMinimum]=useState(''),[maximum,setMaximum]=useState('')
 const [settings,setSettings]=useState({method:'iqr',threshold:'1.5',key:'',range_column:'',minimum:'',maximum:''})
 const [graphId,setGraphId]=useState(''),[outlierColumn,setOutlierColumn]=useState('all'),[picked,setPicked]=useState<number|null>(null),[checked,setChecked]=useState<number[]>([])
 const [reviewedOnly,setReviewedOnly]=useState(false)
 const [expandedSmart,setExpandedSmart]=useState('')
 const [lastBulk,setLastBulk]=useState<{keys:string[];label:string}|null>(null)
 useEffect(()=>setLastBulk(null),[file,sheet,settings])
 useEffect(()=>{
  const cacheKey = JSON.stringify([sheet,settings])
  const cached = qualityReportCache.get(file)?.get(cacheKey)
  setChecked([]);setPicked(null);setGraphId('');setOutlierColumn('all');setError('')
  if(cached){setReport(cached);setBusy(false);return}
  const controller=new AbortController()
  setBusy(true);setReport(null)
  fetch(`/api/excel/quality?${new URLSearchParams({sheet,...settings})}`,{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:file,signal:controller.signal})
  .then(async response=>{
    const data=await response.json()
    if(!response.ok||data.status!=='ok')throw new Error(data.error||'Quality scan failed.')
    if(controller.signal.aborted)return
    const normalized:Report={...data,findings:Array.isArray(data.findings)?data.findings:[],plots:Array.isArray(data.plots)?data.plots:[],validation_plots:Array.isArray(data.validation_plots)?data.validation_plots:[],smart_plots:Array.isArray(data.smart_plots)?data.smart_plots:[],smart_rules:Array.isArray(data.smart_rules)?data.smart_rules:[],columns:Array.isArray(data.columns)?data.columns:[]}
    let entries=qualityReportCache.get(file)
    if(!entries){entries=new Map<string,Report>();qualityReportCache.set(file,entries)}
    if(entries.size>=MAX_QUALITY_CACHE_ENTRIES_PER_FILE)entries.delete(entries.keys().next().value!)
    entries.set(cacheKey,normalized)
    setReport(normalized)
  })
  .catch(e=>{if(!controller.signal.aborted)setError(e instanceof Error?e.message:'Quality scan failed.')})
  .finally(()=>{if(!controller.signal.aborted)setBusy(false)})
  return()=>controller.abort()
 },[file,sheet,settings])
 const rows=kind==='missing'?[]:(report?.findings.filter(f=>f.type===kind&&(kind!=='outliers'||outlierColumn==='all'||f.column===outlierColumn))??[])
 const reviewed = (key:string)=>accepted.some(a=>a.key===key)
 const visible=rows.slice(0,150).filter(f=>(picked===null||f.row===picked)&&(reviewedOnly?reviewed(findingKey(f)):!reviewed(findingKey(f))))
 const cols=report?.columns??[]
 const scope=(f?:Finding)=>({type:kind,...(f?{column:f.column,detail:f.detail}:kind==='outliers'&&outlierColumn!=='all'?{column:outlierColumn}:{}),settings})
 const plots=kind==='outliers'?report?.plots??[]:kind==='invalid'?report?.validation_plots??[]:kind==='smart'?report?.smart_plots??[]:[]
 const plotKey=(p:Plot)=>('id' in p?String(p.id):p.column)
 const selectedPlot=plots.find(p=>plotKey(p)===graphId)
 const flagged=categories.reduce((sum,c)=>sum+(report?.counts[c.key]??0),0)
 const acceptedInCurrent=report?.findings.filter(f=>reviewed(findingKey(f))).length??0
 const smartRules=report?.smart_rules??[]
 const currentRuleKey=(id:string)=>`smart-rule:${id}`
 const outlierRows=report?.findings.filter(f=>f.type==='outliers')??[]
 const outlierColumns=Array.from(new Set([...outlierRows.map(f=>f.column),...(report?.plots??[]).map(p=>p.column)]))
 const outlierGroups=outlierColumns.map(column=>{
   const found=outlierRows.filter(f=>f.column===column)
   const rawCount=report?.plots.find(p=>p.column===column)?.flagged??found.length
   const acceptedCount=found.filter(f=>reviewed(findingKey(f))).length
   return {column,found,rawCount,acceptedCount,pending:found.length-acceptedCount,limited:rawCount>found.length}
 })
 const displayedRawCount=kind==='outliers'&&outlierColumn!=='all'?(report?.plots.find(p=>p.column===outlierColumn)?.flagged??rows.length):(report?.counts[kind]??0)
 const outlierLimited=(report?.counts.outliers??0)>outlierRows.length
 const changeOutlierColumn=(column:string)=>{
   setOutlierColumn(column)
   setGraphId(column==='all'?'':column)
   setPicked(null)
   setChecked([])
   setReviewedOnly(false)
 }
 const acceptBulk=(items:Finding[],label:string)=>{
   const pending=items.filter(f=>!reviewed(findingKey(f)))
   if(!pending.length)return
   if(!window.confirm(`Keep ${pending.length} unusual-value finding(s) as valid for ${label}?\n\nThis only marks findings as reviewed. No source data will change.`))return
   const decisions=pending.map(f=>({key:findingKey(f),label:`Keep ${f.column}${f.row===null?'':` · record ${f.row}`} as valid (${f.detail})`}))
   onAcceptMany(decisions)
   setLastBulk({keys:decisions.map(d=>d.key),label})
 }
 const undoBulk=()=>{
   if(!lastBulk)return
   onUnacceptMany(lastBulk.keys)
   setLastBulk(null)
 }
 const keep=(f:Finding)=>{const key=findingKey(f);onAccept(key,`Keep ${f.column}${f.row!==null?` · record ${f.row}`:''} as valid (${f.detail})`)}
 const resolve=(f:Finding)=>onResolve({action:f.type==='redundancy'?'drop_column':f.type==='duplicates'?'duplicate_first':f.type==='inconsistency'?'replace_category':f.type==='missing'?'edit_cell':'edit_cell',column:f.column,row:f.row===null?'':String(f.row),source_value:f.value??'',reason:f.type==='redundancy'?f.detail:undefined,scope:f.row===null?undefined:scope(f)})
 return <section className="ss-issues" aria-label="Data quality findings">
  <div className="ss-issues-head"><div><h3>Detected issues</h3><p>Choose a category, inspect a finding, then resolve it or keep it as valid.</p></div><div className="ss-count">{busy?'Scanning…':`${flagged} raw findings · ${acceptedInCurrent} reviewed`}</div></div>
  <div className="ss-issues-grid">
   <nav className="ss-issue-nav" aria-label="Quality categories">{categories.map(c=><button key={c.key} type="button" className={`ss-issue-category ${kind===c.key?'is-active':''}`} aria-current={kind===c.key?'true':undefined} onClick={()=>{setKind(c.key);setGraphId('');setOutlierColumn('all');setPicked(null);setChecked([]);setReviewedOnly(false)}}><span>{c.name}</span><strong>{busy?'…':report?.counts[c.key]??'—'}</strong></button>)}</nav>
   <div className="ss-issue-detail">
    <div className="ss-issue-detail-head"><div><h4>{categories.find(c=>c.key===kind)?.name}</h4><p>{descriptions[kind]}</p></div><label className="ss-review-filter"><input type="checkbox" checked={reviewedOnly} onChange={e=>setReviewedOnly(e.target.checked)}/> Reviewed only</label></div>
    {busy&&<p role="status">Scanning the working dataset…</p>}
    {error&&<div className="error" role="alert">{error}</div>}
    {!busy&&report&&<>
      {kind==='missing'&&<VariableIssueReview file={file} sheet={sheet} disabled={cleaningBusy} onResolve={onResolve}/>}
      {kind==='smart'&&<div className="ss-smart-list">{smartRules.length===0?<p>No additional suggestions found. Structural checks still apply.</p>:smartRules.map(r=>{const key=currentRuleKey(r.id);const plot=report.smart_plots.find(p=>p.id===r.id);return <article key={r.id} className="ss-finding"><div className="ss-finding-header"><div><strong>{r.column}: {r.label}</strong><p>{r.reason}</p><small>{r.flagged} values flagged; a suggestion is not proof of an error</small></div><span className={`ss-finding-status ${reviewed(key)?'accepted':''}`}>{reviewed(key)?'Accepted':'Suggested'}</span></div><div className="ss-actions">{reviewed(key)?<button type="button" className="secondary" onClick={()=>onUnaccept(key)}>Reopen</button>:<button type="button" className="secondary" disabled={cleaningBusy} onClick={()=>onAccept(key,`Accept suggested rule: ${r.column} · ${r.label}`)}>Keep as valid</button>}{r.flagged>0&&<button type="button" className="secondary" disabled={cleaningBusy} onClick={()=>setExpandedSmart(v=>v===r.id?'':r.id)}>{expandedSmart===r.id?'Hide flagged records':'Review & correct values'}</button>}{plot&&<button type="button" className="secondary" aria-expanded={graphId===r.id} onClick={()=>setGraphId(graphId===r.id?'':r.id)}>{graphId===r.id?'Hide graph':'View graph'}</button>}</div>{expandedSmart===r.id&&<SmartRuleReview file={file} sheet={sheet} disabled={cleaningBusy} onResolve={onResolve} scope={{type:'smart',column:r.column,detail:`${r.label} — ${r.reason}`,settings}}/>}{plot&&graphId===r.id&&<ValuePlot plot={plot} onPick={row=>{setPicked(row);setReviewedOnly(false)}}/>}</article>})}</div>}
      {kind!=='smart'&&kind!=='redundancy'&&kind!=='missing'&&plots.length>0&&<div className="ss-graph-picker"><label>Numerical graph <select value={graphId} onChange={e=>{const next=e.target.value;setGraphId(next);if(kind==='outliers'){setOutlierColumn(next||'all');setPicked(null);setChecked([]);setReviewedOnly(false)}}}><option value="">Choose a graph (optional)</option>{plots.map(p=><option key={plotKey(p)} value={plotKey(p)}>{p.column}</option>)}</select></label>{selectedPlot&&<ValuePlot plot={selectedPlot} onPick={row=>{setPicked(row);setReviewedOnly(false)}}/>}</div>}
      {kind==='outliers'&&<section className="ss-bulk-review" aria-label="Review unusual values by variable">
        <div className="ss-bulk-header"><div><h4>Review by variable</h4><p>Mark all detected unusual values for a variable as valid without modifying their numbers.</p></div>
          <button type="button" className="secondary" disabled={cleaningBusy||outlierRows.every(f=>reviewed(findingKey(f)))||outlierLimited} onClick={()=>acceptBulk(outlierRows,'all variables')}>Keep all unusual values as valid</button>
        </div>
        <div className="ss-graph-picker" style={{marginBottom:12}}>
          <label>Filter review by variable
            <select value={outlierColumn} onChange={e=>changeOutlierColumn(e.target.value)}>
              <option value="all">All variables ({report.counts.outliers} detected)</option>
              {outlierGroups.map(g=><option value={g.column} key={g.column}>{g.column} ({g.rawCount} detected)</option>)}
            </select>
          </label>
          <p className="ss-caution">Changes the review list and chart only; no dataset values are changed.</p>
        </div>
        {outlierLimited&&<p className="ss-bulk-warning" role="status">The scan returned only {outlierRows.length} of {report.counts.outliers} unusual-value findings. Bulk approval is disabled where not all findings are loaded; you can still review the displayed findings individually.</p>}
        {outlierGroups.length===0?<p className="ss-empty">No unusual values detected.</p>:<div className="ss-bulk-groups">
          {outlierGroups.filter(g=>outlierColumn==='all'||g.column===outlierColumn).map(g=><div key={g.column} className="ss-bulk-group"><div><strong>{g.column}</strong><small>{g.acceptedCount} reviewed · {g.pending} awaiting review · {g.rawCount} detected{g.limited?' (partially loaded)':''}</small></div>
            <button type="button" className="secondary" disabled={cleaningBusy||g.pending===0||g.limited} onClick={()=>acceptBulk(g.found,g.column)}>Keep all as valid</button>
          </div>)}
        </div>}
        {lastBulk&&<div className="ss-bulk-undo"><span>Bulk review applied: {lastBulk.label} ({lastBulk.keys.length} findings).</span><button type="button" className="secondary" onClick={undoBulk}>Undo last bulk review</button></div>}
        <p className="ss-caution">Reviewed findings remain in raw counts. Reopen individual records with “Reviewed only”. Bulk approval applies to the findings from the current scan, not to future data uploads.</p>
      </section>}
      {kind==='duplicates'&&<button className="secondary" type="button" onClick={onDuplicates}>Open complete duplicate groups</button>}
      {kind!=='smart'&&kind!=='missing'&&<><div className="ss-results-top"><strong>Records to review</strong><span>{visible.length} displayed · {rows.length} loaded of {displayedRawCount} detected{displayedRawCount>rows.length?' (scan limited)':''}{kind==='outliers'&&outlierColumn!=='all'?` · ${outlierColumn}`:''}</span></div>
      {picked!==null&&<button type="button" className="secondary" onClick={()=>setPicked(null)}>Clear record {picked} filter</button>}
      {visible.length>0&&<div className="ss-actions"><button className="secondary" type="button" disabled={!checked.length||cleaningBusy} onClick={()=>onResolve({action:'remove_rows',column:'',row:checked.join(','),scope:scope()})}>Remove {checked.length} selected records…</button><button className="secondary" type="button" disabled={cleaningBusy} onClick={()=>onResolve({action:'remove_affected',column:kind==='outliers'&&outlierColumn!=='all'?outlierColumn:'',scope:scope()})}>Review all affected records…</button></div>}
      <div className="ss-findings-scroll">{visible.map((f,i)=>{const key=findingKey(f),isReviewed=reviewed(key);return <article key={`${key}:${i}`} className={`ss-finding ${isReviewed?'is-reviewed':''}`}><div className="ss-finding-header"><div><div className="ss-finding-tag">{f.row===null?'Column finding':`Record ${f.row}`} · <strong>{f.column}</strong></div><p>{f.detail}</p>{f.value!==null&&<small>Observed value: <strong>{f.value}</strong></small>}</div><span className={`ss-finding-status ${isReviewed?'accepted':''}`}>{isReviewed?'Accepted':'Needs review'}</span></div><div className="ss-actions">{f.row!==null&&<label className="ss-select-row"><input type="checkbox" checked={checked.includes(f.row)} onChange={e=>setChecked(old=>e.target.checked?[...new Set([...old,f.row!])]:old.filter(r=>r!==f.row))}/> Select row</label>}{isReviewed?<button type="button" className="secondary" onClick={()=>onUnaccept(key)}>Reopen</button>:<><button type="button" className="secondary" disabled={cleaningBusy} onClick={()=>keep(f)}>Keep as valid</button><button type="button" className="primary" disabled={cleaningBusy} onClick={()=>resolve(f)}>{f.type==='redundancy'?'Review column removal':'Resolve issue'}</button></>}{f.row!==null&&!isReviewed&&<button type="button" className="secondary" disabled={cleaningBusy} onClick={()=>onResolve({action:'remove_rows',column:f.column,row:String(f.row),scope:scope(f)})}>Remove row…</button>}</div></article>})}{visible.length===0&&<p className="ss-empty">{reviewedOnly?'No reviewed findings match these filters.':'No unreviewed findings are loaded for these filters. The scan may have returned only a subset of detected findings.'}</p>}</div>
      <p className="ss-caution">Keep as valid records a review decision and leaves the data unchanged. Counts remain visible in the raw scan. Review flags are not proof of errors.</p></>}
    </>}
   </div>
  </div>
  <details className="ss-advanced-settings"><summary>Advanced scan settings and custom rules</summary><p>Default detection runs automatically. Only add custom rules when you know what is valid for your dataset.</p><div className="quality-controls"><label>Unusual value method<select value={method} onChange={e=>{setMethod(e.target.value);setThreshold(e.target.value==='iqr'?'1.5':'3')}}><option value="iqr">Recommended (IQR)</option><option value="zscore">Distance from average</option></select></label><label>Sensitivity<input type="number" min="0.1" max="20" step="0.1" value={threshold} onChange={e=>setThreshold(e.target.value)}/></label><label>Unique identifier<select value={uniqueKey} onChange={e=>setUniqueKey(e.target.value)}><option value="">None</option>{cols.map(c=><option key={c.name} value={c.name}>{c.name}</option>)}</select></label><label>Allowed range column<select value={rangeCol} onChange={e=>setRangeCol(e.target.value)}><option value="">None</option>{cols.filter(c=>c.numeric).map(c=><option key={c.name} value={c.name}>{c.name}</option>)}</select></label><label>Minimum<input type="number" value={minimum} onChange={e=>setMinimum(e.target.value)}/></label><label>Maximum<input type="number" value={maximum} onChange={e=>setMaximum(e.target.value)}/></label><button type="button" className="primary" disabled={busy||!Number.isFinite(Number(threshold))||Number(threshold)<=0||Number(threshold)>20} onClick={()=>setSettings({method,threshold,key:uniqueKey,range_column:rangeCol,minimum,maximum})}>Run scan</button></div></details>
 </section>
}
