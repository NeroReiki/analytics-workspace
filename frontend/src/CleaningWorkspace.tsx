import {useEffect,useState} from 'react'
import CleaningFindFix, {type IssueKind, type CustomRule} from './CleaningFindFix'
import type {CleanRequest} from './CleaningStudio'
import type {HistoryEntry} from './CleaningHistory'
import type {ReviewDecision} from './QualityCentre'
import FinalDatasetPreview from './FinalDatasetPreview'
import {reviewedCount} from './CleaningReview'
import './CleaningWorkspace.css'
import './CleaningRedesign.css'

type Column={name:string;type:string}
type Profile={name?:string;column?:string;type:string;missing?:number;unique_values?:number}
type View='overview'|'detail'|'dataset'
type Summary={status:string;rows:number;columns:number;counts:Record<string,number>}
const sections:{key:IssueKind;title:string;description:string}[]=[
 {key:'missing',title:'Missing Values',description:'Blank or unavailable cells'},
 {key:'duplicates',title:'Duplicate Rows',description:'Extra identical records'},
 {key:'smart',title:'Smart Validation',description:'Values that may have an invalid format'},
 {key:'inconsistency',title:'Inconsistent Text',description:'Different text forms of the same category'},
 {key:'outliers',title:'Unusual Values (Outliers)',description:'Extreme numeric observations'},
 {key:'redundancy',title:'Column Issues',description:'Empty, constant or duplicate variables'},
 {key:'custom',title:'Custom Rules',description:'Checks defined by you'},
]
const count=(n:number|undefined)=>n===undefined?'—':n.toLocaleString('en-MY')
export default function CleaningWorkspace({file,original,sheet,columns,currentRows,history,cursor,busy,onApply,accepted,onAccept,onUnaccept}: {
 file:File;original:File;sheet:string;columns:Column[];columnQuality:Profile[];originalRows:number;currentRows:number;dirty:boolean;
 history:HistoryEntry[];cursor:number;busy:boolean;onApply:(r:CleanRequest)=>Promise<void>;
 onReset:()=>Promise<void>;onDuplicates:()=>void;accepted:ReviewDecision[];onAccept:(key:string,label:string)=>void;onUnaccept:(key:string)=>void;onAcceptMany?:(items:{key:string;label:string}[])=>void;onUnacceptMany?:(keys:string[])=>void
}){
 const [view,setView]=useState<View>('overview')
 const [kind,setKind]=useState<IssueKind>('missing')
 const [summary,setSummary]=useState<Summary|null>(null)
 const [summaryBusy,setSummaryBusy]=useState(false)
 const [summaryError,setSummaryError]=useState('')
 const [rules,setRules]=useState<CustomRule[]>([])
 const [identity,setIdentity]=useState({original,sheet})
 if(identity.original!==original||identity.sheet!==sheet){
  setIdentity({original,sheet});setView('overview');setKind('missing');setRules([])
 }
 useEffect(()=>{
  const controller=new AbortController()
  setSummaryBusy(true);setSummary(null);setSummaryError('')
  fetch(`/api/excel/clean/summary?${new URLSearchParams({sheet})}`,{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:file,signal:controller.signal})
   .then(async r=>{const d=await r.json();if(!r.ok||d.status!=='ok')throw Error(d.error||'Unable to scan.');if(!controller.signal.aborted)setSummary(d)})
   .catch(e=>{if(!controller.signal.aborted)setSummaryError(String(e.message||e))})
   .finally(()=>{if(!controller.signal.aborted)setSummaryBusy(false)})
  return()=>controller.abort()
 },[file,sheet])
 const choose=(k:IssueKind)=>{setKind(k);setView('detail')}
 return <div className="ss-workspace ssv">
  <header className="ssv-header">
   <div><span className="ssv-eyebrow">STAT STUDIO / DATA QUALITY</span><h2>Data Cleaning</h2><p>Find issues, review records and apply only the corrections you choose.</p></div>
   <span className="ssv-preserved">Original file preserved</span>
  </header>
  <div className="ssv-compact-stats"><span><strong>{count(currentRows)}</strong> records</span><span><strong>{count(columns.length)}</strong> variables</span><span><strong>{count(cursor)}</strong> applied changes</span></div>
  <nav className="ssv-tabs" aria-label="Data cleaning views">
   <button type="button" className={view==='overview'||view==='detail'?'active':''} onClick={()=>setView('overview')}>Find &amp; Fix</button>
   <button type="button" className={view==='dataset'?'active':''} onClick={()=>setView('dataset')}>Review Changes</button>
  </nav>
  {view==='overview'&&<section className="ssv-section">
   <div className="ssv-section-heading"><div><h3>Detected Issues</h3><p>Select a category to review its affected records.</p></div><span className="ssv-tag">{summaryBusy?'Scanning…':'Counts only'}</span></div>
   {summaryError&&<div className="ssv-error" role="alert">{summaryError}</div>}
   <div className="ssv-category-grid">{sections.map((s,i)=><button type="button" key={s.key} className="ssv-category" disabled={busy} onClick={()=>choose(s.key)}>
    <span className="ssv-order">{String(i+1).padStart(2,'0')}</span><span className="ssv-category-label"><strong>{s.title}</strong><small>{s.description}</small></span><b>{s.key==='custom'?rules.length:summaryBusy?'…':count(Math.max(0,(summary?.counts[s.key]??0)-reviewedCount(accepted,s.key)))}</b><span className="ssv-chevron">›</span>
   </button>)}</div>
   <p className="ssv-hint">Counts show unresolved findings; confirmed Keep Original reviews are excluded. Reopen a review to restore its count. Counts can overlap between checks. Missing values count cells, and duplicate rows count extra copies.</p>
  </section>}
  {view==='detail'&&<section className="ssv-section">
   <div className="ssv-back"><button className="ssv-btn ssv-btn-outline" type="button" onClick={()=>setView('overview')}>← Back to Issues</button><strong>{sections.find(x=>x.key===kind)?.title}</strong></div>
   <CleaningFindFix key={`${sheet}:${kind}`} kind={kind} file={file} sheet={sheet} columns={columns} busy={busy} rules={rules} setRules={setRules} accepted={accepted} onAccept={onAccept} onUnaccept={onUnaccept} onApply={onApply}/>
  </section>}
  {view==='dataset'&&<section className="ssv-section"><h3>Review Changes</h3><FinalDatasetPreview file={file} original={original} sheet={sheet} history={history} cursor={cursor}/></section>}
  <footer className="ssv-footer"><span>Only confirmed actions change the working copy. Use Review Changes or the preparation history to undo.</span><button type="button" className="ssv-btn ssv-btn-outline" onClick={()=>setView('dataset')}>View Working Dataset</button></footer>
 </div>
}
