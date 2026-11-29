import {studioFetch as fetch} from './datasetStorage'
import {useEffect,useRef,useState} from 'react'
import {createPortal} from 'react-dom'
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
type Summary={status:string;rows:number;columns:number;counts:Record<string,number>;complete?:boolean}
const sections:{key:IssueKind;title:string;description:string}[]=[
 {key:'missing',title:'Missing Values',description:'Blank or unavailable cells'},
 {key:'duplicates',title:'Duplicate Rows',description:'Extra identical records'},
 {key:'smart',title:'Smart Validation',description:'Values that may have an invalid format'},
 {key:'inconsistency',title:'Inconsistent Text',description:'Different text forms of the same category'},
 {key:'outliers',title:'Unusual Values (Outliers)',description:'Extreme numeric observations'},
 {key:'redundancy',title:'Column Issues',description:'Empty, constant or duplicate variables'},
 {key:'custom',title:'Custom Rules',description:'Checks defined by you'},
]

// Educational help is separate from the issue navigation and cleaning actions.
const issueHelp:Record<IssueKind,{definition:string;method:string;example:string;action:string;limit:string}>={
 missing:{definition:'Missing values are cells where information is absent or unavailable.',method:'The scanner checks each column for missing entries, including NA and blank text. The count represents cells, not unique records.',example:'A district has a population value but its unemployment rate is blank. If two cells are missing in one row, the count is two.',action:'Verify the original source. Keep the value missing, use a verified replacement, or choose a suitable imputation method when justified.',limit:'A missing value is not zero. Statistical replacement is an estimate and may introduce bias.'},
 duplicates:{definition:'Duplicate rows are records with identical values across all columns.',method:'The scanner groups exact matches across the entire row and counts extra copies beyond the first.',example:'Two records for Johor Bahru in 2024 have identical values in every column. Two matching rows contribute one extra duplicate.',action:'Compare the matching records and choose which copy to retain, or keep the records if repetition is legitimate.',limit:'Records for different years or records that differ in any column are not exact duplicates. Identical records may still be legitimate.'},
 smart:{definition:'Smart Validation flags values that may be invalid according to the variable name, data type or observed value pattern.',method:'Rule-based checks and heuristics identify possible issues, such as negative age or population, invalid percentage scales, unusual calendar years, repeated identifiers, mixed numeric text and suspicious date or email formats. The rules depend on recognizable column names or patterns; they are not AI.',example:'A numeric column named age contains -25, or a column named percentage contains 120 on a presumed 0–100 scale. A predominantly numeric text column containing ABC may also be flagged.',action:'Review the matched rule and affected records. Confirm the column meaning and verify values before choosing a treatment.',limit:'A flag is not proof of an error. Automatic recognition may miss unfamiliar names, and percentage scales or repeated identifiers can be valid in context. Use Custom Rules for dataset-specific checks.'},
 inconsistency:{definition:'Inconsistent text means different written forms of a potentially identical category.',method:'The scanner groups nonblank text after trimming leading/trailing spaces and ignoring capitalization, then flags groups with more than one original form.',example:'Lubok antu, Lubok Antu and “ Lubok Antu ” may be grouped together.',action:'Confirm that the forms represent the same category, then standardize using the suggested form, Title Case or a verified replacement.',limit:'This is not fuzzy spelling matching. Different spellings or meanings are not automatically merged.'},
 outliers:{definition:'Outliers are numeric observations that fall outside a statistical reference range.',method:'The default IQR method uses Q3 − Q1. Values below Q1 − 1.5 × IQR or above Q3 + 1.5 × IQR are flagged. The scan uses finite numeric observations; very small samples or zero IQR do not produce IQR findings.',example:'Suppose Q1 = 5% and Q3 = 15%. IQR = 10 percentage points. The lower fence is 5 − 1.5 × 10 = −10%, and the upper fence is 15 + 1.5 × 10 = 30%. A poverty rate of 52.7% is above the upper fence and is flagged. These quartiles are illustrative; the actual fences depend on the dataset.',action:'Inspect the affected records and visualizations. Verify against the source and retain genuine extreme observations.',limit:'An outlier is not necessarily incorrect. Univariate IQR does not identify every multivariate anomaly.'},
 redundancy:{definition:'Column Issues identifies variables that may contain little information or duplicate another column.',method:'The scanner checks for entirely empty columns, columns with just one distinct nonmissing value and columns exactly identical to earlier columns.',example:'A column named country contains Malaysia in every nonmissing row, or two columns contain exactly identical values.',action:'Review the variable purpose and choose whether to retain or remove it.',limit:'A constant column may provide important context. Removing columns may affect later analysis.'},
 custom:{definition:'Custom Rules are user-defined conditions for locating records that require review.',method:'Choose a variable and a supported condition: greater than, less than, equal, not equal, missing or not missing. Greater/less comparisons require numeric data.',example:'Select poverty and set a greater-than rule with value 100 to find values above 100. Use a separate less-than-zero rule for negative values.',action:'Choose a condition that describes the values to flag, inspect the matching records and confirm any treatment.',limit:'The rule reflects the condition you specify, not automatic knowledge of valid data. The overview count represents configured rules, not affected cells.'}
}
function IssueHelpDialog({kind,onClose}:{kind:IssueKind;onClose:()=>void}){
 const ref=useRef<HTMLDialogElement>(null)
 useEffect(()=>{const dialog=ref.current;if(dialog&&!dialog.open)dialog.showModal();return()=>{if(dialog?.open)dialog.close()}},[])
 const info=issueHelp[kind]
 const title=sections.find(s=>s.key===kind)?.title
 return createPortal(<dialog ref={ref} className="ssv-issue-help-dialog" aria-labelledby="ssv-help-title" onCancel={e=>{e.preventDefault();onClose()}} onClick={e=>{if(e.target===e.currentTarget){const r=e.currentTarget.getBoundingClientRect();if(e.clientX<r.left||e.clientX>r.right||e.clientY<r.top||e.clientY>r.bottom)onClose()}}}>
  <div className="ssv-help-header"><div><span>DATA QUALITY GUIDE</span><h2 id="ssv-help-title">{title}</h2></div><button type="button" className="ssv-help-close" aria-label="Close explanation" onClick={onClose} autoFocus>×</button></div>
  <div className="ssv-help-body">
   <section><h3>What is it?</h3><p>{info.definition}</p></section>
   {kind==='outliers'&&<section className="ssv-help-example"><h3>What is IQR (Interquartile Range)?</h3><p>IQR measures the spread of the middle 50% of a numeric dataset. It is less sensitive to extreme values than the full range and does not require a normal distribution.</p><div style={{display:'grid',gap:6,marginTop:10}}><p><strong>Q1:</strong> 25th percentile (first quartile)</p><p><strong>Q2:</strong> 50th percentile (median)</p><p><strong>Q3:</strong> 75th percentile (third quartile)</p><p><strong>IQR = Q3 − Q1</strong></p></div><svg viewBox="0 0 500 120" width="100%" role="img" aria-label="Illustrative IQR box plot: the middle fifty percent lies between Q1 and Q3, with a median inside the box and outliers beyond the fences" style={{display:'block',marginTop:12}}><rect x="15" y="32" width="85" height="44" rx="4" fill="#fce8eb"/><rect x="100" y="32" width="300" height="44" rx="4" fill="#e0f2ef"/><rect x="400" y="32" width="85" height="44" rx="4" fill="#fce8eb"/><path d="M100 25V83M400 25V83" stroke="#b7791f" strokeDasharray="5 4"/><path d="M130 43V65M130 54H195M305 54H370M370 43V65" stroke="#087f83" strokeWidth="2" fill="none"/><rect x="195" y="38" width="110" height="32" fill="#a9dcd7" stroke="#087f83" strokeWidth="2"/><path d="M250 38V70" stroke="#087f83" strokeWidth="3"/><circle cx="45" cy="54" r="5" fill="#dc5265"/><circle cx="455" cy="54" r="5" fill="#dc5265"/><g fill="#17344a" fontSize="11" textAnchor="middle"><text x="100" y="17">Lower fence</text><text x="400" y="17">Upper fence</text><text x="195" y="94">Q1</text><text x="250" y="94">Median</text><text x="305" y="94">Q3</text><text x="250" y="113">Middle 50% (IQR)</text></g></svg><p><strong>Lower fence:</strong> Q1 − 1.5 × IQR<br/><strong>Upper fence:</strong> Q3 + 1.5 × IQR</p><p style={{marginTop:6}}>Values outside either fence are flagged as potential outliers, not automatically treated as errors. The shaded fence range is not the same as the middle 50% (the IQR box).</p></section>}
   <section><h3>How does it work?</h3><p>{info.method}</p></section>
   <section className="ssv-help-example"><h3>Example</h3><p>{info.example}</p></section>
   <section><h3>Recommended action</h3><p>{info.action}</p></section>
   <section className="ssv-help-limit"><h3>Limitations</h3><p>{info.limit}</p></section>
  </div><footer className="ssv-help-footer"><button type="button" onClick={onClose}>Got it</button></footer>
 </dialog>,document.body)
}
const helpStyles=`
.ssv .ssv-category-wrap{position:relative;min-width:0;display:flex}
.ssv .ssv-category-wrap>.ssv-category{padding-right:48px}
.ssv .ssv-category-wrap>.ssv-help-trigger{position:absolute;right:11px;top:50%;transform:translateY(-50%);width:25px;height:25px;min-height:0;padding:0;border:1px solid #a9d2d6;border-radius:50%;background:#f0f9f9;color:#087f83;font-size:13px;font-weight:700;display:grid;place-items:center;cursor:pointer;box-shadow:none;line-height:1}
.ssv .ssv-category-wrap>.ssv-help-trigger:hover{background:#087f83;color:white;border-color:#087f83}
.ssv .ssv-help-trigger:focus-visible,.ssv-issue-help-dialog button:focus-visible{outline:3px solid #62b9c2;outline-offset:3px}
.ssv-issue-help-dialog{box-sizing:border-box;width:min(650px,calc(100vw - 32px));max-height:calc(100dvh - 32px);margin:auto;padding:0;border:1px solid #d3e2eb;border-radius:16px;background:#fff;color:#17344a;box-shadow:0 24px 80px #102f4640;overflow:auto;font:inherit}
.ssv-issue-help-dialog::backdrop{background:rgba(16,47,70,.45)}
.ssv-help-header{display:flex;align-items:flex-start;justify-content:space-between;gap:16px;padding:22px 25px 16px;border-bottom:1px solid #dce8ee}
.ssv-help-header span{font-size:10px;letter-spacing:1.4px;font-weight:800;color:#087f83}.ssv-help-header h2{font-size:22px;margin:5px 0 0;color:#102f46;line-height:1.25}
.ssv-issue-help-dialog .ssv-help-close{background:#f0f7f8;color:#17344a;border:1px solid #d3e2eb;border-radius:8px;width:32px;height:32px;padding:0;font-size:22px;line-height:1;cursor:pointer;flex-shrink:0}
.ssv-help-body{padding:18px 25px;display:grid;gap:15px}.ssv-help-body section{margin:0}.ssv-help-body h3{font-size:14px;line-height:1.4;color:#087f83;margin:0 0 5px}.ssv-help-body p{font-size:13px;line-height:1.6;margin:0;color:#17344a}.ssv-help-example{padding:13px 15px;background:#edf7f7;border-radius:9px;border:1px solid #d1e8e7}.ssv-help-limit{padding:12px 15px;background:#f5f8fa;border-radius:9px;border-left:3px solid #87a9b5}.ssv-help-footer{display:flex;justify-content:flex-end;border-top:1px solid #dce8ee;padding:15px 25px}.ssv-help-footer button{background:#087f83;color:#fff;border:1px solid #087f83;border-radius:8px;padding:9px 22px;font-weight:700;cursor:pointer}
`

const count=(n:number|undefined)=>n===undefined?'—':n.toLocaleString('en-MY')
export default function CleaningWorkspace({file,original,sheet,columns,currentRows,history,cursor,busy,onApply,accepted,onAccept,onUnaccept}: {
 file:File;original:File;sheet:string;columns:Column[];columnQuality:Profile[];originalRows:number;currentRows:number;dirty:boolean;
 history:HistoryEntry[];cursor:number;busy:boolean;onApply:(r:CleanRequest)=>Promise<void>;
 onReset:()=>Promise<void>;onDuplicates:()=>void;accepted:ReviewDecision[];onAccept:(key:string,label:string)=>void;onUnaccept:(key:string)=>void;onAcceptMany?:(items:{key:string;label:string}[])=>void;onUnacceptMany?:(keys:string[])=>void
}){
 const [view,setView]=useState<View>('overview')
 const [kind,setKind]=useState<IssueKind>('missing')
 const [helpKind,setHelpKind]=useState<IssueKind|null>(null)
 const [summary,setSummary]=useState<Summary|null>(null)
 const [summaryBusy,setSummaryBusy]=useState(false)
 const [summaryError,setSummaryError]=useState('')
 const [rules,setRules]=useState<CustomRule[]>([])
 const [identity,setIdentity]=useState({original,sheet})
 if(identity.original!==original||identity.sheet!==sheet){
  setIdentity({original,sheet});setView('overview');setKind('missing');setRules([]);setHelpKind(null)
 }
 useEffect(()=>{
  const controller=new AbortController()
  setSummaryBusy(true);setSummary(null);setSummaryError('')
  const scan=async()=>{
   for(const stage of ['missing','duplicates','all']){
    if(controller.signal.aborted)return
    try{
     const r=await fetch(`/api/excel/clean/summary?${new URLSearchParams({sheet,stage})}`,{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:file,signal:controller.signal})
     const d=await r.json() as Summary & {error?:string}
     if(!r.ok||d.status!=='ok')throw Error(d.error||'Unable to scan.')
     if(controller.signal.aborted)return
     setSummary(prev=>({...d,counts:{...prev?.counts,...d.counts}}))
     if(d.complete||stage==='all'){setSummaryError('');return}
    }catch(e){
     if(controller.signal.aborted)return
     if(stage==='all')setSummaryError(e instanceof Error?e.message:String(e))
    }
   }
  }
  void scan().finally(()=>{if(!controller.signal.aborted)setSummaryBusy(false)})
  return()=>controller.abort()
 },[file,sheet])
 const choose=(k:IssueKind)=>{setKind(k);setView('detail')}
 return <div className="ss-workspace ssv">
  <style>{helpStyles}</style>
  {helpKind!==null&&<IssueHelpDialog key={helpKind} kind={helpKind} onClose={()=>setHelpKind(null)}/>}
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
   <div className="ssv-section-heading"><div><h3>Detected Issues</h3><p>Select a category to review its affected records, or click ? to learn about the check.</p></div><span className="ssv-tag">{summaryBusy?'Scanning…':summaryError?'Scan unavailable':'Counts only'}</span></div>
   {summaryError&&<div className="ssv-error" role="alert">{summaryError}</div>}
   <div className="ssv-category-grid">{sections.map((s,i)=><div key={s.key} className="ssv-category-wrap"><button type="button" className="ssv-category" disabled={busy} onClick={()=>choose(s.key)}>
    <span className="ssv-order">{String(i+1).padStart(2,'0')}</span><span className="ssv-category-label"><strong>{s.title}</strong><small>{s.description}</small></span><b>{s.key==='custom'?rules.length:typeof summary?.counts[s.key]==='number'?count(Math.max(0,summary.counts[s.key]-reviewedCount(accepted,s.key))):summaryBusy?'…':'—'}</b><span className="ssv-chevron">›</span>
   </button><button type="button" className="ssv-help-trigger" aria-label={`Learn about ${s.title}`} aria-haspopup="dialog" title={`Learn about ${s.title}`} onClick={()=>setHelpKind(s.key)}>?</button></div>)}</div>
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
