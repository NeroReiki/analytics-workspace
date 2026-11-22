import {useState} from 'react'
import QualityCentre from './QualityCentre'
import type {ReviewDecision} from './QualityCentre'
import CleaningStudio from './CleaningStudio'
import type {CleanRequest,CleaningPreset} from './CleaningStudio'
import type {HistoryEntry} from './CleaningHistory'
import FinalDatasetPreview from './FinalDatasetPreview'
import './CleaningWorkspace.css'

type Column={name:string;type:string}
type Profile={name?:string;column?:string;type:string;missing?:number;unique_values?:number}
type View='issues'|'resolve'|'dataset'
export default function CleaningWorkspace({file,original,sheet,columns,columnQuality,originalRows,currentRows,dirty,history,cursor,busy,onApply,onReset,onDuplicates,accepted,onAccept,onUnaccept}:{
 file:File;original:File;sheet:string;columns:Column[];columnQuality:Profile[];originalRows:number;currentRows:number;dirty:boolean;
 history:HistoryEntry[];cursor:number;busy:boolean;onApply:(r:CleanRequest)=>Promise<void>;
 onReset:()=>Promise<void>;onDuplicates:()=>void; accepted:ReviewDecision[];onAccept:(key:string,label:string)=>void;onUnaccept:(key:string)=>void
}) {
 const [view,setView]=useState<View>('issues')
 const [preset,setPreset]=useState<CleaningPreset|null>(null)
 const [initialId,setInitialId]=useState({original,sheet})
 if(initialId.original!==original||initialId.sheet!==sheet){setInitialId({original,sheet});setView('issues');setPreset(null)}
 const accept=onAccept
 const unaccept=onUnaccept
 const resolve=(p:CleaningPreset)=>{setPreset({...p});setView('resolve')}
 const reset=async()=>{await onReset();setPreset(null)}
 const apply=async(r:CleanRequest)=>{await onApply(r);setPreset(null)}
 const tabs:{key:View;label:string;desc:string}[]=[{key:'issues',label:'Issues',desc:'Inspect and decide'},{key:'resolve',label:'Resolve',desc:'Preview and apply'},{key:'dataset',label:'Dataset',desc:'Before and after'}]
 return <div className="ss-workspace">
  <div className="ss-workspace-heading"><div><div className="clean-kicker">DATA CLEANING WORKSPACE</div><h2>Review, resolve, and verify</h2><p>{sheet} · {currentRows.toLocaleString()} records · {columns.length} columns · Original upload preserved</p></div><span className="clean-status">{cursor} data changes · {accepted.length} accepted findings</span></div>
  <nav className="ss-workspace-tabs" aria-label="Cleaning workspace tabs">{tabs.map(t=><button key={t.key} type="button" className={view===t.key?'is-active':''} aria-current={view===t.key?'page':undefined} onClick={()=>setView(t.key)}><strong>{t.label}</strong><small>{t.desc}</small></button>)}</nav>
  <div className="ss-workspace-content">
  {view==='issues'&&<><QualityCentre file={file} sheet={sheet} cleaningBusy={busy} onResolve={resolve} onDuplicates={onDuplicates} accepted={accepted} onAccept={accept} onUnaccept={unaccept}/><details className="ss-column-inventory"><summary>Column inventory ({columnQuality.length})</summary><div className="table-scroll"><table><thead><tr><th>Column</th><th>Type</th><th>Missing</th><th>Unique</th></tr></thead><tbody>{columnQuality.map((c,i)=><tr key={i}><td>{c.column??c.name}</td><td>{c.type}</td><td>{c.missing??0}</td><td>{c.unique_values??'—'}</td></tr>)}</tbody></table></div></details></>}
  {view==='resolve'&&<CleaningStudio file={file} sheet={sheet} columns={columns} originalRows={originalRows} currentRows={currentRows} dirty={dirty} operations={cursor} busy={busy} preset={preset} onApply={apply} onReset={reset}/>}
  {view==='dataset'&&<FinalDatasetPreview file={file} original={original} sheet={sheet} history={history} cursor={cursor}/>}
  </div>
  <div className="ss-workspace-footer"><span>Only confirmed cleaning actions modify the working dataset. Use Data preparation history in the sidebar to review changes and export.</span><button type="button" className="secondary" onClick={()=>setView('dataset')}>Preview cleaned data</button></div>
 </div>
}
