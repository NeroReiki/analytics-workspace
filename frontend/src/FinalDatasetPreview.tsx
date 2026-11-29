import {studioFetch as fetch} from './datasetStorage'
import { useEffect, useState } from 'react'
import type { HistoryEntry } from './CleaningHistory'

type DataRow={row:number;values:Record<string,string>}
type Page={columns:string[];rows:DataRow[];total:number;pages:number}
type State={file:File;sheet:string;data:Page}|null
function normalise<T,>(v:T[]|T|undefined):T[]{return Array.isArray(v)?v:v===undefined?[]:[v]}
function usePage(file:File,sheet:string){
 const [state,setState]=useState<State>(null),[error,setError]=useState(''),[loading,setLoading]=useState(true)
 useEffect(()=>{const c=new AbortController();setState(null);setError('');setLoading(true)
  fetch(`/api/excel/clean/rows?${new URLSearchParams({sheet,page:'1'})}`,{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:file,signal:c.signal})
   .then(async r=>{const d=await r.json();if(!r.ok||d.status!=='ok')throw new Error(d.error||'Could not load dataset preview.');return d})
   .then(d=>{if(!c.signal.aborted)setState({file,sheet,data:{columns:normalise<string>(d.columns),rows:normalise<DataRow>(d.rows),total:Number(d.total)||0,pages:Number(d.pages)||1}})})
   .catch(e=>{if(!c.signal.aborted)setError(e instanceof Error?e.message:'Could not load preview.')})
   .finally(()=>{if(!c.signal.aborted)setLoading(false)})
  return()=>c.abort()
 },[file,sheet])
 return {data:state?.file===file&&state.sheet===sheet?state.data:null,error,loading}
}
export default function FinalDatasetPreview({file,original,sheet,history,cursor}:{file:File;original:File;sheet:string;history:HistoryEntry[];cursor:number}){
 const current=usePage(file,sheet)
 const before=usePage(original,sheet)
 const [showOriginal,setShowOriginal]=useState(false)
 const selected=showOriginal?before:current
 const removed=(before.data?.columns??[]).filter(c=>!(current.data?.columns??[]).includes(c))
 const added=(current.data?.columns??[]).filter(c=>!(before.data?.columns??[]).includes(c))
 const operations=history.slice(0,cursor)
 const visible=selected.data?.rows.slice(0,10)??[]
 return <section className="clean-final-review" aria-label="Final cleaned dataset preview">
  <div className="clean-column-review-head"><div><div className="clean-kicker">END-OF-CLEANING REVIEW</div><h3>Preview your cleaned dataset</h3><p>Inspect the actual working worksheet before downloading it. Compare with the original upload at any time.</p></div><span className="clean-status">{operations.length} changes applied</span></div>
  <div className="clean-column-summary"><div><small>Original records</small><strong>{before.data?.total.toLocaleString()??'…'}</strong></div><div><small>Current records</small><strong>{current.data?.total.toLocaleString()??'…'}</strong></div><div><small>Current columns</small><strong>{current.data?.columns.length??'…'}</strong></div></div>
  {(current.error||before.error)&&<p className="error" role="alert">{current.error||before.error}</p>}
  {(current.loading||before.loading)&&<p role="status">Preparing original and cleaned worksheet previews…</p>}
  {before.data&&current.data&&<><div className="clean-schema-diff"><div><strong>Removed columns ({removed.length})</strong>{removed.length?<p>{removed.join(', ')}</p>:<p>None</p>}</div><div><strong>Added columns ({added.length})</strong>{added.length?<p>{added.join(', ')}</p>:<p>None</p>}</div></div>
  <details className="clean-operation-summary"><summary>Review applied changes ({operations.length})</summary>{operations.length?<ol>{operations.map((h,i)=><li key={`${h.at}-${i}`}><strong>{h.label}</strong> — {h.affected} {h.unit}{h.column?` · ${h.column}`:''}</li>)}</ol>:<p>Current dataset is identical to your original upload.</p>}</details>
  <div className="clean-buttons"><button type="button" className={!showOriginal?'primary':'secondary'} onClick={()=>setShowOriginal(false)}>Cleaned dataset</button><button type="button" className={showOriginal?'primary':'secondary'} onClick={()=>setShowOriginal(true)}>Original dataset</button></div>
  <p className="clean-explain">Viewing <strong>{showOriginal?'original':'cleaned working'}</strong> worksheet — {selected.data?.total.toLocaleString()} rows × {selected.data?.columns.length} columns. Scroll horizontally to inspect all fields.</p>
  <div className="table-scroll clean-final-table"><table><thead><tr><th>Record</th>{(selected.data?.columns??[]).map(c=><th key={c}>{c}</th>)}</tr></thead><tbody>{visible.map((r,i)=><tr key={`${r.row}-${i}`}><td>{r.row}</td>{(selected.data?.columns??[]).map(c=><td key={c} title={r.values?.[c]??'Missing'}>{r.values?.[c]??'Missing'}</td>)}</tr>)}</tbody></table></div>
  <p className="clean-explain">Previewing the first {visible.length} rows only. The Excel and CSV export buttons below download the complete current worksheet. Removing a history step also updates this preview.</p></>}
 </section>
}
