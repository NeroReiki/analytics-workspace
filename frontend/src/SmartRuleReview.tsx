import {studioFetch as fetch} from './datasetStorage'
import {useEffect,useState} from 'react'
import type {CleaningPreset} from './CleaningStudio'

type Scope={type:'smart';column:string;detail:string;settings:{method:string;threshold:string;key:string;range_column:string;minimum:string;maximum:string}}
type InspectRow={row:number;values:string[]}
type Response={status:'ok';total:number;page:number;pages:number;columns:string[];rows:InspectRow[]}
export default function SmartRuleReview({file,sheet,scope,onResolve,disabled}:{file:File;sheet:string;scope:Scope;onResolve:(p:CleaningPreset)=>void;disabled:boolean}){
 const [page,setPage]=useState(1),[result,setResult]=useState<Response|null>(null)
 const [error,setError]=useState(''),[busy,setBusy]=useState(false)
 useEffect(()=>setPage(1),[file,sheet,scope.column,scope.detail])
 useEffect(()=>{
  const c=new AbortController();setBusy(true);setError('');setResult(null)
  const params=new URLSearchParams({sheet,page:String(page),scope:JSON.stringify(scope)})
  fetch(`/api/excel/clean/rows?${params}`,{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:file,signal:c.signal})
   .then(async r=>{const d=await r.json();if(!r.ok||d.status!=='ok')throw Error(d.error||'Could not load affected records');if(!c.signal.aborted)setResult({...d,columns:Array.isArray(d.columns)?d.columns:[d.columns],rows:Array.isArray(d.rows)?d.rows:d.rows?[d.rows]:[]})})
   .catch(e=>{if(!c.signal.aborted)setError(e instanceof Error?e.message:String(e))})
   .finally(()=>{if(!c.signal.aborted)setBusy(false)})
  return()=>c.abort()
 },[file,sheet,page,scope.column,scope.detail,scope.settings.method,scope.settings.threshold,scope.settings.key,scope.settings.range_column,scope.settings.minimum,scope.settings.maximum])
 const idx=result?.columns.findIndex(c=>c===scope.column)??-1
 return <div style={{border:'1px solid #bbd5de',borderRadius:12,padding:14,marginTop:10,background:'#f7fbfd',color:'#18334c',display:'grid',gap:12}}>
  <div><strong>Review flagged {scope.column} values</strong><p style={{margin:'5px 0'}}>Select a row to correct just that cell. No record number entry needed.</p></div>
  {busy&&<p role="status">Loading affected records…</p>}{error&&<p role="alert">{error}</p>}
  {result&&<>
   <p style={{margin:0}}>{result.total.toLocaleString()} matched records · Page {result.page} of {result.pages}</p>
   <div className="table-scroll" style={{maxHeight:360,overflow:'auto'}}><table><thead><tr><th>Record</th><th>{scope.column} (current value)</th><th>Fix this cell</th></tr></thead><tbody>
    {result.rows.map(r=>{const v=idx>=0?r.values[idx]:'—';return <tr key={r.row}><td>{r.row}</td><td>{v}</td><td style={{whiteSpace:'nowrap'}}><button type="button" className="secondary" disabled={disabled} onClick={()=>onResolve({action:'mark_missing',column:scope.column,row:String(r.row),source_value:v,scope})}>Mark missing</button>{' '}<button type="button" className="primary" disabled={disabled} onClick={()=>onResolve({action:'edit_cell',column:scope.column,row:String(r.row),source_value:v,scope})}>Correct value</button></td></tr>})}
   </tbody></table></div>
   <div className="clean-buttons"><button className="secondary" type="button" disabled={page===1} onClick={()=>setPage(p=>p-1)}>Previous</button><button className="secondary" type="button" disabled={page>=result.pages} onClick={()=>setPage(p=>p+1)}>Next</button></div>
   {result.total>0&&<button className="secondary" type="button" disabled={disabled} onClick={()=>onResolve({action:'mark_affected_missing',column:scope.column,scope})}>Preview marking all {result.total.toLocaleString()} flagged {scope.column} cells as missing (keep all rows)</button>}
   <small>Only the flagged cells in {scope.column} will change. Preview is required before applying. Other columns and rows are preserved.</small>
  </>}
 </div>
}
