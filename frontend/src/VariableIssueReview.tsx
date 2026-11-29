import {studioFetch as fetch} from './datasetStorage'
import {useEffect,useMemo,useState} from 'react'
import type {CleaningPreset} from './CleaningStudio'

type ColumnInfo = {column:string;type:string;missing:number;total:number;invalid_numeric:number;numeric_candidate:boolean}
type Item = {row:number;value:string}
type Review = {total:number;page:number;pages:number;rows:Item[]}
type IssueKind = 'missing'|'invalid_numeric'

export default function VariableIssueReview({file,sheet,disabled,onResolve}:{file:File;sheet:string;disabled:boolean;onResolve:(p:CleaningPreset)=>void}){
 const [columns,setColumns]=useState<ColumnInfo[]>([])
 const [loading,setLoading]=useState(false),[error,setError]=useState('')
 const [kind,setKind]=useState<IssueKind>('missing')
 const [query,setQuery]=useState(''),[column,setColumn]=useState(''),[page,setPage]=useState(1)
 const [review,setReview]=useState<Review|null>(null),[loadingRows,setLoadingRows]=useState(false)
 useEffect(()=>{
  const c=new AbortController();setLoading(true);setError('');setColumns([]);setReview(null);setColumn('')
  fetch(`/api/excel/clean/inspect?${new URLSearchParams({sheet})}`,{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:file,signal:c.signal})
   .then(async r=>{const d=await r.json();if(!r.ok||d.status!=='ok')throw Error(d.error||'Summary failed');if(!c.signal.aborted)setColumns(Array.isArray(d.columns)?d.columns:d.columns?[d.columns]:[])})
   .catch(e=>{if(!c.signal.aborted)setError(String(e.message||e))}).finally(()=>{if(!c.signal.aborted)setLoading(false)})
  return()=>c.abort()
 },[file,sheet])
 const candidates=useMemo(()=>columns.filter(c=>kind==='missing'?c.missing>0:c.invalid_numeric>0).filter(c=>c.column.toLowerCase().includes(query.toLowerCase())).sort((a,b)=>kind==='missing'?b.missing-a.missing:b.invalid_numeric-a.invalid_numeric),[columns,kind,query])
 useEffect(()=>{setColumn('');setPage(1);setReview(null)},[kind])
 useEffect(()=>{
  if(!column){setReview(null);return}
  const c=new AbortController();setReview(null);setLoadingRows(true)
  fetch(`/api/excel/clean/inspect-rows?${new URLSearchParams({sheet,column,kind,page:String(page)})}`,{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:file,signal:c.signal})
   .then(async r=>{const d=await r.json();if(!r.ok||d.status!=='ok')throw Error(d.error||'Unable to load records');if(!c.signal.aborted)setReview({...d,rows:Array.isArray(d.rows)?d.rows:d.rows?[d.rows]:[]})})
   .catch(e=>{if(!c.signal.aborted)setError(String(e.message||e))}).finally(()=>{if(!c.signal.aborted)setLoadingRows(false)})
  return()=>c.abort()
 },[file,sheet,kind,column,page])
 const chosen=columns.find(c=>c.column===column)
 const count=(c:ColumnInfo)=>kind==='missing'?c.missing:c.invalid_numeric
 return <section className="ss-variable-review" style={{display:'grid',gap:16}}>
  <div><h4 style={{marginBottom:4}}>Clean by variable</h4><p>Review a summary first. Only 25 affected records are loaded when you select a variable.</p></div>
  <div className="clean-buttons">
   <button className={kind==='missing'?'primary':'secondary'} type="button" onClick={()=>setKind('missing')}>Missing values</button>
   <button className={kind==='invalid_numeric'?'primary':'secondary'} type="button" onClick={()=>setKind('invalid_numeric')}>Text in numeric columns</button>
  </div>
  <label>Find a variable<input type="search" value={query} onChange={e=>setQuery(e.target.value)} placeholder="Search column names…"/></label>
  {loading&&<p role="status">Calculating variable summaries…</p>}
  {error&&<p role="alert" className="error">{error}</p>}
  {!loading&&<div className="table-scroll" style={{maxHeight:310,overflow:'auto',border:'1px solid #dbe5ed',borderRadius:12}}><table><thead><tr><th>Variable</th><th>Missing / invalid</th><th>Share</th><th>Review</th></tr></thead><tbody>
   {candidates.map(c=><tr key={c.column}><td><strong>{c.column}</strong><small style={{display:'block',opacity:.7}}>{c.type}</small></td><td>{count(c).toLocaleString()}</td><td>{(100*count(c)/Math.max(1,c.total)).toFixed(1)}%</td><td><button className="secondary" type="button" onClick={()=>{setColumn(c.column);setPage(1);setError('')}}>Review</button></td></tr>)}
   {!candidates.length&&<tr><td colSpan={4}>No matching variable. For numeric-text detection, a column must contain at least 70% valid numeric values among nonmissing cells; identifiers are excluded.</td></tr>}
  </tbody></table></div>}
  {chosen&&<div style={{padding:16,border:'1px solid #bcd8dc',borderRadius:14,background:'#f4fafb',color:'#14314a',display:'grid',gap:12}}>
   <div><h4 style={{margin:'0 0 6px'}}>{chosen.column}</h4><p style={{margin:0}}>{count(chosen).toLocaleString()} affected {kind==='missing'?'missing':'non-numeric text'} cells · {(100*count(chosen)/Math.max(1,chosen.total)).toFixed(1)}% of {chosen.total.toLocaleString()} records</p></div>
   {kind==='missing'?<div className="clean-buttons"><button type="button" className="primary" disabled={disabled} onClick={()=>onResolve({action:'missing_custom',column})}>Choose treatment for all missing values</button><button type="button" className="secondary" disabled={disabled} onClick={()=>onResolve({action:'missing_mode',column})}>Review mode treatment</button></div>
   :<div><p><strong>Suggested:</strong> If this really is a numeric variable, mark unparseable text as missing. Valid numeric-looking entries are converted to numbers. Verify the column meaning before applying.</p><button type="button" className="primary" disabled={disabled} onClick={()=>onResolve({action:'invalid_numeric_to_missing',column})}>Preview bulk conversion to missing</button></div>}
   {loadingRows?<p>Loading 25 records…</p>:review&&<><div className="table-scroll" style={{maxHeight:300,overflow:'auto'}}><table><thead><tr><th>Record</th><th>Current value</th><th>Quick fix</th></tr></thead><tbody>{review.rows.map(item=><tr key={item.row}><td>{item.row}</td><td>{item.value}</td><td><button type="button" className="secondary" disabled={disabled} onClick={()=>onResolve({action:'mark_missing',column,row:String(item.row),source_value:item.value})}>Mark missing</button> <button type="button" className="secondary" disabled={disabled} onClick={()=>onResolve({action:'edit_cell',column,row:String(item.row),source_value:item.value})}>Correct value</button></td></tr>)}</tbody></table></div><div className="clean-buttons"><button type="button" className="secondary" disabled={page<=1} onClick={()=>setPage(p=>p-1)}>Previous</button><span>Page {review.page} of {review.pages} · {review.total.toLocaleString()} matches</span><button type="button" className="secondary" disabled={page>=review.pages} onClick={()=>setPage(p=>p+1)}>Next</button></div></>}
   <small>Only the working copy changes after preview and confirmation. The original file stays unchanged.</small>
  </div>}
 </section>
}
