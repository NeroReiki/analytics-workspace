import {studioFetch as fetch} from './datasetStorage'
import { useEffect, useState } from 'react'

type RecordRow={row:number;values:Record<string,string>}
type Page={columns:string[];rows:RecordRow[];total:number}
function normalise<T,>(v:T[]|T|undefined):T[]{return Array.isArray(v)?v:v===undefined?[]:[v]}
export default function ColumnRemovalReview({file,sheet,column,reason,acknowledged,onAcknowledge}:{file:File;sheet:string;column:string;reason:string;acknowledged:boolean;onAcknowledge:(v:boolean)=>void}){
  const [data,setData]=useState<Page|null>(null)
  const [loading,setLoading]=useState(true)
  const [error,setError]=useState('')
  useEffect(()=>{
    const c=new AbortController();setLoading(true);setError('');setData(null);onAcknowledge(false)
    const params=new URLSearchParams({sheet,page:'1'})
    fetch(`/api/excel/clean/rows?${params}`,{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:file,signal:c.signal})
      .then(async r=>{const d=await r.json();if(!r.ok||d.status!=='ok')throw new Error(d.error||'Could not load column preview.');return d})
      .then(d=>{if(!c.signal.aborted)setData({columns:normalise<string>(d.columns),rows:normalise<RecordRow>(d.rows),total:Number(d.total)||0})})
      .catch(e=>{if(!c.signal.aborted)setError(e instanceof Error?e.message:'Unable to load preview.')})
      .finally(()=>{if(!c.signal.aborted)setLoading(false)})
    return()=>c.abort()
  },[file,sheet,column,onAcknowledge])
  const available=!!data?.columns.includes(column)
  const position=available?data!.columns.indexOf(column)+1:0
  const sample=data?.rows.slice(0,8)??[]
  const values=sample.map(r=>r.values?.[column]??'Missing')
  const missing=values.filter(v=>v==='Missing').length
  const unique=[...new Set(values)]
  const match=reason.match(/Identical to this earlier column\s*·\s*(.+)$/)
  const identical=match?.[1]?.trim()
  return <div className="clean-column-review">
    <div className="clean-column-review-head"><div><h4>Column removal review</h4><p>This is exactly the column you are about to remove. Nothing is deleted until you apply the change.</p></div><span className="clean-column-name">{column}</span></div>
    <div className="clean-column-summary"><div><small>Selected column</small><strong>{column}</strong></div><div><small>Position</small><strong>{position?`${position} of ${data?.columns.length}`:'Loading…'}</strong></div><div><small>Records affected</small><strong>{data?data.total.toLocaleString():'…'}</strong></div></div>
    <p className="clean-explain"><strong>Why it was suggested:</strong> {reason||'You selected this column. Confirm whether it is needed before removing it.'}</p>
    {identical&&<p className="clean-column-caution">The scan found that <strong>{column}</strong> duplicates <strong>{identical}</strong>. The earlier column is kept, but check which name and meaning your analysis needs.</p>}
    {!identical&&<p className="clean-column-caution">A constant or empty column can still be important (for example, study year or population group). This is only a suggestion.</p>}
    {loading&&<p role="status">Loading actual values from the working worksheet…</p>}
    {error&&<div className="error" role="alert">{error}</div>}
    {data&&!available&&<p role="alert">This column is no longer in the working worksheet. Choose another column.</p>}
    {available&&<><div className="table-scroll"><table><thead><tr><th>Record</th><th>Value in {column}</th></tr></thead><tbody>{sample.map((r,i)=><tr key={`${r.row}-${i}`}><td>{r.row}</td><td>{r.values?.[column]??'Missing'}</td></tr>)}</tbody></table></div><p className="clean-explain">Showing {sample.length} of {data!.total.toLocaleString()} records. In this sample: {unique.length} distinct displayed values and {missing} missing entries. These sample counts do not describe the whole column.</p>
    <label className="clean-confirm"><input type="checkbox" checked={acknowledged} onChange={e=>onAcknowledge(e.target.checked)}/><span>I reviewed <strong>{column}</strong> and understand that removing it deletes the entire column from the working dataset. I can undo it during this session.</span></label></>}
  </div>
}
