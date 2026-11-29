import {studioFetch as fetch} from './datasetStorage'
import { useEffect, useState } from 'react'

export type AffectedScope = { type: string; column?: string; detail?: string; settings: Record<string,string> }
type RowRecord = { row: number; values: Record<string,string> }
type RowPage = { total: number; page: number; pages: number; columns: string[]; rows: RowRecord[] }
const LIMIT=200
export default function RowPicker({file,sheet,scope,selected,onChange,disabled,readOnly=false}:{file:File;sheet:string;scope?:AffectedScope;selected:number[];onChange:(rows:number[])=>void;disabled:boolean;readOnly?:boolean}) {
  const scopeKey=scope?JSON.stringify(scope):''
  const [page,setPage]=useState(1)
  const [selectedOnly,setSelectedOnly]=useState(!readOnly&&selected.length>0)
  const selectionKey=selectedOnly&&!readOnly&&selected.length?selected.join(','):'' 
  const [response,setResponse]=useState<{file:File;sheet:string;scopeKey:string;selectionKey:string;page:number;data:RowPage}|null>(null)
  const [error,setError]=useState('')
  const [loading,setLoading]=useState(false)
  useEffect(()=>{setPage(1)},[file,sheet,scopeKey,selectionKey])
  useEffect(()=>{
    const abort=new AbortController();setLoading(true);setError('')
    fetch(`/api/excel/clean/rows?${new URLSearchParams({sheet,page:String(page),scope:scopeKey,selected_rows:selectionKey})}`,{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:file,signal:abort.signal}).then(async r=>{
      const d=await r.json()
      if(!r.ok||d.status!=='ok')throw new Error(d.error||'Unable to review records.')
      if(!abort.signal.aborted)setResponse({file,sheet,scopeKey,selectionKey,page,data:{...d,columns:Array.isArray(d.columns)?d.columns:d.columns?[d.columns]:[],rows:Array.isArray(d.rows)?d.rows:d.rows?[d.rows]:[]}})
    }).catch((e:unknown)=>{if(!abort.signal.aborted){setResponse(null);setError(e instanceof Error?e.message:'Unable to review records.')}}).finally(()=>{if(!abort.signal.aborted)setLoading(false)})
    return()=>abort.abort()
  },[file,sheet,scopeKey,selectionKey,page])
  const data=response?.file===file&&response.sheet===sheet&&response.scopeKey===scopeKey&&response.selectionKey===selectionKey&&response.page===page?response.data:null
  const rows=data?.rows??[]
  const all=rows.length>0&&rows.every(r=>selected.includes(r.row))
  const togglePage=(on:boolean)=>{
    const ids=rows.map(r=>r.row)
    onChange(on?[...new Set([...selected,...ids])].slice(0,LIMIT):selected.filter(n=>!ids.includes(n)))
  }
  const selectable=!disabled&&!loading&&!!data
  return <div className="clean-row-picker">
    <div className="clean-heading"><div><h4>{scope?'Review affected records':'Choose records to remove'}</h4><p>{scope?'Only rows matching the selected check are shown.':'Record numbers refer to the current working worksheet, excluding the header.'} All columns are shown; scroll horizontally to review them.</p></div>{!readOnly&&<span className="clean-status">{selected.length} selected</span>}</div>
    {!readOnly&&<div className="clean-buttons"><button type="button" className="secondary" disabled={disabled||!selected.length} onClick={()=>{setSelectedOnly(false);onChange([])}}>Clear selection</button><button type="button" className="secondary" disabled={disabled||(!selectedOnly&&!selected.length)} onClick={()=>{setSelectedOnly(!selectedOnly);setPage(1)}}>{selectedOnly?'Show all available records':'Review selected records only'}</button>{scope&&<small>Selected rows remain selected when you navigate between pages.</small>}<small>Up to {LIMIT} records per manual removal.</small></div>}
    {error&&<div className="error" role="alert">{error}</div>}
    {loading&&<p aria-live="polite">Loading record details…</p>}
    {data&&<><p className="clean-explain">{data.total.toLocaleString()} {selectionKey?'selected records':scope?'matching records':'records'} · Page {data.page} of {data.pages}</p>
    <div className="table-scroll clean-row-table"><table><thead><tr>{!readOnly&&<th><input type="checkbox" aria-label="Select all records on this page" checked={all} disabled={!selectable||!rows.length||(!all&&selected.length>=LIMIT)} onChange={e=>togglePage(e.target.checked)}/></th>}<th>Record</th>{data.columns.map(c=><th key={c}>{c}</th>)}</tr></thead><tbody>{rows.map(r=><tr key={r.row} className={selected.includes(r.row)?'clean-selected-row':''}>{!readOnly&&<td><input type="checkbox" aria-label={`Select record ${r.row}`} checked={selected.includes(r.row)} disabled={!selectable||(!selected.includes(r.row)&&selected.length>=LIMIT)} onChange={e=>onChange(e.target.checked?[...new Set([...selected,r.row])]:selected.filter(i=>i!==r.row))}/></td>}<td>{r.row}</td>{data.columns.map(c=><td key={c} title={r.values?.[c]??'Missing'}>{r.values?.[c]??'Missing'}</td>)}</tr>)}</tbody></table></div>
    {!rows.length&&<p>No records match this selection.</p>}
    <div className="clean-buttons"><button type="button" className="secondary" disabled={loading||(!readOnly&&disabled)||data.page<=1} onClick={()=>setPage(data.page-1)}>Previous page</button><button type="button" className="secondary" disabled={loading||(!readOnly&&disabled)||data.page>=data.pages} onClick={()=>setPage(data.page+1)}>Next page</button></div></>}
    {!readOnly&&selected.length>0&&<details><summary>Selected record numbers ({selected.length})</summary><p className="clean-selected-ids">{selected.slice().sort((a,b)=>a-b).join(', ')}</p></details>}
  </div>
}
