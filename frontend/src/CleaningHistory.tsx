import {studioFetch as fetch} from './datasetStorage'
import { useEffect, useState } from 'react'
import type { CleanRequest } from './CleaningStudio'
import type { TransformRequest } from './TransformationStudio'

type Change={row:number;before:string;after:string}
export type HistoryEntry={file:File;label:string;action:string;column:string;affected:number;unit:string;rowsBefore:number;rowsAfter:number;at:string;changes:Change[];request?:CleanRequest;transform?:TransformRequest}
type QualitySummary={rows:number;columns:number;counts:Record<string,number>}
const comparisonRows: {name:string;read:(s:QualitySummary)=>number}[]=[
  {name:'Total records',read:s=>s.rows},{name:'Total columns',read:s=>s.columns},
  {name:'Missing cells',read:s=>s.counts.missing},{name:'Extra repeated rows',read:s=>s.counts.duplicates},
  {name:'Non-finite numerical values',read:s=>s.counts.invalid},{name:'Unusual values (IQR)',read:s=>s.counts.outliers}, {name:'Inconsistent text',read:s=>s.counts.inconsistency},
  {name:'Possibly unnecessary columns (findings)',read:s=>s.counts.redundancy},{name:'Smart validation (possible issues)',read:s=>s.counts.smart}
]
function download(content:Blob,name:string){const url=URL.createObjectURL(content);const a=document.createElement('a');a.href=url;a.download=name;document.body.appendChild(a);a.click();a.remove();window.setTimeout(()=>URL.revokeObjectURL(url),30000)}
// Protect report CSV text from spreadsheet formula interpretation. Raw dataset exports preserve values.
function csvCell(value:unknown):string{let s=String(value??'');if(typeof value==='string'&&/^[\s\uFEFF]*[=+\-@\t\r]/.test(s))s="'"+s;return '"'+s.replace(/"/g,'""')+'"'}
function csvBlob(rows:unknown[][]){return new Blob(['\uFEFF'+rows.map(r=>r.map(csvCell).join(',')).join('\r\n')+'\r\n'],{type:'text/csv;charset=utf-8'})}
async function api(file:File,path:string,params:Record<string,string>,signal?:AbortSignal){
  const r=await fetch(`/api/excel/clean/${path}?${new URLSearchParams(params)}`,{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:file,signal});const d=await r.json();if(!r.ok||d.status!=='ok')throw new Error(d.error||'Request could not be completed.');return d
}
export default function CleaningHistory({file,original,sheet,history,cursor,busy,onRemove,onReset}:{file:File;original:File;sheet:string;history:HistoryEntry[];cursor:number;busy:boolean;onRemove:(index:number)=>Promise<void>;onReset:()=>Promise<void>}){
  const [baseline,setBaseline]=useState<{file:File;sheet:string;data:QualitySummary}|null>(null)
  const [current,setCurrent]=useState<{file:File;sheet:string;data:QualitySummary}|null>(null)
  const [summaryError,setSummaryError]=useState('')
  const [baselineError,setBaselineError]=useState('')
  const [error,setError]=useState('')
  const [exporting,setExporting]=useState(false)
  const [navigating,setNavigating]=useState(false)
  useEffect(()=>{const c=new AbortController();setBaseline(null);setBaselineError('');api(original,'summary',{sheet},c.signal).then(d=>{if(!c.signal.aborted)setBaseline({file:original,sheet,data:d})}).catch(e=>{if(!c.signal.aborted)setBaselineError(e instanceof Error?e.message:'Original quality summary unavailable.')});return()=>c.abort()},[original,sheet])
  useEffect(()=>{const c=new AbortController();setCurrent(null);setSummaryError('');if(file===original)return()=>c.abort();api(file,'summary',{sheet},c.signal).then(d=>{if(!c.signal.aborted)setCurrent({file,sheet,data:d})}).catch(e=>{if(!c.signal.aborted)setSummaryError(e instanceof Error?e.message:'Current quality summary unavailable.')});return()=>c.abort()},[file,original,sheet])
  const before=baseline?.file===original&&baseline.sheet===sheet?baseline.data:null
  const after=file===original?before:current?.file===file&&current.sheet===sheet?current.data:null
  const blocked=busy||navigating||exporting
  const stem=original.name.replace(/\.[^.]+$/,'')+'_'+sheet.replace(/[\\/:*?"<>|]/g,'_')
  async function removeChange(index:number){
    const h=history[index]
    const later=cursor-index-1
    if(!window.confirm(`Remove data preparation step ${index+1}: ${h.label}?\n\n${later?`Stat Studio will rebuild the working dataset and reapply ${later} later change(s). If a later action cannot be safely replayed, the removal will be cancelled.\n\n`:''}The original upload will remain unchanged.`))return
    setError('');setNavigating(true)
    try{await onRemove(index)}catch(e){setError(e instanceof Error?e.message:'Could not remove this change.')}
    finally{setNavigating(false)}
  }
  async function reset(){if(!window.confirm('Reset to the original dataset and clear the entire undo/redo history?'))return;setError('');setNavigating(true);try{await onReset()}catch(e){setError(e instanceof Error?e.message:'Reset failed.')}finally{setNavigating(false)}}
  async function exportData(format:'xlsx'|'csv'){
    if(format==='csv'&&!window.confirm('CSV stores raw values without Excel data types. When opened in a spreadsheet, text beginning with formula characters may be interpreted as formulas. Import as text where necessary. Continue?'))return
    setExporting(true);setError('');try{const d=await api(file,'export',{sheet,format});if(typeof d.download_id==='string' && /^[a-f0-9]{32}$/.test(d.download_id)){const a=document.createElement('a');a.href=`/api/studio/download/${d.download_id}?name=${encodeURIComponent(`${stem}_cleaned.csv`)}`;document.body.appendChild(a);a.click();a.remove();return}if(typeof d.content!=='string')throw new Error('Missing export content.');const bytes=Uint8Array.from(atob(d.content),ch=>ch.charCodeAt(0));download(new Blob([bytes],{type:format==='xlsx'?'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet':'text/csv;charset=utf-8'}),`${stem}_cleaned.${format}`)}catch(e){setError(e instanceof Error?e.message:'Export failed.')}finally{setExporting(false)}
  }
  function exportHistory(){
    const rows:unknown[][]=[['Step','Status','Applied at (UTC)','Action','Column','Affected','Unit','Records before','Records after','Replacement method','Request details (JSON)','Sample changes (JSON, first 20)']]
    history.forEach((h,i)=>rows.push([i+1,i<cursor?'Applied':'Undone (redo available)',h.at,h.label,h.column,h.affected,h.unit,h.rowsBefore,h.rowsAfter,h.request?.recommendation??'',JSON.stringify(h.request??(h.transform?{...h.transform,other:h.transform.other?.name??null}:{})),JSON.stringify(h.changes)]))
    download(csvBlob(rows),`${stem}_preparation_history.csv`)
  }
  function exportQuality(){if(!before||!after)return;const rows:unknown[][]=[['Indicator','Original','Current','Current minus original'],...comparisonRows.map(r=>[r.name,r.read(before),r.read(after),r.read(after)-r.read(before)])];rows.push(['Scope','Selected worksheet; default quality checks (1.5 IQR); smart findings are not confirmed errors.']);download(csvBlob(rows),`${stem}_quality_comparison.csv`)}
  return <section className="clean-studio" aria-label="Data preparation history and export">
    <div className="clean-heading"><div><div className="clean-kicker">PREPARATION SESSION</div><h3>Applied changes</h3><p>Review each applied change. Use × to remove a specific action; the dataset and later actions will be recalculated.</p></div><span className="clean-status">{cursor} applied</span></div>
    <div className="clean-buttons"><button type="button" className="secondary" disabled={blocked||!history.length} onClick={()=>void reset()}>Reset and clear history</button></div>
    {history.length?<div className="clean-history-list">{history.map((h,i)=><details key={`${h.at}-${i}`} className={i<cursor?'clean-history-item':'clean-history-item undone'}><summary><span className="clean-history-title"><strong>{i+1}. {h.label}</strong></span><span className="clean-history-meta"><span>{i<cursor?'Applied':'Undone'} · {h.affected.toLocaleString()} {h.unit}</span>{i<cursor&&<button type="button" className="clean-remove-change" aria-label={`Remove preparation step ${i+1}: ${h.label}`} title="Remove this change" disabled={blocked} onClick={e=>{e.preventDefault();e.stopPropagation();void removeChange(i)}}>×</button>}</span></summary><p>{new Date(h.at).toLocaleString()} · Records: {h.rowsBefore.toLocaleString()} → {h.rowsAfter.toLocaleString()}</p>{h.request?.recommendation&&<p>Replacement suggestion used: {h.request.recommendation} (estimate, not verified).</p>}{h.changes.length>0&&<div className="table-scroll"><table><thead><tr><th>Record at time of action</th><th>Before</th><th>After</th></tr></thead><tbody>{h.changes.map((c,j)=><tr key={j}><td>{c.row||'Column'}</td><td>{c.before}</td><td>{c.after}</td></tr>)}</tbody></table></div>}<small>Preview sample, up to 20 changes. Only applied steps can be removed. The original dataset remains untouched.</small></details>)}</div>:<p className="clean-explain">No cleaning or transformation actions have been applied yet.</p>}
    <p className="clean-explain">Removing an earlier step reconstructs the working dataset from the original and reapplies later steps. The process stops if a dependent edit cannot be safely replayed. Up to 30 actions and 150 MB of working snapshots per session; closing or refreshing clears history.</p>
    <div className="clean-preview"><h4>Before and after quality comparison</h4><p className="clean-explain">Same default checks on both versions (IQR sensitivity 1.5). Counts may change when rows or columns are removed, and smart findings are not necessarily errors.</p>
    {(baselineError||summaryError)&&<div className="error" role="alert">{baselineError||summaryError}</div>}
    {before&&after?<div className="table-scroll"><table><thead><tr><th>Indicator</th><th>Original</th><th>Current</th><th>Change</th></tr></thead><tbody>{comparisonRows.map(r=>{const a=r.read(before),b=r.read(after),d=b-a;return <tr key={r.name}><td>{r.name}</td><td>{a.toLocaleString()}</td><td>{b.toLocaleString()}</td><td>{d>0?'+':''}{d.toLocaleString()}</td></tr>})}</tbody></table></div>:!baselineError&&!summaryError?<p role="status">Comparing original and working dataset…</p>:null}</div>
    <div className="clean-preview"><h4>Export current working dataset</h4><p className="clean-explain">Exports contain the selected worksheet only — not the full original workbook. Reports include cleaning and transformation operations and comparison counts; the operation report contains sample original values.</p><div className="clean-buttons"><button className="primary" type="button" disabled={blocked} onClick={()=>void exportData('xlsx')}>{exporting?'Exporting…':'Download Excel'}</button><button className="secondary" type="button" disabled={blocked} onClick={()=>void exportData('csv')}>Download CSV</button><button className="secondary" type="button" disabled={blocked||!history.length} onClick={exportHistory}>Preparation history CSV</button><button className="secondary" type="button" disabled={blocked||!before||!after} onClick={exportQuality}>Quality comparison CSV</button></div></div>
    {error&&<div className="error" role="alert">{error}</div>}
  </section>
}
