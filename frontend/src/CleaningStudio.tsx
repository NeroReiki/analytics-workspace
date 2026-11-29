import {studioFetch as fetch} from './datasetStorage'
import { useEffect, useRef, useState } from 'react'
import './CleaningStudio.css'
import RowPicker, { type AffectedScope } from './RowPicker'
import ColumnRemovalReview from './ColumnRemovalReview'

type Column = { name: string; type: string }
export type CleanRequest = { action: string; column: string; replacement: string; row?: string; source_value?: string; recommendation?: string }
export type CleaningPreset = { action: string; column: string; row?: string; source_value?: string; scope?: AffectedScope; reason?: string }
type Recommendation = { method: string; value: string; reason: string }
type RecommendationReport = { current: string; candidates: Recommendation[]; reference_count: number; note: string; missing_count?: number; total_count?: number; missing_percent?: number; recommended_action?: string; recommended_reason?: string }
type Change = { row: number; before: string; after: string }
type Plan = { status: string; label: string; affected: number; rows_before: number; rows_after: number; changes: Change[]; preview_limit: number; unit?: string; columns_before?: number; columns_after?: number }
const actions = [
  { value: 'remove_rows', label: 'Remove selected rows', explanation: 'Choose individual records from the table. All values in these records will be removed.' },
  { value: 'mark_affected_missing', label: 'Mark flagged cells as missing (keep rows)', explanation: 'Only clears cells flagged by this Smart Validation rule in the selected variable. All records and other columns are retained.' },
  { value: 'remove_affected', label: 'Remove all affected rows', explanation: 'Remove every distinct row matching the selected quality check, including records beyond the displayed sample.' },
  { value: 'edit_cell', label: 'Correct an individual value', explanation: 'Enter the record number and the correct value from the source. Only this cell changes.' },
  { value: 'mark_missing', label: 'Mark a value as missing', explanation: 'Clear one cell when the original value cannot be verified. Other cells stay unchanged.' },
  { value: 'remove_record', label: 'Exclude one record', explanation: 'Remove the entire selected record. Review all other information in the row before applying.' },
  { value: 'replace_category', label: 'Rename or merge an exact category', explanation: 'Replace all exact matches in a text column. Capitalization and spaces matter.' },
  { value: 'trim_text', label: 'Remove extra spaces around text', explanation: 'Trim the beginning and end of each text value. Blank-only values become missing.' },
  { value: 'uppercase_text', label: 'Standardize text to UPPERCASE', explanation: 'Remove outer spaces and convert text to uppercase.' },
  { value: 'lowercase_text', label: 'Standardize text to lowercase', explanation: 'Remove outer spaces and convert text to lowercase.' },
  { value: 'drop_column', label: 'Remove an unnecessary column', explanation: 'Remove the whole column from the working dataset. Check that it is not needed for later analysis.' },
  { value: 'convert_numeric', label: 'Convert column to numbers', explanation: 'Converts only if every nonblank value is a valid number. Invalid values are not silently discarded.' },
  { value: 'convert_text', label: 'Convert column to text', explanation: 'Keep the displayed values as text rather than numbers or dates.' },
  { value: 'convert_logical', label: 'Convert column to True/False', explanation: 'Accepts TRUE, FALSE, 1 and 0 only.' },
  { value: 'convert_date', label: 'Convert column to dates', explanation: 'Accepts valid YYYY-MM-DD dates; refuses to discard existing time information.' },
  { value: 'duplicate_first', label: 'Remove repeated rows — keep first', explanation: 'Keep the first copy of each identical row and remove later copies.' },
  { value: 'duplicate_last', label: 'Remove repeated rows — keep last', explanation: 'Keep the last copy of each identical row and remove earlier copies.' },
  { value: 'invalid_numeric_to_missing', label: 'Convert numeric text; mark invalid text as missing', explanation: 'For text columns with at least 70% valid numeric values: retain valid numbers, replace unparseable text with missing, and convert the column to numeric. Review every change first.' },
  { value: 'column_mark_missing', label: 'Mark every value in a variable as missing', explanation: 'Clear all nonmissing cells in a whole column. This is destructive: only use when the entire variable is untrustworthy, and check the preview carefully.' },
  { value: 'missing_median', label: 'Fill blanks with the middle value (median)', explanation: 'Use the median of existing valid numbers. A middle value is less affected by very large or small observations.' },
  { value: 'missing_mean', label: 'Fill blanks with the average', explanation: 'Use the average of existing valid numbers. Large or small values can strongly affect this replacement.' },
  { value: 'missing_mode', label: 'Fill blanks with the most common value', explanation: 'Use the most frequent existing value. If several values tie, choose a replacement yourself.' },
  { value: 'missing_custom', label: 'Fill blanks with a value I enter', explanation: 'Use your chosen replacement. The value must match the column type.' },
  { value: 'missing_remove', label: 'Remove rows with missing values', explanation: 'Remove entire rows with blanks in the selected column, including information in other columns.' },
]
export async function requestCleaning(file: File, sheet: string, request: CleanRequest, stage: 'preview' | 'apply', signal?: AbortSignal): Promise<Plan & { workbook?: string }> {
  const params = new URLSearchParams({ sheet, action: request.action, column: request.column, replacement: request.replacement, row: request.row ?? '', source_value: request.source_value ?? '', stage })
  const response = await fetch(`/api/excel/clean?${params}`, { method: 'POST', headers: { 'Content-Type': 'application/octet-stream' }, body: file, signal })
  const payload = await response.json()
  if (!response.ok || payload.status !== 'ok') throw new Error(payload.error || 'The cleaning operation could not be completed.')
  if (!Number.isInteger(payload.affected) || !Number.isInteger(payload.rows_before) || !Number.isInteger(payload.rows_after)) throw new Error('Unexpected cleaning response.')
  return { ...payload, changes: Array.isArray(payload.changes) ? payload.changes : payload.changes ? [payload.changes] : [] }
}
export default function CleaningStudio({ file, sheet, columns, originalRows, currentRows, dirty, operations, busy, preset, onApply, onReset }:{
  file: File; sheet: string; columns: Column[]; originalRows: number; currentRows: number; dirty: boolean; operations: number; busy: boolean;
  preset?: CleaningPreset | null; onApply: (request: CleanRequest) => Promise<void>; onReset: () => Promise<void>
}) {
  const [action,setAction] = useState('duplicate_first')
  const [column,setColumn] = useState(columns[0]?.name ?? '')
  const [replacement,setReplacement] = useState('')
  const [scope,setScope] = useState<AffectedScope|undefined>()
  const [selectedRows,setSelectedRows] = useState<number[]>([])
  const [record,setRecord] = useState('')
  const [sourceValue,setSourceValue] = useState('')
  const [columnReason,setColumnReason] = useState('')
  const [dropAcknowledged,setDropAcknowledged] = useState(false)
  const section = useRef<HTMLElement|null>(null)
  const [plan,setPlan] = useState<Plan|null>(null)
  const [loading,setLoading] = useState(false)
  const [error,setError] = useState('')
  const [recommendation,setRecommendation] = useState<RecommendationReport|null>(null)
  const [recommendLoading,setRecommendLoading] = useState(false)
  const [recommendError,setRecommendError] = useState('')
  const [estimated,setEstimated] = useState('')
  const controller = useRef<AbortController|null>(null)
  const duplicate = action.startsWith('duplicate_')
  const rowAction = ['edit_cell','mark_missing','remove_record'].includes(action)
  const noColumn = duplicate || ['remove_record','remove_rows','remove_affected'].includes(action)
  const textOnly = ['replace_category','trim_text','uppercase_text','lowercase_text'].includes(action)
  const needsReplacement = ['missing_custom','edit_cell','replace_category'].includes(action)
  const numericOnly = action === 'missing_mean' || action === 'missing_median'
  const bulkMissing = action.startsWith('missing_') || action === 'column_mark_missing'
  const chooseMissingAction = (next:string) => { clear(); setAction(next); setReplacement(''); setEstimated('') }
  const eligible = numericOnly ? columns.filter(c => c.type === 'numeric') : textOnly ? columns.filter(c=>c.type==='categorical') : columns
  const selected = eligible.some(c=>c.name===column) ? column : eligible[0]?.name ?? ''
  const request: CleanRequest = { action, column: noColumn ? '' : selected, replacement: needsReplacement ? replacement : '', row: action==='remove_rows'?selectedRows.join(','):rowAction?record:'', source_value: (action==='remove_affected'||action==='mark_affected_missing')&&scope?JSON.stringify(scope):action==='replace_category'?sourceValue:'', recommendation: needsReplacement&&estimated?estimated:undefined }
  const clear = () => { controller.current?.abort(); setPlan(null); setError(''); setLoading(false) }
  useEffect(() => { clear(); setAction('duplicate_first'); setRecord(''); setReplacement(''); setSourceValue(''); setColumnReason(''); setDropAcknowledged(false); setScope(undefined); setSelectedRows([]); return () => controller.current?.abort() },[file,sheet])
  useEffect(() => () => controller.current?.abort(),[])
  useEffect(() => { if (!preset) return; clear(); setAction(preset.action); setScope(preset.scope); setSelectedRows(preset.action==='remove_rows'?(preset.row??'').split(',').filter(Boolean).map(Number):[]); setColumn(preset.column); setRecord(preset.row??''); setSourceValue(preset.source_value??''); setColumnReason(preset.reason??''); setDropAcknowledged(false); setReplacement(''); section.current?.scrollIntoView({behavior:'smooth',block:'start'}) },[preset])
  const recommendationKey = (needsReplacement || bulkMissing) && selected && (action !== 'edit_cell' || (/^[1-9][0-9]*$/.test(record) && Number(record)<=currentRows)) && (action !== 'replace_category' || !!sourceValue)
  useEffect(() => {
    setRecommendation(null); setRecommendError(''); setRecommendLoading(false); setEstimated('')
    if (!recommendationKey || busy) return
    const abort = new AbortController()
    setRecommendLoading(true)
    const timer = window.setTimeout(async () => {
      try {
        const params = new URLSearchParams({sheet,action:bulkMissing?'missing_custom':action,column:selected,row:action==='edit_cell'?record:'',source_value:action==='replace_category'?sourceValue:''})
        const response = await fetch(`/api/excel/clean/recommend?${params}`,{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:file,signal:abort.signal})
        const data = await response.json()
        if (!response.ok || data.status!=='ok') throw new Error(data.error || 'Recommendations unavailable.')
        if (!abort.signal.aborted) setRecommendation({...data,candidates:Array.isArray(data.candidates)?data.candidates:data.candidates?[data.candidates]:[]})
      } catch(e) { if (!abort.signal.aborted) setRecommendError(e instanceof Error?e.message:'Recommendations unavailable.') }
      finally { if (!abort.signal.aborted) setRecommendLoading(false) }
    },250)
    return () => { window.clearTimeout(timer); abort.abort() }
  },[file,sheet,action,selected,record,sourceValue,recommendationKey,busy,bulkMissing])
  async function preview() {
    clear(); setLoading(true)
    const abort = new AbortController(); controller.current = abort
    try { const result = await requestCleaning(file,sheet,request,'preview',abort.signal); if (!abort.signal.aborted) setPlan(result) }
    catch (e) { if (!abort.signal.aborted) setError(e instanceof Error ? e.message : 'Preview failed.') }
    finally { if (!abort.signal.aborted) setLoading(false) }
  }
  async function apply() {
    if (!plan || !plan.affected) return
    if (action==='invalid_numeric_to_missing' && !window.confirm(`Convert ${selected} to numeric and mark invalid text as missing? This changes the column type. Confirm that the column represents numbers, not categories or identifiers.`)) return
    if (action==='column_mark_missing' && !window.confirm(`Mark ALL currently populated values in ${selected} as missing? This may affect ${plan.affected.toLocaleString()} cells, not just blank cells. The working-copy history can undo it.`)) return
    if (bulkMissing && plan.affected>0 && action!=='column_mark_missing' && !window.confirm(`Apply ${plan.label} to ${plan.affected.toLocaleString()} records in ${selected}? Review the preview first.`)) return
    if (action==='drop_column' && !dropAcknowledged) { setError('Confirm that you have reviewed the column and its sample values before removing it.'); return }
    if (action==='drop_column' && !window.confirm(`Remove the entire column \"${selected}\" from the working dataset? This removes all ${currentRows.toLocaleString()} values in that column. You can Undo this operation.`)) return
    if (plan.rows_after < plan.rows_before && !window.confirm(`Remove ${plan.rows_before-plan.rows_after} entire record(s)? All columns in these rows will be removed from the working copy. You can undo this action.`)) return
    setError('')
    try { await onApply(request); setPlan(null) }
    catch (e) { setError(e instanceof Error ? e.message : 'Changes were not applied.') }
  }
  async function reset() {
    if (!window.confirm('Discard all cleaning changes and undo/redo history for this worksheet, and restore the original uploaded data?')) return
    setError('')
    try { await onReset(); setPlan(null) }
    catch(e) {setError(e instanceof Error ? e.message : 'Reset failed.')}
  }
  const blocked = busy || loading
  return <section ref={section} className="clean-studio" aria-label="Interactive data cleaning">
    <div className="clean-heading"><div><div className="clean-kicker">WORKING DATASET</div><h3>Resolve data issues</h3><p>Review the effect of a cleaning action before applying it. Your original file is never changed.</p></div><span className="clean-status">{dirty?'Edited working copy':'Original data'}</span></div>
    <div className="clean-metrics"><div><small>Original records</small><strong>{originalRows.toLocaleString()}</strong></div><div><small>Current records</small><strong>{currentRows.toLocaleString()}</strong></div><div><small>Applied actions</small><strong>{operations}</strong></div></div>
    <div className="clean-form"><label>Choose a cleaning action<select disabled={blocked} value={action} onChange={e=>{clear();setAction(e.target.value);setDropAcknowledged(false);setColumnReason('');setReplacement('');setEstimated('')}}>{actions.filter(a=>a.value!=='remove_affected'||!!scope).map(a=><option key={a.value} value={a.value}>{a.label}</option>)}</select></label>
    {!noColumn && <label>Column<select disabled={blocked} value={selected} onChange={e=>{clear();setColumn(e.target.value);setDropAcknowledged(false);setColumnReason('');setScope(undefined);setSelectedRows([]);setReplacement('');setEstimated('')}}>{!eligible.length&&<option value="">No compatible columns</option>}{eligible.map(c=><option key={c.name} value={c.name}>{c.name} ({c.type})</option>)}</select></label>}
    {preset?.row && record && rowAction && selected===preset.column && <div className="clean-estimate-note" role="status">Selected automatically from Issues: record <strong>{record}</strong> · variable <strong>{selected}</strong>{preset.source_value?` · observed: ${preset.source_value}`:''}. You can adjust the record if necessary.</div>}
    {action==='mark_affected_missing'&&<p className="clean-estimate-note">Only the cells matched by the Smart Validation rule will become missing. No records will be deleted. Preview before applying.</p>}
    {action==='invalid_numeric_to_missing'&&<p className="clean-estimate-note">Only choose this when the variable is intended to contain numbers. Valid numeric-looking text becomes numeric; unparseable values become missing. No row numbers required.</p>}
    {action==='drop_column'&&selected&&<ColumnRemovalReview file={file} sheet={sheet} column={selected} reason={columnReason} acknowledged={dropAcknowledged} onAcknowledge={setDropAcknowledged}/>}
    {rowAction&&<label>Record number (current worksheet order, excluding header)<input type="number" min={1} max={currentRows} step={1} disabled={blocked} value={record} onChange={e=>{clear();setRecord(e.target.value);setScope(undefined);setSelectedRows([]);setReplacement('');setEstimated('')}} placeholder="Enter record number" /></label>}
    {action==='edit_cell' && selected && <div className="clean-buttons"><button type="button" className="secondary" disabled={blocked} onClick={()=>chooseMissingAction('missing_custom')}>Treat all missing values in {selected} instead…</button></div>}
    {action==='replace_category'&&<label>Original category (exact match)<input disabled={blocked} value={sourceValue} onChange={e=>{clear();setSourceValue(e.target.value);setReplacement('');setEstimated('')}} placeholder="Original category" /></label>}
    {action==='remove_rows'&&<RowPicker file={file} sheet={sheet} scope={scope} selected={selectedRows} onChange={rows=>{clear();setSelectedRows(rows)}} disabled={blocked}/>}
    {action==='remove_affected'&&<><p className="clean-explain">Selected check: {scope?.type} {scope?.column?`· ${scope.column}`:''} {scope?.detail??''}. All matching rows will be removed, not just the displayed sample.</p><RowPicker file={file} sheet={sheet} scope={scope} selected={[]} onChange={()=>{}} disabled={true} readOnly/></>}
    {(needsReplacement||bulkMissing)&&<div className="clean-recommend"><h4>Smart replacement suggestions</h4><p>Use the original source if available. If not, review these possible estimates before choosing a treatment.</p>
      {!recommendationKey&&<p>Choose a column and, where required, a record or category to see suggestions.</p>}
      {recommendLoading&&<p role="status">Calculating suggestions from the working dataset…</p>}
      {recommendError&&<p role="alert">{recommendError} You can still enter a verified replacement manually.</p>}
      {recommendation&&<>{bulkMissing?<><p><strong>{(recommendation.missing_count??0).toLocaleString()} missing</strong> of {(recommendation.total_count??currentRows).toLocaleString()} records. {recommendation.reference_count.toLocaleString()} usable references.</p><p><strong>Recommendation: {recommendation.recommended_action??'Keep missing until verified'}.</strong> {recommendation.recommended_reason}</p><p>Choose a treatment for the whole variable. None is applied automatically.</p><div className="clean-buttons"><button type="button" className="secondary" disabled={blocked} onClick={()=>chooseMissingAction('missing_custom')}>Enter a verified replacement</button><button type="button" className="secondary" disabled={blocked} onClick={()=>chooseMissingAction('missing_median')}>Median (numeric)</button><button type="button" className="secondary" disabled={blocked} onClick={()=>chooseMissingAction('missing_mode')}>Mode</button><button type="button" className="secondary" disabled={blocked} onClick={()=>chooseMissingAction('missing_remove')}>Remove missing rows</button><button type="button" className="secondary" disabled={blocked} onClick={()=>chooseMissingAction('column_mark_missing')}>Mark whole column missing</button></div><p><strong>Selected action:</strong> {actions.find(a=>a.value===action)?.label}. To keep existing missing values, simply do not apply any cleaning action.</p></>:<p>Current value: <strong>{recommendation.current}</strong> · Reference values: {recommendation.reference_count.toLocaleString()}</p>}
      <div className="clean-recommend-grid">{recommendation.candidates.map((c,i)=><div key={i} className="clean-recommend-card"><small>{c.method}</small><strong>{c.value}</strong><p>{c.reason}</p><button type="button" className="secondary" disabled={blocked} onClick={()=>{clear(); if(bulkMissing){setAction('missing_custom')} setReplacement(c.value);setEstimated(c.method)}}>Use {c.method.toLowerCase()}</button></div>)}</div>
      <p>{recommendation.note}</p>{!recommendation.candidates.length&&<p>No automatic replacement is recommended.</p>}</>}
      {action==='edit_cell'&&<button type="button" className="secondary" disabled={blocked} onClick={()=>{clear();setAction('mark_missing');setReplacement('');setEstimated('')}}>Mark as missing instead</button>}{action==='edit_cell'&&<div className="clean-buttons"><button type="button" className="secondary" disabled={blocked||!(/^[1-9][0-9]*$/.test(record))||Number(record)>currentRows} onClick={()=>{clear();setSelectedRows([Number(record)]);setAction('remove_rows')}}>Remove this row instead</button>{scope&&<button type="button" className="secondary" disabled={blocked} onClick={()=>{clear();setAction('remove_affected')}}>Review all rows affected by this check</button>}</div>}
      <p>Missing does not mean zero. A zero replacement needs a valid zero category or a source-backed rule; for rates and counts, treating unknown as zero can bias analysis. Nothing is applied automatically.</p>
    </div>}
    {needsReplacement&&<label>Replacement value<input disabled={blocked} value={replacement} onChange={e=>{clear();setReplacement(e.target.value);setEstimated('')}} placeholder="Enter the replacement" /></label>}
    {estimated&&<p className="clean-estimate-note">Selected suggestion: {estimated}. This is not a source-verified correction. Preview the change before applying.</p>}
    <p className="clean-explain">{actions.find(a=>a.value===action)?.explanation}</p>
    <div className="clean-buttons"><button className="secondary" type="button" disabled={blocked || (!noColumn&&!selected) || (needsReplacement&&!replacement.trim()) || (rowAction&&(!/^[1-9][0-9]*$/.test(record)||Number(record)>currentRows)) || (action==='replace_category'&&!sourceValue) || (action==='remove_rows'&&!selectedRows.length) || ((action==='remove_affected'||action==='mark_affected_missing')&&!scope) || (action==='drop_column'&&!dropAcknowledged)} onClick={()=>void preview()}>{loading?'Preparing preview…':'Preview changes'}</button><button className="primary" type="button" disabled={blocked||!plan?.affected} onClick={()=>void apply()}>{busy?'Updating analysis…':'Apply changes'}</button><button className="secondary" type="button" disabled={blocked||!dirty} onClick={()=>void reset()}>Reset dataset</button></div></div>
    {plan&&<div className="clean-preview" aria-live="polite"><h4>{action==='drop_column'?`Removal preview: ${selected}`:'Before and after'}</h4><p>{plan.affected.toLocaleString()} {plan.unit??(duplicate||action==='missing_remove'?'rows':'cells')} affected. Records: {plan.rows_before.toLocaleString()} → {plan.rows_after.toLocaleString()}.{plan.columns_before!==undefined&&<> Columns: {plan.columns_before} → {plan.columns_after}.</>}</p>{plan.changes.length>0?<div className="table-scroll"><table><thead><tr><th>Record (current order)</th><th>Before</th><th>After</th></tr></thead><tbody>{plan.changes.map(c=><tr key={c.row}><td>{c.row||'Whole column'}</td><td>{c.before}</td><td>{c.after}</td></tr>)}</tbody></table></div>:<p>No changes required.</p>}{plan.affected>plan.preview_limit&&<small>Showing the first {plan.preview_limit} affected items; the action applies to all {plan.affected.toLocaleString()}.</small>}</div>}
    {error&&<div className="error" role="alert">{error}</div>}
    {dirty&&<p className="clean-note">Analysis uses the edited worksheet only. Reset before switching worksheets. Refreshing the browser or choosing a new file discards this temporary working copy; export your working dataset before closing. History is temporary until project saving is introduced.</p>}
  </section>
}
