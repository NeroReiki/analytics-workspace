import {studioFetch as fetch} from './datasetStorage'
import { useEffect, useMemo, useRef, useState } from 'react'
import './App.css'
import './Studio.css'
import './OverviewRefresh.css'
import CleaningWorkspace from './CleaningWorkspace'
import PreparationHistory from './PreparationHistory'
import StatisticalStudio from './StatisticalStudio'
import type {ReviewDecision} from './QualityCentre'
import {parseReviewKey} from './CleaningReview'
import { requestCleaning } from './CleaningStudio'
import TransformationStudio, {requestTransformation} from './TransformationStudio'
import type {TransformRequest} from './TransformationStudio'
import type { CleanRequest } from './CleaningStudio'
import DashboardBuilder from './DashboardBuilder'
import type { HistoryEntry } from './CleaningHistory'

type Cell = string | number | boolean | null
type Row = Record<string, Cell>
type Metric = { label: string; value: string; detail?: string }
type ColumnProfile = { name?: string; column?: string; type: string; missing?: number; missing_percent?: number; unique?: number; unique_values?: number; total_rows?: number }
type NumericStat = { column: string; count: number; missing: number; zeros: number; mean: number | null; median: number | null; standard_deviation: number | null; minimum: number | null; maximum: number | null; q1: number | null; q3: number | null; sum: number | null }
type CategoryFrequency = { value: string; count: number; percentage: number }
type CategoryStat = { column: string; unique_values: number; missing: number; top_values: CategoryFrequency[]; frequency_paged: boolean; potential_identifier: boolean }
type DateStat = { column: string; count: number; missing: number; earliest: string | null; latest: string | null }
type Overview = { total_rows: number; total_columns: number; total_cells: number; missing_cells: number; duplicate_rows: number; completeness_percent: number; numeric_columns: number; categorical_columns: number; date_columns: number; logical_columns: number }
type Analysis = { status: string; selected_sheet: string; available_sheets: string[]; overview: Overview; numerical_statistics: NumericStat[]; categorical_statistics: CategoryStat[]; date_statistics: DateStat[]; column_quality: ColumnProfile[] }
type Preview = { status: string; selected_sheet: string; available_sheets: string[]; summary: { total_rows: number; total_columns: number; missing_cells: number; duplicate_rows: number }; columns: ColumnProfile[]; preview: Row[] }
type PageResult = { status: string; selected_sheet: string; columns: string[]; rows: Row[]; total_rows: number; matching_rows: number; page: number; page_size: number; total_pages: number }
type SheetResponse = { status: string; worksheets: string[] | string; total_sheets: number }
type Tab = 'overview' | 'statistics' | 'quality' | 'transform' | 'history' | 'statistical' | 'duplicates' | 'dashboard' | 'import'
type DuplicatesResult = { status: string; selected_sheet: string; columns: string[]; rows: Row[]; total_rows: number; duplicate_groups: number; duplicate_rows: number; extra_duplicate_rows: number; matching_rows: number; page: number; page_size: number; total_pages: number }

const MAX_FILE_BYTES = 50 * 1024 ** 3
const PAGE_SIZES = [25, 50, 100, 500]
const API_BASE = '/api'
const tabLabels: { key: Tab; label: string; icon: string }[] = [
  { key: 'import', label: 'Import data', icon: '⇧' },
  { key: 'overview', label: 'Overview', icon: '◫' },
  { key: 'statistics', label: 'Statistics', icon: '∑' },
  { key: 'quality', label: 'Data cleaning', icon: '◇' },
  { key: 'transform', label: 'Transform data', icon: '⇄' },
  { key: 'statistical', label: 'Statistical analysis', icon: '◉' },
  { key: 'history', label: 'History & preview', icon: '↺' },
  { key: 'dashboard', label: 'Dashboard Builder', icon: '▤' },
]

function str(value: unknown): string { return value == null ? '—' : String(value) }
function num(value: number | null | undefined, digits = 2): string {
  return value == null || !Number.isFinite(value) ? '—' : value.toLocaleString('en-MY', { maximumFractionDigits: digits })
}
function statNum(value: number | null | undefined): string {
  return value == null || !Number.isFinite(value) ? '—' : value.toLocaleString('en-MY', { minimumFractionDigits: 3, maximumFractionDigits: 3 })
}
function normalizeArray<T>(value: unknown): T[] { return Array.isArray(value) ? value : value == null ? [] : [value as T] }
function isYearHeader(column: string): boolean {
  return /^(tahun|year|fiscal[ _-]?year|reporting[ _-]?year)$/i.test(column.trim())
}
function isYearColumn(column: string, sampleRows: Row[]): boolean {
  if (!isYearHeader(column)) return false
  const sample = sampleRows.map((row) => row[column]).filter((value) => value != null && value !== '')
  if (sample.length === 0) return false
  return sample.every((value) => {
    if (typeof value !== 'number' && typeof value !== 'string') return false
    const numeric = Number(value)
    return Number.isInteger(numeric) && numeric >= 1800 && numeric <= 2200
  })
}
function formatCell(value: Cell | undefined, column = '', yearColumns: string[] = []): string {
  if (value == null) return '—'
  if (typeof value === 'number') {
    if (yearColumns.includes(column)) return String(value)
    return num(value, 10)
  }
  if (typeof value === 'boolean') return value ? 'True' : 'False'
  return value || '—'
}
function isObject(value: unknown): value is Record<string, unknown> { return typeof value === 'object' && value !== null && !Array.isArray(value) }
function parseSheets(payload: unknown): SheetResponse {
  if (!isObject(payload) || payload.status !== 'ok' || !('worksheets' in payload)) throw new Error('Unexpected worksheet response from the R API.')
  const worksheets = normalizeArray<string>(payload.worksheets).filter((s): s is string => typeof s === 'string')
  if (!worksheets.length) throw new Error('No worksheets found in this workbook.')
  return { status: 'ok', worksheets, total_sheets: worksheets.length }
}
function parsePreview(payload: unknown): Preview {
  if (!isObject(payload) || payload.status !== 'ok' || !isObject(payload.summary)) throw new Error('Unexpected worksheet preview response.')
  return {
    status: 'ok', selected_sheet: str(payload.selected_sheet),
    available_sheets: normalizeArray<string>(payload.available_sheets),
    summary: payload.summary as unknown as Preview['summary'],
    columns: normalizeArray<ColumnProfile>(payload.columns),
    preview: normalizeArray<Row>(payload.preview).filter(isObject) as Row[],
  }
}
function parsePage(payload: unknown): PageResult {
  if (!isObject(payload) || payload.status !== 'ok' || !Array.isArray(payload.rows)) {
    throw new Error('Unexpected paginated worksheet response from the R API.')
  }
  const numberField = (key: string) => {
    const v = payload[key]
    if (typeof v !== 'number' || !Number.isFinite(v)) throw new Error(`Invalid ${key} in worksheet response.`)
    return v
  }
  return {
    status: 'ok', selected_sheet: str(payload.selected_sheet),
    columns: normalizeArray<string>(payload.columns),
    rows: normalizeArray<Row>(payload.rows).filter(isObject) as Row[],
    total_rows: numberField('total_rows'), matching_rows: numberField('matching_rows'),
    page: numberField('page'), page_size: numberField('page_size'), total_pages: numberField('total_pages'),
  }
}
function parseDuplicates(payload: unknown): DuplicatesResult {
  if (!isObject(payload) || payload.status !== 'ok' || !Array.isArray(payload.rows)) {
    throw new Error('Unexpected duplicates response from the R API.')
  }
  const numberField = (key: string) => {
    const value = payload[key]
    if (typeof value !== 'number' || !Number.isFinite(value)) throw new Error(`Invalid ${key} in duplicates response.`)
    return value
  }
  return {
    status: 'ok', selected_sheet: str(payload.selected_sheet),
    columns: normalizeArray<string>(payload.columns),
    rows: normalizeArray<Row>(payload.rows).filter(isObject) as Row[],
    total_rows: numberField('total_rows'),
    duplicate_groups: numberField('duplicate_groups'),
    duplicate_rows: numberField('duplicate_rows'),
    extra_duplicate_rows: numberField('extra_duplicate_rows'),
    matching_rows: numberField('matching_rows'),
    page: numberField('page'), page_size: numberField('page_size'), total_pages: numberField('total_pages'),
  }
}
function parseAnalysis(payload: unknown): Analysis {
  if (!isObject(payload) || payload.status !== 'ok' || !isObject(payload.overview)) throw new Error('Unexpected descriptive analysis response.')
  return {
    status: 'ok', selected_sheet: str(payload.selected_sheet),
    available_sheets: normalizeArray<string>(payload.available_sheets),
    overview: payload.overview as unknown as Overview,
    numerical_statistics: normalizeArray<NumericStat>(payload.numerical_statistics),
    categorical_statistics: normalizeArray<Record<string, unknown>>(payload.categorical_statistics).filter(isObject).map(item => ({
      column: str(item.column), unique_values: Number(item.unique_values ?? 0), missing: Number(item.missing ?? 0),
      frequency_paged: item.frequency_paged === true, potential_identifier: item.potential_identifier === true,
      top_values: normalizeArray<CategoryFrequency>(item.top_values).filter(v => isObject(v) && typeof v.value === 'string' && Number.isFinite(Number(v.count)))
        .map(v => ({ value: v.value, count: Number(v.count), percentage: Number(v.percentage ?? 0) })),
    })),
    date_statistics: normalizeArray<DateStat>(payload.date_statistics),
    column_quality: normalizeArray<ColumnProfile>(payload.column_quality),
  }
}
async function postWorkbook(endpoint: string, file: File, signal?: AbortSignal): Promise<unknown> {
  const response = await fetch(`${API_BASE}${endpoint}`, {
    method: 'POST', headers: { 'Content-Type': 'application/octet-stream' }, body: file, signal,
  })
  const contentType = response.headers.get('content-type') ?? ''
  if (!contentType.includes('application/json')) throw new Error('The server did not return JSON. Check that the R API is running on port 8000 and the Vite proxy is configured.')
  const payload: unknown = await response.json()
  if (!response.ok) {
    const message = isObject(payload) && (typeof payload.message === 'string' || typeof payload.error === 'string')
      ? String(payload.message ?? payload.error) : `Request failed (HTTP ${response.status}).`
    throw new Error(message)
  }
  return payload
}

function CategoryFrequencyTable({stat,file,sheet,total}:{stat:CategoryStat;file:File|null;sheet:string;total:number}) {
  const [rows,setRows] = useState(stat.top_values)
  const [page,setPage] = useState(1)
  const [size,setSize] = useState(100)
  const [matching,setMatching] = useState(stat.unique_values)
  const [pages,setPages] = useState(Math.max(1,Math.ceil(stat.unique_values/100)))
  const [draft,setDraft] = useState('')
  const [search,setSearch] = useState('')
  const [busy,setBusy] = useState(false)
  const [error,setError] = useState('')
  const request = useRef<AbortController|null>(null)
  useEffect(()=>{
    request.current?.abort(); request.current=null
    setRows(stat.top_values);setPage(1);setSize(100);setMatching(stat.unique_values);setPages(Math.max(1,Math.ceil(stat.unique_values/100)));setDraft('');setSearch('');setBusy(false);setError('')
    return ()=>{request.current?.abort();request.current=null}
  },[stat,file,sheet])
  async function load(nextPage:number,nextSize:number,nextSearch:string) {
    if(!file)return
    request.current?.abort()
    const controller=new AbortController();request.current=controller;setBusy(true);setError('')
    try {
      const params=new URLSearchParams({sheet,column:stat.column,page:String(nextPage),page_size:String(nextSize),search:nextSearch})
      const result=await postWorkbook(`/studio/frequencies?${params.toString()}`,file,controller.signal)
      if(controller.signal.aborted || request.current!==controller)return
      if(!isObject(result)||result.status!=='ok'||!Array.isArray(result.rows)||typeof result.page!=='number'||typeof result.total_pages!=='number'||typeof result.matching_categories!=='number')throw new Error('Unexpected category frequency response.')
      const entries=normalizeArray<CategoryFrequency>(result.rows).filter(v=>isObject(v)&&typeof v.value==='string'&&Number.isFinite(Number(v.count))).map(v=>({value:v.value,count:Number(v.count),percentage:Number(v.percentage??0)}))
      setRows(entries);setPage(result.page);setPages(result.total_pages);setMatching(result.matching_categories);setSize(nextSize);setSearch(nextSearch)
    } catch(e) {if(!controller.signal.aborted&&request.current===controller)setError(e instanceof Error?e.message:'Could not retrieve category frequencies.')}
    finally{if(request.current===controller){setBusy(false);request.current=null}}
  }
  return <>
    {stat.potential_identifier&&<p className="tiny-muted">Potential identifier · {num(100*stat.unique_values/Math.max(1,total-stat.missing),2)}% distinct among valid records. Column retained.</p>}
    {stat.frequency_paged&&<>
      <p className="tiny-muted">All {num(stat.unique_values,0)} categories counted. Browse exact frequencies below; no sampling.</p>
      <form className="field-select" style={{maxWidth:'none',minWidth:0}} onSubmit={e=>{e.preventDefault();void load(1,size,draft)}}>
        <label>Search categories<input type="search" value={draft} maxLength={512} onChange={e=>setDraft(e.target.value)} placeholder="Search category values…"/></label>
        <div className="pagination" style={{marginTop:4,flexWrap:'wrap'}}><div style={{flexWrap:'wrap'}}><button type="submit" disabled={busy||!file}>Search</button><button type="button" disabled={busy||!file} onClick={()=>{setDraft('');void load(1,size,'')}}>Clear</button></div><label>Per page <select aria-label="Categories per page" value={size} disabled={busy||!file} onChange={e=>void load(1,Number(e.target.value),search)}>{[10,20,50,100].map(n=><option key={n} value={n}>{n}</option>)}</select></label></div>
      </form>
      {error&&<div className="error" role="alert">{error}</div>}
      {busy&&<p className="tiny-muted" role="status">Loading category frequencies…</p>}
    </>}
    <div className="ss7-frequency-title"><span>Category</span><span>Frequency</span></div>
    <div className="categorical-stats-frequency">
      {rows.map((entry,index)=><div className="categorical-stats-entry" key={`${stat.column}-${index}`}><div className="categorical-stats-entry-text"><span title={entry.value}>{entry.value || '(empty text)'}</span><b>{num(entry.count,0)}</b></div></div>)}
      {!rows.length&&<p className="tiny-muted">No matching categories.</p>}
      {!stat.frequency_paged&&<><div className="categorical-stats-entry ss7-category-total"><div className="categorical-stats-entry-text"><span>Missing (NA)</span><b>{num(stat.missing,0)}</b></div></div><div className="categorical-stats-entry ss7-category-total"><div className="categorical-stats-entry-text"><span>Total</span><b>{num(total,0)}</b></div></div></>}
    </div>
    {stat.frequency_paged&&<>
      <div className="pagination" style={{flexWrap:'wrap'}}><span>{num(matching,0)} matching / {num(stat.unique_values,0)} categories</span><div style={{flexWrap:'wrap'}}><button type="button" disabled={busy||!file||page<=1} onClick={()=>void load(page-1,size,search)}>Previous</button><span>Page {num(page,0)} of {num(pages,0)}</span><button type="button" disabled={busy||!file||page>=pages} onClick={()=>void load(page+1,size,search)}>Next</button></div></div>
      <div className="categorical-stats-entry ss7-category-total"><div className="categorical-stats-entry-text"><span>Missing (NA) — entire column</span><b>{num(stat.missing,0)}</b></div></div>
      <div className="categorical-stats-entry ss7-category-total"><div className="categorical-stats-entry-text"><span>Total — entire column</span><b>{num(total,0)}</b></div></div>
    </>}
  </>
}

export default function App() {
  const [file, setFile] = useState<File | null>(null)
  const [originalFile, setOriginalFile] = useState<File | null>(null)
  const [originalRows, setOriginalRows] = useState(0)
  const [history,setHistory] = useState<HistoryEntry[]>([])
  const [historyCursor,setHistoryCursor] = useState(0)
  const [accepted,setAccepted] = useState<ReviewDecision[]>([])
  const dirty = file !== null && originalFile !== null && file !== originalFile
  useEffect(() => {
    if (!dirty && !history.length) return
    const warn = (event: BeforeUnloadEvent) => { event.preventDefault(); event.returnValue = '' }
    window.addEventListener('beforeunload', warn)
    return () => window.removeEventListener('beforeunload', warn)
  }, [dirty,history.length])
  const [sheets, setSheets] = useState<string[]>([])
  const [selectedSheet, setSelectedSheet] = useState('')
  const [analysis, setAnalysis] = useState<Analysis | null>(null)
  const [preview, setPreview] = useState<Preview | null>(null)
  const [activeTab, setActiveTab] = useState<Tab>('import')
  const [exploreColumn, setExploreColumn] = useState('')
  const [exploreMetric, setExploreMetric] = useState('')
  const [historyView, setHistoryView] = useState<'data' | 'changes'>('data')
  const [previewSource, setPreviewSource] = useState<'working' | 'original'>('working')
  const [loadingSheets, setLoadingSheets] = useState(false)
  const [analyzing, setAnalyzing] = useState(false)
  const [error, setError] = useState('')
  const [search, setSearch] = useState('')
  const [page, setPage] = useState(1)
  const [pageSize, setPageSize] = useState(25)
  const [sortBy, setSortBy] = useState('')
  const [sortDir, setSortDir] = useState<'asc' | 'desc'>('asc')
  const [filterColumn, setFilterColumn] = useState('')
  const [filterValue, setFilterValue] = useState('')
  const [pageResult, setPageResult] = useState<PageResult | null>(null)
  const [loadingRows, setLoadingRows] = useState(false)
  const [rowsError, setRowsError] = useState('')
  const [duplicates, setDuplicates] = useState<DuplicatesResult | null>(null)
  const [duplicatePage, setDuplicatePage] = useState(1)
  const [duplicatePageSize, setDuplicatePageSize] = useState(50)
  const [duplicateSearch, setDuplicateSearch] = useState('')
  const [loadingDuplicates, setLoadingDuplicates] = useState(false)
  const [duplicateError, setDuplicateError] = useState('')
  const duplicateController = useRef<AbortController | null>(null)
  const duplicateRequest = useRef(0)
  const rowsController = useRef<AbortController | null>(null)
  const pageRequest = useRef(0)

  const inputRef = useRef<HTMLInputElement>(null)
  const latestRequest = useRef(0)
  const requestController = useRef<AbortController | null>(null)

  useEffect(() => () => { requestController.current?.abort(); rowsController.current?.abort(); duplicateController.current?.abort() }, [])

  const resetForNewFile = () => {
    requestController.current?.abort()
    rowsController.current?.abort()
    duplicateController.current?.abort()
    duplicateRequest.current += 1
    pageRequest.current += 1
    latestRequest.current += 1
    setDuplicates(null); setDuplicatePage(1); setDuplicatePageSize(50); setDuplicateSearch(''); setDuplicateError(''); setLoadingDuplicates(false)
    setSheets([]); setSelectedSheet(''); setAnalysis(null); setPreview(null); setPreviewSource('working'); setHistoryView('data')
    setError(''); setSearch(''); setPage(1); setPageSize(50); setSortBy(''); setSortDir('asc'); setFilterColumn(''); setFilterValue(''); setPageResult(null); setRowsError(''); setLoadingRows(false); setActiveTab('import')
    setLoadingSheets(false); setAnalyzing(false)
  }

  async function chooseFile(next: File | null) {
    if ((dirty || history.length>0) && !window.confirm('Discard the temporary cleaned dataset and import a new file?')) return
    resetForNewFile()
    setFile(null); setOriginalFile(null); setOriginalRows(0); setHistory([]); setHistoryCursor(0); setAccepted([])
    if (!next) return
    if (!/\.(xlsx|xls|xlsm|csv|tsv|parquet)$/i.test(next.name)) { setError('Choose an XLSX, XLS, XLSM, CSV, TSV or Parquet file.'); return }
    if (next.size === 0) { setError('This file is empty.'); return }
    if (next.size > MAX_FILE_BYTES) { setError('The maximum upload size is 50 GiB.'); return }
    setFile(next); setOriginalFile(next)
    setLoadingSheets(true)
    const token = latestRequest.current
    const controller = new AbortController()
    requestController.current = controller
    try {
      const result = parseSheets(await postWorkbook('/excel/sheets', next, controller.signal))
      if (token !== latestRequest.current) return
      setSheets(result.worksheets as string[])
      setSelectedSheet((result.worksheets as string[])[0])
    } catch (err) {
      if (token !== latestRequest.current) return
      setError(err instanceof Error ? err.message : 'Could not read the dataset.')
    } finally {
      if (token === latestRequest.current) setLoadingSheets(false)
    }
  }

  function changeSheet(name: string) {
    if (dirty || analyzing) return
    if(history.length && !window.confirm('Switch worksheets and discard this worksheet’s cleaning history?')) return
    setOriginalRows(0); setHistory([]); setHistoryCursor(0); setAccepted([])
    requestController.current?.abort()
    rowsController.current?.abort()
    duplicateController.current?.abort()
    duplicateRequest.current += 1
    pageRequest.current += 1
    latestRequest.current += 1
    setDuplicates(null); setDuplicatePage(1); setDuplicatePageSize(50); setDuplicateSearch(''); setDuplicateError(''); setLoadingDuplicates(false)
    setSelectedSheet(name); setAnalysis(null); setPreview(null); setPreviewSource('working'); setHistoryView('data')
    setError(''); setSearch(''); setPage(1); setPageSize(50); setSortBy(''); setSortDir('asc'); setFilterColumn(''); setFilterValue(''); setPageResult(null); setRowsError(''); setLoadingRows(false); setActiveTab('import'); setAnalyzing(false)
  }

  async function analyzeFile() {
    if (!file || !selectedSheet || loadingSheets || analyzing) return
    rowsController.current?.abort(); pageRequest.current += 1
    duplicateController.current?.abort(); duplicateRequest.current += 1
    setDuplicates(null); setDuplicateError(''); setLoadingDuplicates(false); setDuplicatePage(1)
    setPageResult(null); setRowsError(''); setLoadingRows(false)
    setAnalyzing(true); setError(''); setAnalysis(null); setPreview(null)
    const token = ++latestRequest.current
    const controller = new AbortController()
    requestController.current = controller
    try {
      const sheetParam = `?sheet=${encodeURIComponent(selectedSheet)}`
      const [previewPayload, analysisPayload] = await Promise.all([
        postWorkbook(`/excel/preview${sheetParam}`, file, controller.signal),
        postWorkbook(`/excel/analyze${sheetParam}`, file, controller.signal),
      ])
      if (token !== latestRequest.current) return
      const nextPreview = parsePreview(previewPayload)
      const nextAnalysis = parseAnalysis(analysisPayload)
      setPreview(nextPreview)
      setAnalysis(nextAnalysis)
      if (!dirty) setOriginalRows(nextAnalysis.overview.total_rows)
      setActiveTab('overview')
    } catch (err) {
      if (token !== latestRequest.current) return
      setError(err instanceof Error ? err.message : 'Analysis failed. Check the R API.')
    } finally {
      if (token === latestRequest.current) setAnalyzing(false)
    }
  }

  // Commit the working copy only after both analysis endpoints succeed.
  async function updateWorking(request: CleanRequest | TransformRequest | null, targetCursor?: number) {
    if (!file || !originalFile || !selectedSheet || analyzing) throw new Error('Wait for the current operation to finish.')
    setAnalyzing(true); setError('')
    const token = ++latestRequest.current
    requestController.current?.abort()
    const controller = new AbortController()
    requestController.current = controller
    try {
      let candidate = originalFile
      let entry: HistoryEntry|undefined
      if(targetCursor!==undefined){
        if(!Number.isInteger(targetCursor)||targetCursor<0||targetCursor>history.length) throw new Error('Invalid history position.')
        candidate=targetCursor===0?originalFile:history[targetCursor-1].file
      } else if (request) {
        if(historyCursor>=30) throw new Error('History contains 30 actions. Export your working copy and reimport it to start a new session.')
        // Narrow by the actual discriminant, not a separate boolean variable.
        // TypeScript then knows which request shape each API accepts.
        let result: Awaited<ReturnType<typeof requestCleaning>> | Awaited<ReturnType<typeof requestTransformation>>
        if ('kind' in request) {
          result = await requestTransformation(file, selectedSheet, request, 'apply', controller.signal)
        } else {
          result = await requestCleaning(file, selectedSheet, request, 'apply', controller.signal)
        }

        if (!result.workbook) throw new Error('The server did not provide a working dataset.')
        const bytes = Uint8Array.from(atob(result.workbook), ch => ch.charCodeAt(0))
        candidate = new File([bytes], originalFile.name.replace(/\.[^.]+$/, '') + '_working.statref', {
          type: 'application/octet-stream',
        })

        const shared = {
          file: candidate,
          label: result.label,
          affected: result.affected,
          unit: result.unit ?? (result.rows_before !== result.rows_after ? 'rows' : 'cells'),
          rowsBefore: result.rows_before,
          rowsAfter: result.rows_after,
          at: new Date().toISOString(),
          changes: result.changes,
        }
        if ('kind' in request) {
          entry = {
            ...shared,
            action: `transform_${request.options.operation}`,
            column: request.options.column,
            transform: request,
          }
        } else {
          entry = {
            ...shared,
            action: request.action,
            column: request.column,
            request: { ...request },
          }
        }
      }
      const sheetParam = `?sheet=${encodeURIComponent(selectedSheet)}`
      const [p,a] = await Promise.all([postWorkbook(`/excel/preview${sheetParam}`, candidate, controller.signal), postWorkbook(`/excel/analyze${sheetParam}`, candidate, controller.signal)])
      const nextPreview = parsePreview(p), nextAnalysis = parseAnalysis(a)
      if (token !== latestRequest.current || controller.signal.aborted) throw new Error('Operation cancelled.')
      rowsController.current?.abort(); duplicateController.current?.abort()
      pageRequest.current += 1; duplicateRequest.current += 1
      setFile(candidate); setPreview(nextPreview); setAnalysis(nextAnalysis)
      setSortBy(''); setFilterColumn(''); setFilterValue('')
      setPageResult(null); setPage(1); setRowsError(''); setLoadingRows(false)
      setDuplicates(null); setDuplicatePage(1); setDuplicateError(''); setLoadingDuplicates(false)
      if(targetCursor!==undefined) {setHistoryCursor(targetCursor);setAccepted([])}
      else if(entry){setHistory([...history.slice(0,historyCursor),entry]);setHistoryCursor(historyCursor+1);
        // V14: retain reviews only when their finding scope remains valid.
        if (request && 'kind' in request) {
          const op = request.options.operation;
          const changedColumn = request.options.column;
          const additive = ['duplicate_column','calculate','conditional'].includes(op);
          const columnOnly = ['convert','rename','remove_column'].includes(op);
          if (entry.rowsBefore === entry.rowsAfter && (additive || columnOnly)) {
            setAccepted(previous => previous.filter(decision => {
              const finding = parseReviewKey(decision.key);
              if (!finding) return false;
              // Dataset-wide findings can change when the column set changes.
              if (!['missing','smart','inconsistency','outliers','custom'].includes(finding.kind)) return false;
              return !!finding.column && (additive || finding.column !== changedColumn);
            }));
          } else setAccepted([]);
        } else if (request && 'action' in request && ['remove_rows','remove_record','remove_affected','missing_remove','duplicate_group','duplicate_first','duplicate_last','drop_column','issue_columns','issue_groups_all'].includes(request.action)) setAccepted([])}
      else {setHistory([]);setHistoryCursor(0)}
      setActiveTab(request && 'kind' in request ? 'transform' : 'quality')
    } finally {
      if (token === latestRequest.current) setAnalyzing(false)
    }
  }

  // Remove one history operation by rebuilding from the immutable original.
  // Everything is staged locally until all later actions and analysis have succeeded.
  async function removeHistoryChange(index: number) {
    if (!file || !originalFile || !selectedSheet || analyzing) throw new Error('Wait for the current operation to finish.')
    if (!Number.isInteger(index) || index < 0 || index >= historyCursor) throw new Error('This history change is not currently applied.')
    const remaining = history.slice(0, historyCursor).filter((_, i) => i !== index)
    // Row numbers refer to positions in the *current* sheet; removing a previous
    // row-changing step could otherwise silently target the wrong person/record.
    const removedStep = history[index]
    const later = history.slice(index + 1, historyCursor)
    if ((removedStep.rowsBefore !== removedStep.rowsAfter || ['transform_sort','transform_aggregate','transform_pivot_longer','transform_pivot_wider','transform_append','transform_join'].includes(removedStep.action)) && later.some(h =>
      ['edit_cell', 'mark_missing', 'remove_record', 'remove_rows'].includes(h.action)
    )) throw new Error('Cannot safely remove this earlier row-changing action: a later edit uses record positions that may shift. Remove the later row-specific changes first, then try again.')

    setAnalyzing(true); setError('')
    const token = ++latestRequest.current
    requestController.current?.abort()
    const controller = new AbortController()
    requestController.current = controller
    try {
      let candidate = originalFile
      const rebuilt: HistoryEntry[] = []
      for (const oldEntry of remaining) {
        if (!oldEntry.request && !oldEntry.transform) throw new Error(`Cannot replay "${oldEntry.label}" because its original request is unavailable.`)
        const result = oldEntry.transform ? await requestTransformation(candidate, selectedSheet, oldEntry.transform, 'apply', controller.signal) : await requestCleaning(candidate, selectedSheet, oldEntry.request!, 'apply', controller.signal)
        if (!result.workbook || result.affected < 1) throw new Error(`Cannot safely reapply "${oldEntry.label}"; its target may have changed or disappeared. Remove dependent later actions first.`)
        const bytes = Uint8Array.from(atob(result.workbook), ch => ch.charCodeAt(0))
        candidate = new File([bytes], originalFile.name.replace(/\.[^.]+$/, '') + '_working.statref', {type:'application/octet-stream'})
        rebuilt.push({...oldEntry, file:candidate, label:result.label, affected:result.affected,
          unit:result.unit??(result.rows_before!==result.rows_after?'rows':'cells'),
          rowsBefore:result.rows_before, rowsAfter:result.rows_after,
          changes:result.changes})
      }
      const sheetParam = `?sheet=${encodeURIComponent(selectedSheet)}`
      const [p,a] = await Promise.all([
        postWorkbook(`/excel/preview${sheetParam}`, candidate, controller.signal),
        postWorkbook(`/excel/analyze${sheetParam}`, candidate, controller.signal)
      ])
      const nextPreview = parsePreview(p), nextAnalysis = parseAnalysis(a)
      if (token !== latestRequest.current || controller.signal.aborted) throw new Error('Operation cancelled.')
      rowsController.current?.abort(); duplicateController.current?.abort()
      pageRequest.current += 1; duplicateRequest.current += 1
      setFile(candidate); setPreview(nextPreview); setAnalysis(nextAnalysis)
      setSortBy(''); setFilterColumn(''); setFilterValue('')
      setPageResult(null); setPage(1); setRowsError(''); setLoadingRows(false)
      setDuplicates(null); setDuplicatePage(1); setDuplicateError(''); setLoadingDuplicates(false)
      setHistory(rebuilt); setHistoryCursor(rebuilt.length); setAccepted([])
      setActiveTab('history')
    } finally {
      if (token === latestRequest.current) setAnalyzing(false)
    }
  }

  // Fetch only the current page. Search, sorting and filtering run over the full worksheet in R.
  useEffect(() => {
    if (!file || !originalFile || !analysis || !selectedSheet || activeTab !== 'history' || historyView !== 'data') return
    const controller = new AbortController()
    rowsController.current?.abort()
    rowsController.current = controller
    const token = ++pageRequest.current
    setLoadingRows(true)
    setRowsError('')
    setPageResult(null)
    const params = new URLSearchParams({
      sheet: selectedSheet, page: String(page), page_size: String(pageSize),
      search, sort_by: sortBy, sort_dir: sortDir,
      filter_column: filterColumn, filter_value: filterValue,
    })
    void postWorkbook(`/excel/rows?${params.toString()}`, previewSource === 'original' ? originalFile : file, controller.signal)
      .then((payload) => {
        if (token !== pageRequest.current) return
        setPageResult(parsePage(payload))
      })
      .catch((err: unknown) => {
        if (token !== pageRequest.current || controller.signal.aborted) return
        setRowsError(err instanceof Error ? err.message : 'Could not load worksheet rows.')
      })
      .finally(() => { if (token === pageRequest.current) setLoadingRows(false) })
    return () => controller.abort()
  }, [file, originalFile, analysis, selectedSheet, activeTab, historyView, previewSource, page, pageSize, search, sortBy, sortDir, filterColumn, filterValue])

  // Exact duplicates are calculated from ALL columns in R, not just the current page.
  useEffect(() => {
    if (!file || !analysis || !selectedSheet || activeTab !== 'duplicates') {
      return
    }
    const controller = new AbortController()
    duplicateController.current?.abort()
    duplicateController.current = controller
    const token = ++duplicateRequest.current
    setLoadingDuplicates(true)
    setDuplicateError('')
    const params = new URLSearchParams({
      sheet: selectedSheet, page: String(duplicatePage),
      page_size: String(duplicatePageSize), search: duplicateSearch,
    })
    void postWorkbook(`/excel/duplicates?${params.toString()}`, file, controller.signal)
      .then((payload) => {
        if (token !== duplicateRequest.current) return
        setDuplicates(parseDuplicates(payload))
      })
      .catch((err: unknown) => {
        if (token !== duplicateRequest.current || controller.signal.aborted) return
        setDuplicateError(err instanceof Error ? err.message : 'Could not load duplicate rows.')
      })
      .finally(() => { if (token === duplicateRequest.current) setLoadingDuplicates(false) })
    return () => controller.abort()
  }, [file, analysis, selectedSheet, activeTab, duplicatePage, duplicatePageSize, duplicateSearch])

  const columns = useMemo(() => (preview?.columns ?? []).map(col => col.name ?? col.column ?? '').filter(Boolean), [preview])
  const tableColumns = pageResult?.columns ?? (previewSource === 'working' ? (preview?.columns ?? []).map(col => col.name ?? col.column ?? '').filter(Boolean) : [])
  const yearColumns = useMemo(() => (preview?.columns ?? []).map((col) => col.name ?? col.column ?? '').filter((col) => isYearColumn(col, preview?.preview ?? [])), [preview])
  const visibleRows = pageResult?.rows ?? []
  const builderTypes = Object.fromEntries((preview?.columns ?? []).map((c) => [c.name ?? c.column ?? '', c.type]))
  const totalPages = pageResult?.total_pages ?? 1
  function changeSort(column: string) {
    if (sortBy === column) setSortDir((current) => current === 'asc' ? 'desc' : 'asc')
    else { setSortBy(column); setSortDir('asc') }
    setPage(1)
  }
  function changePreviewSource(source: 'working' | 'original') {
    rowsController.current?.abort()
    pageRequest.current += 1
    setPreviewSource(source); setPageResult(null); setRowsError(''); setPage(1)
    setSearch(''); setFilterColumn(''); setFilterValue(''); setSortBy(''); setSortDir('asc')
  }
  const hasResults = !!analysis && !!preview
  const overviewMetrics: Metric[] = analysis ? [
    { label: 'Total records', value: num(analysis.overview.total_rows, 0), detail: 'Rows in selected worksheet' },
    { label: 'Total columns', value: num(analysis.overview.total_columns, 0), detail: 'Fields detected' },
    { label: 'Duplicate rows', value: num(analysis.overview.duplicate_rows, 0), detail: 'Identical rows detected' },
  ] : []

  const [legacyDashboard, setLegacyDashboard] = useState(false)
  const [collapsed, setCollapsed] = useState(false)
  const navigation = tabLabels.filter(t => t.key !== 'dashboard' || legacyDashboard)
  return (
    <div className={`studio-shell ${collapsed ? 'studio-collapsed' : ''}`}>
      <aside className="studio-sidebar">
        <div className="studio-brand"><span className="studio-logo">Σ</span><div><strong>Stat Studio</strong><small>ANALYTICS WORKSPACE</small></div></div>
        <button type="button" className="studio-toggle" aria-label={collapsed ? 'Expand sidebar' : 'Collapse sidebar'} onClick={() => setCollapsed(v => !v)}>{collapsed ? '»' : '« Collapse sidebar'}</button><div className="studio-nav-caption">WORKSPACE</div>
        <nav aria-label="Workspace">{navigation.map(tab => <button key={tab.key} type="button" disabled={analyzing || (tab.key !== 'import' && !hasResults)} title={tab.label} aria-label={tab.label} className={(activeTab === tab.key || (activeTab === 'duplicates' && tab.key === 'quality')) ? 'selected' : ''} aria-current={activeTab === tab.key ? 'page' : undefined} onClick={() => {setActiveTab(tab.key);setPage(1)}}><span aria-hidden="true">{tab.icon}</span><span className="studio-nav-text">{tab.label}</span></button>)}</nav>
        <div className="studio-project"><small>ACTIVE DATASET</small><strong>{file?.name ?? 'No dataset loaded'}</strong><span>{selectedSheet || 'Choose a workbook'}{dirty ? ' · Working copy' : ''}</span></div>
        <label className="studio-legacy"><input type="checkbox" disabled={analyzing} checked={legacyDashboard} onChange={e => {setLegacyDashboard(e.target.checked);if (!e.target.checked && activeTab === 'dashboard') setActiveTab('overview')}}/> Show legacy dashboard</label>
        <small className="studio-version">Phase 6 · Local workspace</small>
      </aside>
    <main className={`workspace analytics-app ${activeTab === 'dashboard' && hasResults ? 'builder-focus-mode' : ''}`}>
      {activeTab !== 'quality' && activeTab !== 'history' && activeTab !== 'statistical' && !(activeTab === 'dashboard' && hasResults) && <header className="page-header analytics-header">
        <div className="app-kicker"><span className="pulse-dot"/> DATA ANALYTICS PLATFORM <span className="kicker-separator">/</span> WORKSPACE</div>
        <h1>From workbook <span>to insight.</span></h1>
        <p className="muted">One workspace for Excel and delimited text datasets. Explore dataset structure, descriptive statistics and data quality.</p>
      </header>}

      {activeTab === 'import' && <section className="panel upload-panel analytics-upload" aria-label="Upload Excel dataset">
        <div className="section-heading"><span className="section-index">01</span><div><h2>Choose your dataset</h2><p className="muted">Upload a workbook and select a worksheet. Your source file is not modified.</p></div></div>
        <div className="upload-grid">
          <div className="upload-drop" onDragOver={(event) => event.preventDefault()} onDrop={(event) => { event.preventDefault(); if (!loadingSheets && !analyzing) void chooseFile(event.dataTransfer.files[0] ?? null) }}>
            <div className="upload-mark">⇧</div>
            <strong>{file ? file.name : 'Drop your dataset here'}</strong>
            <span>{file ? `${dirty ? 'Disk-backed working copy' : file.size >= 1024**3 ? `${num(file.size / 1024**3, 2)} GiB` : `${num(file.size / 1024**2, 2)} MiB`} · Ready to profile` : 'XLSX · XLS · XLSM · CSV · TSV · Parquet · Up to 50 GiB'}</span>
            <input ref={inputRef} id="workbook" type="file" accept=".xlsx,.xls,.xlsm,.csv,.tsv,.parquet" className="visually-hidden" onChange={(event) => { void chooseFile(event.target.files?.[0] ?? null) }} />
            <button className="secondary choose-button" type="button" disabled={loadingSheets || analyzing} onClick={() => { if (inputRef.current) inputRef.current.value = ''; inputRef.current?.click() }}>{file ? 'Change workbook' : 'Browse files'}</button>
          </div>
          <div className="dataset-controls">
            <label htmlFor="worksheet">Worksheet</label>
            <select id="worksheet" value={selectedSheet} disabled={!sheets.length || loadingSheets || analyzing || dirty} onChange={(event) => changeSheet(event.target.value)}>
              {sheets.length === 0 ? <option value="">Upload a workbook first</option> : sheets.map((sheet) => <option key={sheet} value={sheet}>{sheet}</option>)}
            </select>
            <p className="tiny-muted">{loadingSheets ? 'Reading worksheet names…' : sheets.length ? `${sheets.length} worksheet${sheets.length === 1 ? '' : 's'} detected` : 'Worksheet names appear automatically'}</p>
            <button type="button" className="primary analyze-button" disabled={!file || !selectedSheet || loadingSheets || analyzing} onClick={() => void analyzeFile()}>
              {analyzing ? 'Analyzing workbook…' : 'Analyze worksheet'} <span aria-hidden="true">↗</span>
            </button>
            {dirty && <p className="tiny-muted">Reset the working copy in Preparation history before switching worksheets.</p>}{hasResults && <span className="analysis-success" role="status">✓ Analysis complete for {selectedSheet}</span>}
          </div>
        </div>
        {error && <div className="error" role="alert">{error}</div>}
      </section>}

      {hasResults && activeTab !== 'import' ? (
        <>
          {activeTab !== 'dashboard' && activeTab !== 'quality' && activeTab !== 'history' && activeTab !== 'statistical' && activeTab !== 'overview' && <section className="metrics analytics-metrics" aria-label="Dataset summary">
            {overviewMetrics.map((item) => <article className="panel metric-card" key={item.label}><span>{item.label}</span><strong>{item.value}</strong><small>{item.detail}</small></article>)}
          </section>}
          <section className={`panel analytics-results ${activeTab === 'quality' || activeTab === 'history' || activeTab === 'statistical' ? 'ss-clean-focus' : ''}`} aria-label="Analytics results">
            {activeTab === 'dashboard' ? (
              <div className="builder-focus-heading">
                <div>
                  <div className="app-kicker"><span className="pulse-dot"/> DATA ANALYTICS PLATFORM <span className="kicker-separator">/</span> BUILDER MODE</div>
                  <h2>Dashboard Studio</h2>
                  <p className="muted">{file?.name} · {selectedSheet} · {num(analysis.overview.total_rows, 0)} records</p>
                </div>
                <button className="builder-exit-button" type="button" onClick={() => setActiveTab('overview')}>← Back to analytics</button>
              </div>
            ) : activeTab === 'quality' || activeTab === 'history' || activeTab === 'statistical' ? null : (
              <div className="result-heading"><div className="section-heading"><span className="section-index">02</span><div><h2>Explore your data</h2><p className="muted">{selectedSheet} <span className="dot-separator">·</span> {num(analysis.overview.total_rows, 0)} rows</p></div></div><span className="live-indicator">● Analysis ready</span></div>
            )}


            {activeTab === 'overview' && <div className="ss6-overview">
              <div className="ss6-overview-title"><div><h3>Dataset at a glance</h3><p className="muted">{selectedSheet} · Current {dirty ? 'working' : 'original'} worksheet</p></div><span className="ss6-ready">Ready to explore</span></div>
              <div className="ss6-kpis" aria-label="Dataset key numbers">
                <article className="ss6-kpi ss6-kpi-main"><span>Records</span><strong>{num(analysis.overview.total_rows,0)}</strong><small>Rows in this worksheet</small></article>
                <article className="ss6-kpi"><span>Columns</span><strong>{num(analysis.overview.total_columns,0)}</strong><small>Data fields</small></article>
                <article className="ss6-kpi"><span>Missing cells</span><strong>{num(analysis.overview.missing_cells,0)}</strong><small>{num(analysis.overview.completeness_percent,1)}% complete</small></article>
                <article className="ss6-kpi"><span>Duplicate rows</span><strong>{num(analysis.overview.duplicate_rows,0)}</strong><small>Identical records</small></article>
              </div>
              <div className="ss6-overview-panels">
                <section className="ss6-panel"><h3>Dataset structure</h3><p className="muted">Automatically detected column types</p>
                  <div className="ss6-type-list">{([['Numeric',Math.max(0,analysis.overview.numeric_columns-yearColumns.length)],['Date (Year)',yearColumns.length],['Categorical',analysis.overview.categorical_columns],['Date',analysis.overview.date_columns],['Logical',analysis.overview.logical_columns]] as const).filter(([_,n])=>n>0).map(([label,value])=><div key={label}><b>{num(value,0)}</b><span>{label}</span></div>)}</div>
                  <div className="ss6-structure-footer">All measures come from the current working worksheet. Year and identifier columns may need separate handling for statistical analysis.</div>
                </section>
                <section className="ss6-panel"><div className="ss6-panel-heading"><div><h3>Column inventory</h3><p className="muted">Types and missing values at a glance</p></div><strong>{analysis.column_quality.length} fields</strong></div>
                  <div className="ss6-columns">{analysis.column_quality.slice(0,8).map((col,index)=><div className="ss6-column" key={`${col.column}-${index}`}><div><strong>{col.column??col.name}</strong><small>{yearColumns.includes(col.column??col.name??'')?'Date (Year)':col.type}</small></div><span>{num(col.missing,0)} missing</span></div>)}</div>
                  {analysis.column_quality.length>8 && <details className="ss6-more-columns"><summary>Show {analysis.column_quality.length-8} more columns</summary><div className="ss6-columns">{analysis.column_quality.slice(8).map((col,index)=><div className="ss6-column" key={`${col.column}-${index}`}><div><strong>{col.column??col.name}</strong><small>{yearColumns.includes(col.column??col.name??'')?'Date (Year)':col.type}</small></div><span>{num(col.missing,0)} missing</span></div>)}</div></details>}
                </section>
              </div>
            </div>}

            {activeTab === 'statistics' && <div className="analytics-pane ss7-descriptive">
              <details className="ss7-stat-section">
                <summary className="ss7-stat-heading">
                  <span className="ss7-stat-heading-text"><strong>Numerical descriptive statistics</strong><small>Mean, median, standard deviation, valid and missing observations</small></span>
                  <span className="ss7-stat-heading-right"><span>{analysis.numerical_statistics.filter(s => !yearColumns.includes(s.column)).length} variables</span><span className="ss7-chevron" aria-hidden="true">⌄</span></span>
                </summary>
                <div className="ss7-stat-content">
                  <p className="muted">Detected year columns are excluded from descriptive measures. Identifiers may need separate interpretation. Missing N counts missing observations; non-finite numbers are excluded from valid calculations.</p>
                  {analysis.numerical_statistics.some(s => !yearColumns.includes(s.column)) ? <div className="table-scroll" tabIndex={0}><table><thead><tr>{['Column','Total N','Valid N','Missing N','Zeros','Mean','Median','SD','Min','Q1','Q3','Max'].map(h=><th key={h}>{h}</th>)}</tr></thead><tbody>{analysis.numerical_statistics.filter(s=>!yearColumns.includes(s.column)).map(s=><tr key={s.column}><td className="first-cell">{s.column}</td><td>{num(analysis.overview.total_rows,0)}</td><td>{num(s.count,0)}</td><td>{num(s.missing,0)}</td><td>{num(s.zeros,0)}</td>{(['mean','median','standard_deviation','minimum','q1','q3','maximum'] as const).map(metric=><td key={metric}><button type="button" className="st6-stat-link" title={`Explore ${metric.replace(/_/g,' ')} in ${s.column}`} onClick={()=>{setExploreColumn(s.column);setExploreMetric(metric);setActiveTab('statistical')}}>{statNum(s[metric])}</button></td>)}</tr>)}</tbody></table></div> : <p className="empty-state">No numeric columns found in this worksheet.</p>}
                  {file && exploreColumn && analysis.numerical_statistics.some(s=>s.column===exploreColumn) && <div className="st6-explorer-cta"><div><strong>Selected: {exploreColumn} — {exploreMetric.replace(/_/g,' ')}</strong><p>Explore the distribution, mean and standard deviation in a guided analysis.</p></div><button onClick={()=>setActiveTab('statistical')}>Open statistics explorer →</button><button onClick={()=>setExploreColumn('')}>×</button></div>}
                </div>
              </details>
              <details className="ss7-stat-section">
                <summary className="ss7-stat-heading">
                  <span className="ss7-stat-heading-text"><strong>Categorical descriptive statistics</strong><small>Category frequencies and missing counts, without percentages</small></span>
                  <span className="ss7-stat-heading-right"><span>{analysis.categorical_statistics.length} variables</span><span className="ss7-chevron" aria-hidden="true">⌄</span></span>
                </summary>
                <div className="ss7-stat-content">
                  <p className="muted">Select a variable to view category frequencies. Both the section and individual variables are collapsed by default.</p>
                  {analysis.categorical_statistics.length ? <div className="categorical-stats-grid">
                    {analysis.categorical_statistics.map(stat => <details className="categorical-stats-card" key={stat.column}>
                      <summary><strong>{stat.column}</strong><span>{num(stat.unique_values,0)} categories <span aria-hidden="true">▾</span></span></summary>
                      <div className="ss7-category-summary">
                        <div><small>Total N</small><strong>{num(analysis.overview.total_rows,0)}</strong></div>
                        <div><small>Valid N</small><strong>{num(analysis.overview.total_rows-stat.missing,0)}</strong></div>
                        <div><small>Missing N</small><strong>{num(stat.missing,0)}</strong></div>
                        <div><small>Mode</small><strong title={stat.top_values[0]?.value || 'Not available'}>{stat.top_values[0]?.value || '—'}{stat.top_values.length>1 && stat.top_values[1]?.count===stat.top_values[0]?.count ? ' (tie)' : ''}</strong></div>
                      </div>
                      <CategoryFrequencyTable stat={stat} file={file} sheet={selectedSheet} total={analysis.overview.total_rows}/>
                    </details>)}
                  </div> : <p className="empty-state">No categorical columns were detected in this worksheet.</p>}
                </div>
              </details>
              {analysis.date_statistics.length > 0 && <details className="ss7-stat-section"><summary className="ss7-stat-heading"><span className="ss7-stat-heading-text"><strong>Date ranges</strong><small>Earliest, latest and missing dates</small></span><span className="ss7-chevron" aria-hidden="true">⌄</span></summary><div className="ss7-stat-content"><div className="table-scroll"><table><thead><tr><th>Column</th><th>Earliest</th><th>Latest</th><th>Missing N</th></tr></thead><tbody>{analysis.date_statistics.map(s=><tr key={s.column}><td>{s.column}</td><td>{str(s.earliest)}</td><td>{str(s.latest)}</td><td>{num(s.missing,0)}</td></tr>)}</tbody></table></div></div></details>}
            </div>}

            {activeTab === 'history' && file && originalFile && <PreparationHistory
              file={file} original={originalFile} sheet={selectedSheet} history={history} cursor={historyCursor}
              currentRows={analysis.overview.total_rows} originalRows={originalRows} currentColumns={analysis.overview.total_columns}
              view={historyView} onViewChange={setHistoryView}
              busy={analyzing} accepted={accepted}
              onUnaccept={key=>setAccepted(old=>old.filter(x=>x.key!==key))}
              onClearAccepted={()=>setAccepted([])}
              onRemove={index=>removeHistoryChange(index)} onReset={async()=>{await updateWorking(null);setAccepted([])}}>
            <div className="analytics-pane prep-data-table">
              <div className="prep-source-switch" role="group" aria-label="Dataset version">
                <button type="button" className={previewSource === 'working' ? 'is-selected' : ''} aria-pressed={previewSource === 'working'} disabled={analyzing} onClick={() => changePreviewSource('working')}>Working dataset</button>
                <button type="button" className={previewSource === 'original' ? 'is-selected' : ''} aria-pressed={previewSource === 'original'} disabled={analyzing} onClick={() => changePreviewSource('original')}>Original dataset</button>
              </div>
              <div className="chart-header">
                <div><h3>{previewSource === 'working' ? 'Cleaned working dataset' : 'Original dataset'}</h3><p className="muted">Search, filter, sort and browse all rows. Only the current page loads in the browser.</p></div>
                <div className="field-select"><label htmlFor="search-preview">Search all rows</label><input id="search-preview" value={search} type="search" placeholder="Search any column…" onChange={(event) => {setSearch(event.target.value);setPage(1)}}/></div>
              </div>
              <div className="explorer-controls">
                <div className="field-select"><label htmlFor="filter-column">Filter column</label><select id="filter-column" value={filterColumn} onChange={(event) => {setFilterColumn(event.target.value);setFilterValue('');setPage(1)}}><option value="">All columns</option>{tableColumns.map((col) => <option key={col} value={col}>{col}</option>)}</select></div>
                <div className="field-select"><label htmlFor="filter-value">Contains value</label><input id="filter-value" type="search" placeholder="Filter selected column…" disabled={!filterColumn} value={filterValue} onChange={(event) => {setFilterValue(event.target.value);setPage(1)}}/></div>
                <div className="field-select"><label htmlFor="page-size">Rows per page</label><select id="page-size" value={pageSize} onChange={(event) => {setPageSize(Number(event.target.value));setPage(1)}}>{PAGE_SIZES.map((size) => <option key={size} value={size}>{size}</option>)}</select></div>
                <button type="button" className="secondary explorer-clear" onClick={() => {setSearch('');setFilterColumn('');setFilterValue('');setSortBy('');setSortDir('asc');setPage(1)}}>Reset filters</button>
              </div>
              {rowsError && <div className="error" role="alert">{rowsError}</div>}
              {loadingRows && <p className="tiny-muted" role="status">Loading worksheet rows…</p>}
              {!loadingRows && !rowsError && pageResult && visibleRows.length === 0 && <p className="empty-state">No matching rows found.</p>}
              {!loadingRows && !rowsError && visibleRows.length > 0 && <div className="table-scroll" tabIndex={0}><table><thead><tr>{tableColumns.map((col) => <th key={col}><button className="sort-heading" type="button" title={`Sort by ${col}`} onClick={() => changeSort(col)}>{col} <span aria-hidden="true">{sortBy === col ? (sortDir === 'asc' ? '▲' : '▼') : '↕'}</span></button></th>)}</tr></thead><tbody>{visibleRows.map((row, rowIndex) => <tr key={`${page}-${rowIndex}`}>{tableColumns.map((col) => <td key={col} title={str(row[col])}>{formatCell(row[col], col, yearColumns)}</td>)}</tr>)}</tbody></table></div>}
              <div className="pagination"><span>{num(pageResult?.matching_rows ?? 0, 0)} matching / {num(pageResult?.total_rows ?? analysis.overview.total_rows, 0)} total records</span><div><button type="button" disabled={loadingRows || page <= 1} onClick={() => setPage((p) => Math.max(1, p - 1))}>Previous</button><span>Page {pageResult?.page ?? page} of {totalPages}</span><button type="button" disabled={loadingRows || page >= totalPages} onClick={() => setPage((p) => p + 1)}>Next</button></div></div>
            </div>
            </PreparationHistory>}

            {activeTab === 'statistical' && file && <StatisticalStudio file={file} sheet={selectedSheet} rowCount={analysis.overview.total_rows} columns={(preview.columns ?? []).map(c=>({name:c.name??c.column??'',type:yearColumns.includes(c.name??c.column??'')?'year':c.type,unique:analysis.column_quality.find(q=>(q.column??q.name)===(c.name??c.column))?.unique??analysis.column_quality.find(q=>(q.column??q.name)===(c.name??c.column))?.unique_values,missing:c.missing})).filter(c=>c.name)} initialColumn={exploreColumn||undefined} initialMetric={exploreMetric||undefined} />}
            {activeTab === 'transform' && file && <TransformationStudio file={file} sheet={selectedSheet} columns={(preview.columns ?? []).map(c=>({name:c.name??c.column??'',type:c.type})).filter(c=>c.name)} busy={analyzing} onApply={request=>updateWorking(request)} />}

            {activeTab === 'quality' && file && originalFile && <CleaningWorkspace
              file={file} original={originalFile} sheet={selectedSheet}
              columns={(preview.columns ?? []).map(c => ({name:c.name ?? c.column ?? '',type:c.type})).filter(c=>c.name)}
              columnQuality={analysis.column_quality} originalRows={originalRows} currentRows={analysis.overview.total_rows}
              dirty={dirty} history={history} cursor={historyCursor} busy={analyzing}
              onApply={request=>updateWorking(request)} onReset={async()=>{await updateWorking(null);setAccepted([])}}
              accepted={accepted} onAccept={(key,label)=>setAccepted(old=>old.some(a=>a.key===key)?old:[...old,{key,label,at:new Date().toISOString()}])} onUnaccept={key=>setAccepted(old=>old.filter(a=>a.key!==key))}
              onAcceptMany={decisions=>setAccepted(old=>{const existing=new Set(old.map(x=>x.key));const at=new Date().toISOString();return [...old,...decisions.filter(x=>!existing.has(x.key)).map(x=>({...x,at}))]})}
              onUnacceptMany={keys=>setAccepted(old=>{const removing=new Set(keys);return old.filter(x=>!removing.has(x.key))})}
              onDuplicates={()=>{if(!analyzing)setActiveTab('duplicates')}} />}

            {activeTab === 'duplicates' && <div className="analytics-pane"><button className="secondary" onClick={() => setActiveTab('quality')}>← Back to Data Cleaning</button>
              <div className="chart-header">
                <div><h3>Duplicate records</h3><p className="muted">Identical full rows are grouped together. Each unique repeated row is shown once, with its total number of occurrences. Nothing is deleted.</p></div>
                <div className="field-select"><label htmlFor="duplicate-search">Search duplicate records</label><input id="duplicate-search" type="search" value={duplicateSearch} placeholder="Search all duplicate columns…" onChange={(event) => {setDuplicateSearch(event.target.value);setDuplicatePage(1)}}/></div>
              </div>
              <div className="duplicate-summary">
                <div><span>Duplicate groups</span><strong>{duplicates ? num(duplicates.duplicate_groups, 0) : '—'}</strong></div>
                <div><span>Total rows involved</span><strong>{duplicates ? num(duplicates.duplicate_rows, 0) : '—'}</strong></div>
                <div><span>Extra duplicate rows</span><strong>{duplicates ? num(duplicates.extra_duplicate_rows, 0) : '—'}</strong></div>
              </div>
              <div className="explorer-controls">
                <div className="field-select"><label htmlFor="duplicate-size">Rows per page</label><select id="duplicate-size" value={duplicatePageSize} onChange={(event) => {setDuplicatePageSize(Number(event.target.value));setDuplicatePage(1)}}>{PAGE_SIZES.map((size) => <option key={size} value={size}>{size}</option>)}</select></div>
                <button type="button" className="secondary explorer-clear" onClick={() => {setDuplicateSearch('');setDuplicatePage(1)}}>Clear search</button>
              </div>
              {duplicateError && <div className="error" role="alert">{duplicateError}</div>}
              {loadingDuplicates && <p className="tiny-muted" role="status">Checking all worksheet rows for duplicates…</p>}
              {!loadingDuplicates && !duplicateError && duplicates?.duplicate_rows === 0 && <p className="empty-state">No exact duplicate rows found in this worksheet.</p>}
              {!loadingDuplicates && !duplicateError && duplicates && duplicates.duplicate_rows > 0 && duplicates.rows.length === 0 && <p className="empty-state">No duplicate rows match this search.</p>}
              {!loadingDuplicates && !duplicateError && duplicates && duplicates.rows.length > 0 && <div className="table-scroll" tabIndex={0}><table><thead><tr><th>Occurrences</th>{duplicates.columns.map((col) => <th key={col}>{col}</th>)}</tr></thead><tbody>{duplicates.rows.map((row, index) => <tr key={`${duplicatePage}-${index}`}><td className="first-cell"><span className="type-pill">{formatCell(row.__duplicate_count)}×</span></td>{duplicates.columns.map((col) => <td key={col} title={str(row[col])}>{formatCell(row[col], col, yearColumns)}</td>)}</tr>)}</tbody></table></div>}
              <div className="pagination"><span>{num(duplicates?.matching_rows ?? 0, 0)} matching duplicate groups</span><div><button type="button" disabled={loadingDuplicates || duplicatePage <= 1} onClick={() => setDuplicatePage((p) => Math.max(1, p - 1))}>Previous</button><span>Page {duplicates?.page ?? duplicatePage} of {duplicates?.total_pages ?? 1}</span><button type="button" disabled={loadingDuplicates || duplicatePage >= (duplicates?.total_pages ?? 1)} onClick={() => setDuplicatePage((p) => p + 1)}>Next</button></div></div>
              <p className="chart-note">Only identical full rows are grouped. The count is the number of times the complete row appears in the worksheet; no rows are removed.</p>
            </div>}


            {activeTab === 'dashboard' && file && <DashboardBuilder key={`${file.name}-${file.size}-${file.lastModified}-${selectedSheet}`} file={file} sheet={selectedSheet} columns={columns} columnTypes={builderTypes} totalRows={analysis.overview.total_rows} />}


          </section>
        </>
      ) : !hasResults ? <section className="empty-intro"><span className="empty-icon">✧</span><h2>Your insights will appear here</h2><p>Upload a dataset, choose a worksheet, and click <strong>Analyze worksheet</strong> to generate its profile.</p></section> : <section className="panel studio-ready"><h2>Dataset ready</h2><p>Open Data Overview to continue exploring your dataset.</p><button className="primary" onClick={() => setActiveTab('overview')}>Open overview</button></section>}
      {activeTab !== 'dashboard' && <footer className="workspace-footer">DATA ANALYTICS WORKSPACE <span>·</span> Powered by R &amp; React <span>·</span> Original source files remain unchanged</footer>}
    </main>
    </div>
  )
}
