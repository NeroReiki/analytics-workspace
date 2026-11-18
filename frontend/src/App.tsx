import { useEffect, useMemo, useRef, useState } from 'react'
import './App.css'
import './Studio.css'
import QualityCentre from './QualityCentre'
import DashboardBuilder from './DashboardBuilder'
import AdvancedAnalysis from './AdvancedAnalysis'

type Cell = string | number | boolean | null
type Row = Record<string, Cell>
type Metric = { label: string; value: string; detail?: string }
type ColumnProfile = { name?: string; column?: string; type: string; missing?: number; missing_percent?: number; unique?: number; unique_values?: number; total_rows?: number }
type NumericStat = { column: string; count: number; missing: number; zeros: number; mean: number | null; median: number | null; standard_deviation: number | null; minimum: number | null; maximum: number | null; q1: number | null; q3: number | null; sum: number | null }
type CategoryFrequency = { value: string; count: number; percentage: number }
type CategoryStat = { column: string; unique_values: number; missing: number; top_values: CategoryFrequency[] }
type DateStat = { column: string; count: number; missing: number; earliest: string | null; latest: string | null }
type Overview = { total_rows: number; total_columns: number; total_cells: number; missing_cells: number; duplicate_rows: number; completeness_percent: number; numeric_columns: number; categorical_columns: number; date_columns: number; logical_columns: number }
type Analysis = { status: string; selected_sheet: string; available_sheets: string[]; overview: Overview; numerical_statistics: NumericStat[]; categorical_statistics: CategoryStat[]; date_statistics: DateStat[]; column_quality: ColumnProfile[] }
type Preview = { status: string; selected_sheet: string; available_sheets: string[]; summary: { total_rows: number; total_columns: number; missing_cells: number; duplicate_rows: number }; columns: ColumnProfile[]; preview: Row[] }
type PageResult = { status: string; selected_sheet: string; columns: string[]; rows: Row[]; total_rows: number; matching_rows: number; page: number; page_size: number; total_pages: number }
type SheetResponse = { status: string; worksheets: string[] | string; total_sheets: number }
type Tab = 'overview' | 'statistics' | 'quality' | 'duplicates' | 'explorer' | 'dashboard' | 'advanced' | 'import'
type DuplicatesResult = { status: string; selected_sheet: string; columns: string[]; rows: Row[]; total_rows: number; duplicate_groups: number; duplicate_rows: number; extra_duplicate_rows: number; matching_rows: number; page: number; page_size: number; total_pages: number }

const MAX_FILE_BYTES = 20 * 1024 * 1024
const PAGE_SIZES = [25, 50, 100, 500]
const API_BASE = '/api'
const tabLabels: { key: Tab; label: string; icon: string }[] = [
  { key: 'import', label: 'Import data', icon: '⇧' },
  { key: 'overview', label: 'Overview', icon: '◫' },
  { key: 'statistics', label: 'Statistics', icon: '∑' },
  { key: 'quality', label: 'Data cleaning', icon: '◇' },
  { key: 'explorer', label: 'Data preview', icon: '▦' },
  { key: 'dashboard', label: 'Dashboard Builder', icon: '▤' },
  { key: 'advanced', label: 'Advanced analysis', icon: '⌁' },
]

function str(value: unknown): string { return value == null ? '—' : String(value) }
function num(value: number | null | undefined, digits = 2): string {
  return value == null || !Number.isFinite(value) ? '—' : value.toLocaleString('en-MY', { maximumFractionDigits: digits })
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

export default function App() {
  const [file, setFile] = useState<File | null>(null)
  const [sheets, setSheets] = useState<string[]>([])
  const [selectedSheet, setSelectedSheet] = useState('')
  const [analysis, setAnalysis] = useState<Analysis | null>(null)
  const [preview, setPreview] = useState<Preview | null>(null)
  const [activeTab, setActiveTab] = useState<Tab>('import')
  const [loadingSheets, setLoadingSheets] = useState(false)
  const [analyzing, setAnalyzing] = useState(false)
  const [error, setError] = useState('')
  const [search, setSearch] = useState('')
  const [page, setPage] = useState(1)
  const [pageSize, setPageSize] = useState(50)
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
    setSheets([]); setSelectedSheet(''); setAnalysis(null); setPreview(null)
    setError(''); setSearch(''); setPage(1); setPageSize(50); setSortBy(''); setSortDir('asc'); setFilterColumn(''); setFilterValue(''); setPageResult(null); setRowsError(''); setLoadingRows(false); setActiveTab('import')
    setLoadingSheets(false); setAnalyzing(false)
  }

  async function chooseFile(next: File | null) {
    resetForNewFile()
    setFile(null)
    if (!next) return
    if (!/\.(xlsx|xls|xlsm|csv|tsv)$/i.test(next.name)) { setError('Choose an XLSX, XLS, XLSM, CSV or TSV file.'); return }
    if (next.size === 0) { setError('This file is empty.'); return }
    if (next.size > MAX_FILE_BYTES) { setError('The maximum upload size is 20 MB.'); return }
    setFile(next)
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
    requestController.current?.abort()
    rowsController.current?.abort()
    duplicateController.current?.abort()
    duplicateRequest.current += 1
    pageRequest.current += 1
    latestRequest.current += 1
    setDuplicates(null); setDuplicatePage(1); setDuplicatePageSize(50); setDuplicateSearch(''); setDuplicateError(''); setLoadingDuplicates(false)
    setSelectedSheet(name); setAnalysis(null); setPreview(null)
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
      setActiveTab('overview')
    } catch (err) {
      if (token !== latestRequest.current) return
      setError(err instanceof Error ? err.message : 'Analysis failed. Check the R API.')
    } finally {
      if (token === latestRequest.current) setAnalyzing(false)
    }
  }

  // Fetch only the current page. Search, sorting and filtering run over the full worksheet in R.
  useEffect(() => {
    if (!file || !analysis || !selectedSheet || activeTab !== 'explorer') return
    const controller = new AbortController()
    rowsController.current?.abort()
    rowsController.current = controller
    const token = ++pageRequest.current
    setLoadingRows(true)
    setRowsError('')
    const params = new URLSearchParams({
      sheet: selectedSheet, page: String(page), page_size: String(pageSize),
      search, sort_by: sortBy, sort_dir: sortDir,
      filter_column: filterColumn, filter_value: filterValue,
    })
    void postWorkbook(`/excel/rows?${params.toString()}`, file, controller.signal)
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
  }, [file, analysis, selectedSheet, activeTab, page, pageSize, search, sortBy, sortDir, filterColumn, filterValue])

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

  const columns = useMemo(() => pageResult?.columns ?? preview?.columns.map((col) => col.name ?? col.column ?? '').filter(Boolean) ?? [], [pageResult, preview])
  const yearColumns = useMemo(() => (preview?.columns ?? []).map((col) => col.name ?? col.column ?? '').filter((col) => isYearColumn(col, preview?.preview ?? [])), [preview])
  const visibleRows = pageResult?.rows ?? []
  const builderTypes = Object.fromEntries((preview?.columns ?? []).map((c) => [c.name ?? c.column ?? '', c.type]))
  const totalPages = pageResult?.total_pages ?? 1
  function changeSort(column: string) {
    if (sortBy === column) setSortDir((current) => current === 'asc' ? 'desc' : 'asc')
    else { setSortBy(column); setSortDir('asc') }
    setPage(1)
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
        <nav aria-label="Workspace">{navigation.map(tab => <button key={tab.key} type="button" disabled={tab.key !== 'import' && !hasResults} title={tab.label} aria-label={tab.label} className={(activeTab === tab.key || (activeTab === 'duplicates' && tab.key === 'quality')) ? 'selected' : ''} aria-current={activeTab === tab.key ? 'page' : undefined} onClick={() => {setActiveTab(tab.key);setPage(1)}}><span aria-hidden="true">{tab.icon}</span><span className="studio-nav-text">{tab.label}</span></button>)}</nav>
        <div className="studio-project"><small>ACTIVE DATASET</small><strong>{file?.name ?? 'No dataset loaded'}</strong><span>{selectedSheet || 'Choose a workbook'}</span></div>
        <label className="studio-legacy"><input type="checkbox" checked={legacyDashboard} onChange={e => {setLegacyDashboard(e.target.checked);if (!e.target.checked && activeTab === 'dashboard') setActiveTab('overview')}}/> Show legacy dashboard</label>
        <small className="studio-version">Phase 3 · Local workspace</small>
      </aside>
    <main className={`workspace analytics-app ${activeTab === 'dashboard' && hasResults ? 'builder-focus-mode' : ''}`}>
      {!(activeTab === 'dashboard' && hasResults) && <header className="page-header analytics-header">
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
            <span>{file ? `${num(file.size / 1024, 1)} KB · Ready to profile` : 'XLSX · XLS · XLSM · CSV · TSV · Maximum 20 MB'}</span>
            <input ref={inputRef} id="workbook" type="file" accept=".xlsx,.xls,.xlsm,.csv,.tsv" className="visually-hidden" onChange={(event) => { void chooseFile(event.target.files?.[0] ?? null) }} />
            <button className="secondary choose-button" type="button" disabled={loadingSheets || analyzing} onClick={() => { if (inputRef.current) inputRef.current.value = ''; inputRef.current?.click() }}>{file ? 'Change workbook' : 'Browse files'}</button>
          </div>
          <div className="dataset-controls">
            <label htmlFor="worksheet">Worksheet</label>
            <select id="worksheet" value={selectedSheet} disabled={!sheets.length || loadingSheets || analyzing} onChange={(event) => changeSheet(event.target.value)}>
              {sheets.length === 0 ? <option value="">Upload a workbook first</option> : sheets.map((sheet) => <option key={sheet} value={sheet}>{sheet}</option>)}
            </select>
            <p className="tiny-muted">{loadingSheets ? 'Reading worksheet names…' : sheets.length ? `${sheets.length} worksheet${sheets.length === 1 ? '' : 's'} detected` : 'Worksheet names appear automatically'}</p>
            <button type="button" className="primary analyze-button" disabled={!file || !selectedSheet || loadingSheets || analyzing} onClick={() => void analyzeFile()}>
              {analyzing ? 'Analyzing workbook…' : 'Analyze worksheet'} <span aria-hidden="true">↗</span>
            </button>
            {hasResults && <span className="analysis-success" role="status">✓ Analysis complete for {selectedSheet}</span>}
          </div>
        </div>
        {error && <div className="error" role="alert">{error}</div>}
      </section>}

      {hasResults && activeTab !== 'import' ? (
        <>
          {activeTab !== 'dashboard' && <section className="metrics analytics-metrics" aria-label="Dataset summary">
            {overviewMetrics.map((item) => <article className="panel metric-card" key={item.label}><span>{item.label}</span><strong>{item.value}</strong><small>{item.detail}</small></article>)}
          </section>}
          <section className="panel analytics-results" aria-label="Analytics results">
            {activeTab === 'dashboard' ? (
              <div className="builder-focus-heading">
                <div>
                  <div className="app-kicker"><span className="pulse-dot"/> DATA ANALYTICS PLATFORM <span className="kicker-separator">/</span> BUILDER MODE</div>
                  <h2>Dashboard Studio</h2>
                  <p className="muted">{file?.name} · {selectedSheet} · {num(analysis.overview.total_rows, 0)} records</p>
                </div>
                <button className="builder-exit-button" type="button" onClick={() => setActiveTab('overview')}>← Back to analytics</button>
              </div>
            ) : (
              <div className="result-heading"><div className="section-heading"><span className="section-index">02</span><div><h2>Explore your data</h2><p className="muted">{selectedSheet} <span className="dot-separator">·</span> {num(analysis.overview.total_rows, 0)} rows</p></div></div><span className="live-indicator">● Analysis ready</span></div>
            )}


            {activeTab === 'overview' && <div className="content-layout">
              <div className="detail-card"><h3>Dataset structure</h3><p className="muted">Automatically identified field types</p><div className="type-grid">
                {([['Numeric', analysis.overview.numeric_columns - yearColumns.length], ['Year', yearColumns.length], ['Categorical', analysis.overview.categorical_columns], ['Date', analysis.overview.date_columns], ['Logical', analysis.overview.logical_columns]] as const).map(([label, value]) => <div className="type-stat" key={label}><strong>{num(value, 0)}</strong><span>{label}</span></div>)}
              </div><div className="subtle-rule"/><h3>Data integrity</h3><div className="summary-list"><div><span>Missing cells</span><strong>{num(analysis.overview.missing_cells, 0)}</strong></div><div><span>Duplicate rows</span><strong>{num(analysis.overview.duplicate_rows, 0)}</strong></div><div><span>Non-missing cells</span><strong>{num(analysis.overview.total_cells - analysis.overview.missing_cells, 0)}</strong></div></div></div>
              <div className="detail-card"><h3>Column inventory</h3><p className="muted">Types are inferred by the R backend</p><div className="mini-columns">{analysis.column_quality.map((col, index) => <div className="mini-column" key={`${col.column}-${index}`}><div><strong>{col.column}</strong><span>{yearColumns.includes(col.column ?? col.name ?? '') ? 'year' : col.type}</span></div><small>{num(col.missing, 0)} missing</small></div>)}</div></div>
            </div>}

            {activeTab === 'statistics' && <div className="analytics-pane"><h3>Numerical descriptive statistics</h3><p className="muted">Detected year columns are excluded from descriptive measures. Other identifier columns may still need interpretation.</p>
              {analysis.numerical_statistics.some((s) => !yearColumns.includes(s.column)) ? <div className="table-scroll" tabIndex={0}><table><thead><tr>{['Column','Count','Missing','Zeros','Mean','Median','Std. dev.','Min','Q1','Q3','Max'].map((h) => <th key={h}>{h}</th>)}</tr></thead><tbody>{analysis.numerical_statistics.filter((s) => !yearColumns.includes(s.column)).map((s) => <tr key={s.column}><td className="first-cell">{s.column}</td><td>{num(s.count, 0)}</td><td>{num(s.missing, 0)}</td><td>{num(s.zeros, 0)}</td><td>{num(s.mean, 4)}</td><td>{num(s.median, 4)}</td><td>{num(s.standard_deviation, 4)}</td><td>{num(s.minimum, 4)}</td><td>{num(s.q1, 4)}</td><td>{num(s.q3, 4)}</td><td>{num(s.maximum, 4)}</td></tr>)}</tbody></table></div> : <p className="empty-state">No numeric columns found in this worksheet.</p>}
              <div className="stats-category-heading"><div><h3>Categorical descriptive statistics</h3><p className="muted">Frequency counts show how often each non-missing category occurs. Expand a column and scroll to browse all its values.</p></div></div>
              {analysis.categorical_statistics.length ? <div className="categorical-stats-grid">
                {analysis.categorical_statistics.map(stat => <details className="categorical-stats-card" key={stat.column} open={analysis.categorical_statistics.length <= 3}>
                  <summary><strong>{stat.column}</strong><span>{num(stat.unique_values, 0)} distinct values <span aria-hidden="true">▾</span></span></summary>
                  <div className="categorical-stats-meta"><span>Missing: <b>{num(stat.missing,0)}</b></span><span>{num(stat.top_values.length,0)} of {num(stat.unique_values,0)} values</span></div>
                  {stat.top_values.length ? <div className="categorical-stats-frequency">
                    {stat.top_values.map((entry, index) => <div className="categorical-stats-entry" key={`${stat.column}-${index}`}>
                      <div className="categorical-stats-entry-text"><span title={entry.value}>{entry.value || '(empty text)'}</span><b>{num(entry.count,0)}</b></div>
                    </div>)}
                  </div> : <p className="muted">No non-missing category values.</p>}
                </details>)}
              </div> : <p className="empty-state">No categorical columns were detected in this worksheet.</p>}
              {analysis.date_statistics.length > 0 && <><h3 className="subsection-heading">Date ranges</h3><div className="table-scroll"><table><thead><tr><th>Column</th><th>Earliest</th><th>Latest</th><th>Missing</th></tr></thead><tbody>{analysis.date_statistics.map((s) => <tr key={s.column}><td>{s.column}</td><td>{str(s.earliest)}</td><td>{str(s.latest)}</td><td>{num(s.missing, 0)}</td></tr>)}</tbody></table></div></>}
            </div>}

            {activeTab === 'quality' && file && <QualityCentre file={file} sheet={selectedSheet} onDuplicates={() => setActiveTab('duplicates')} />}
            {activeTab === 'quality' && <div className="analytics-pane"><h3>Column quality report</h3><p className="muted">Missing values are not the same as reported numeric zero. This report describes missingness and distinct values; it does not verify source accuracy.</p><div className="table-scroll"><table><thead><tr><th>Column</th><th>Detected type</th><th>Missing</th><th>Unique values</th></tr></thead><tbody>{analysis.column_quality.map((c, index) => <tr key={`${c.column}-${index}`}><td className="first-cell">{c.column}</td><td><span className="type-pill">{yearColumns.includes(c.column ?? c.name ?? '') ? 'year' : c.type}</span></td><td>{num(c.missing, 0)}</td><td>{num(c.unique_values, 0)}</td></tr>)}</tbody></table></div></div>}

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

            {activeTab === 'advanced' && file && <AdvancedAnalysis file={file} sheet={selectedSheet} sheets={sheets} columnTypes={builderTypes} />}

            {activeTab === 'dashboard' && file && <DashboardBuilder key={`${file.name}-${file.size}-${file.lastModified}-${selectedSheet}`} file={file} sheet={selectedSheet} columns={columns} columnTypes={builderTypes} totalRows={analysis.overview.total_rows} />}

            {activeTab === 'explorer' && <div className="analytics-pane">
              <div className="chart-header">
                <div><h3>All worksheet records</h3><p className="muted">Search, filter and sort across the entire worksheet. Only the current page is loaded into your browser.</p></div>
                <div className="field-select"><label htmlFor="search-preview">Search all rows</label><input id="search-preview" value={search} type="search" placeholder="Search any column…" onChange={(event) => {setSearch(event.target.value);setPage(1)}}/></div>
              </div>
              <div className="explorer-controls">
                <div className="field-select"><label htmlFor="filter-column">Filter column</label><select id="filter-column" value={filterColumn} onChange={(event) => {setFilterColumn(event.target.value);setFilterValue('');setPage(1)}}><option value="">All columns</option>{columns.map((col) => <option key={col} value={col}>{col}</option>)}</select></div>
                <div className="field-select"><label htmlFor="filter-value">Contains value</label><input id="filter-value" type="search" placeholder="Filter selected column…" disabled={!filterColumn} value={filterValue} onChange={(event) => {setFilterValue(event.target.value);setPage(1)}}/></div>
                <div className="field-select"><label htmlFor="page-size">Rows per page</label><select id="page-size" value={pageSize} onChange={(event) => {setPageSize(Number(event.target.value));setPage(1)}}>{PAGE_SIZES.map((size) => <option key={size} value={size}>{size}</option>)}</select></div>
                <button type="button" className="secondary explorer-clear" onClick={() => {setSearch('');setFilterColumn('');setFilterValue('');setSortBy('');setSortDir('asc');setPage(1)}}>Reset filters</button>
              </div>
              {rowsError && <div className="error" role="alert">{rowsError}</div>}
              {loadingRows && <p className="tiny-muted" role="status">Loading worksheet rows…</p>}
              {!loadingRows && !rowsError && visibleRows.length === 0 && <p className="empty-state">No matching rows found.</p>}
              {!loadingRows && !rowsError && visibleRows.length > 0 && <div className="table-scroll" tabIndex={0}><table><thead><tr>{columns.map((col) => <th key={col}><button className="sort-heading" type="button" title={`Sort by ${col}`} onClick={() => changeSort(col)}>{col} <span aria-hidden="true">{sortBy === col ? (sortDir === 'asc' ? '▲' : '▼') : '↕'}</span></button></th>)}</tr></thead><tbody>{visibleRows.map((row, rowIndex) => <tr key={`${page}-${rowIndex}`}>{columns.map((col) => <td key={col} title={str(row[col])}>{formatCell(row[col], col, yearColumns)}</td>)}</tr>)}</tbody></table></div>}
              <div className="pagination"><span>{num(pageResult?.matching_rows ?? 0, 0)} matching / {num(pageResult?.total_rows ?? analysis.overview.total_rows, 0)} total records</span><div><button type="button" disabled={loadingRows || page <= 1} onClick={() => setPage((p) => Math.max(1, p - 1))}>Previous</button><span>Page {pageResult?.page ?? page} of {totalPages}</span><button type="button" disabled={loadingRows || page >= totalPages} onClick={() => setPage((p) => p + 1)}>Next</button></div></div>
            </div>}
          </section>
        </>
      ) : !hasResults ? <section className="empty-intro"><span className="empty-icon">✧</span><h2>Your insights will appear here</h2><p>Upload a dataset, choose a worksheet, and click <strong>Analyze worksheet</strong> to generate its profile.</p></section> : <section className="panel studio-ready"><h2>Dataset ready</h2><p>Open Data Overview to continue exploring your dataset.</p><button className="primary" onClick={() => setActiveTab('overview')}>Open overview</button></section>}
      {activeTab !== 'dashboard' && <footer className="workspace-footer">DATA ANALYTICS WORKSPACE <span>·</span> Powered by R &amp; React <span>·</span> Original source files remain unchanged</footer>}
    </main>
    </div>
  )
}
