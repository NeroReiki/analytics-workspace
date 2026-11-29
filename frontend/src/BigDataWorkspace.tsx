import { useEffect, useMemo, useRef, useState } from 'react'
import StatisticalStudio from './StatisticalStudio'
import DashboardBuilder from './DashboardBuilder'
import './BigDataWorkspace.css'

type Config = { available: boolean; max_bytes: number; chunk_bytes: number; memory_limit: string }
type Column = { name: string; type: string }
type History = {action:string;column:string;affected:number;rows_before:number;rows_after:number;at:string}
export type DiskDataset = { id: string; name: string; rows: number; columns: Column[]; size: number; engine: string; revision:number; history:History[] }
type Dataset=DiskDataset
export type DiskTab='import'|'overview'|'statistics'|'quality'|'transform'|'history'|'statistical'|'dashboard'|'duplicates'
type Descriptive={column:string;valid:number;excluded:number;zeros:number;mean:number|null;sd:number|null;minimum:number|null;maximum:number|null;q1:number|null;median:number|null;q3:number|null}
type Access={eligible:boolean;reason:string;reference?:string;columns:Column[]}
const isNumeric=(t:string)=>/^(U?(TINY|SMALL|BIG|HUGE)?INT(EGER)?|FLOAT|DOUBLE|REAL|DECIMAL|NUMERIC|BIGNUM)($|\()/i.test(t)
const titles:Record<DiskTab,string>={import:'Import data',overview:'Overview',statistics:'Statistics',quality:'Data Cleaning',transform:'Transform data',history:'History & preview',statistical:'Statistical Analysis',dashboard:'Dashboard Builder',duplicates:'Data Cleaning'}
type ProfileColumn = Column & { missing: number; distinct_count: number; mean: number | null; minimum: string | null; maximum: string | null }
type Profile = { rows: number; columns: ProfileColumn[]; missing_cells: number }
type Row = Record<string, string | null>
type Page = { rows: Row[]; page: number; pages: number; total: number }
type CategoryPage = { values: { value: string; count: number; truncated: boolean }[]; page: number; pages: number; total: number }
type Treatment = 'missing' | 'fill' | 'trim' | 'duplicates' | 'outliers' | 'uppercase' | 'lowercase'
type CleanPreview = {token:string;affected:number;examples:Row[];note:string;can_apply:boolean;q1?:number;q3?:number;iqr?:number;lower?:number;upper?:number}
const fmt = (value: number | null | undefined) => value == null || !Number.isFinite(value) ? '—' : value.toLocaleString('en-MY', { maximumFractionDigits: 4 })
const bytes = (size: number) => size >= 1024 ** 3 ? `${fmt(size / 1024 ** 3)} GiB` : `${fmt(size / 1024 ** 2)} MiB`
const asArray = <T,>(value: T[] | T | null | undefined): T[] => Array.isArray(value) ? value : value == null ? [] : [value]
async function request<T>(route: string, params: Record<string, string | number> = {}, method = 'GET', body?: Blob, signal?: AbortSignal): Promise<T> {
  const query = new URLSearchParams(Object.entries(params).map(([key, val]) => [key, String(val)]))
  const response = await fetch(`/api/big/${route}?${query}`, { method, body, signal, headers: body ? { 'Content-Type': 'application/octet-stream' } : undefined })
  let data: T & { message?: string; error?: string }
  try { data = await response.json() } catch { throw new Error(`Large-data API did not return JSON (HTTP ${response.status}). Check the R server.`) }
  if (!response.ok) throw new Error(data.message || data.error || `Request failed (HTTP ${response.status}).`)
  return data
}
function Pager({page,pages,onChange,disabled}:{page:number;pages:number;onChange:(p:number)=>void;disabled:boolean}) {
  const [jump,setJump] = useState('')
  return <div className="bd-pager"><button type="button" className="secondary" disabled={disabled||page<=1} onClick={()=>onChange(page-1)}>Previous</button><span>Page {fmt(page)} of {fmt(pages)}</span><button type="button" className="secondary" disabled={disabled||page>=pages} onClick={()=>onChange(page+1)}>Next</button><form onSubmit={e=>{e.preventDefault();const n=Number(jump);if(Number.isInteger(n)&&n>=1&&n<=pages){onChange(n);setJump('')}}}><input aria-label="Go to page" type="number" min={1} max={pages} step={1} placeholder="Page" value={jump} onChange={e=>setJump(e.target.value)} disabled={disabled}/><button type="submit" className="secondary" disabled={disabled||!jump}>Go</button></form></div>
}
export default function BigDataWorkspace({incoming,tab,onDataset,onBusy,onExit}:{incoming:File;tab:DiskTab;onDataset:(d:Dataset)=>void;onBusy:(busy:boolean)=>void;onExit:()=>void}) {
  const [config,setConfig] = useState<Config|null>(null)
  const [configError,setConfigError] = useState('')
  const [file,setFile] = useState<File|null>(incoming)
  const [allText,setAllText] = useState(false)
  const [dataset,setDataset] = useState<Dataset|null>(null)
  const [descriptive,setDescriptive]=useState<Descriptive[]|null>(null)
  const [access,setAccess]=useState<Access|null>(null)
  const [x,setX]=useState(''),[y,setY]=useState('')
  const [pearson,setPearson]=useState<{n:number;r:number|null}|null>(null)
  const refFile=useMemo(()=>access?.eligible&&access.reference?new File([access.reference],`${dataset?.name||'dataset'}.ssdb`,{type:'application/octet-stream'}):null,[access,dataset?.name])

  const [page,setPage] = useState<Page|null>(null)
  const [profile,setProfile] = useState<Profile|null>(null)
  const rColumns=useMemo(()=>asArray(access?.columns).map(c=>({...c,unique:profile?.columns.find(p=>p.name===c.name)?.distinct_count,missing:profile?.columns.find(p=>p.name===c.name)?.missing})),[access,profile])
  const [category,setCategory] = useState('')
  const [search,setSearch] = useState('')
  const [appliedSearch,setAppliedSearch] = useState('')
  const [frequencies,setFrequencies] = useState<CategoryPage|null>(null)
  const [action,setAction] = useState<Treatment>('missing')
  const [cleanColumn,setCleanColumn] = useState('')
  const [replacement,setReplacement] = useState('')
  const [review,setReview] = useState<CleanPreview|null>(null)
  const [exportPath,setExportPath] = useState('')
  const [busy,setBusy] = useState('')
  const [progress,setProgress] = useState(0)
  const [error,setError] = useState('')
  const [notice,setNotice] = useState('')
  const uploadController = useRef<AbortController|null>(null)
  const loadConfig = async () => {
    setConfigError('')
    try {setConfig(await request<Config>('config'))}catch(e){setConfigError(e instanceof Error?e.message:'Cannot connect to large-data API.')}
  }
  useEffect(()=>{void loadConfig()},[])
  useEffect(()=>{onBusy(!!busy)},[busy,onBusy])
  useEffect(()=>{setReview(null);setAction(tab==='transform'?'trim':'missing');setReplacement('')},[tab])
  async function fetchPage(id:string,number:number) {
    const result = await request<Page>('rows',{id,page:number,size:50})
    setPage({...result,rows:asArray(result.rows)})
  }
  async function fetchProfile(id:string){const p=await request<Profile>('profile',{id});setProfile({...p,columns:asArray(p.columns)})}
  function clearResults() {setReview(null);setExportPath('');setCleanColumn('');setReplacement('');setAction('missing');setDataset(null);setPage(null);setProfile(null);setCategory('');setSearch('');setAppliedSearch('');setFrequencies(null);setDescriptive(null);setAccess(null);setPearson(null)}
  async function startUpload() {
    if(!file||!config?.available||busy)return
    if(!/\.(csv|tsv|parquet)$/i.test(file.name)){setError('Choose CSV, TSV or Parquet.');return}
    if(!file.size||file.size>config.max_bytes){setError(`Choose a non-empty file no larger than ${bytes(config.max_bytes)}.`);return}
    if(dataset){setError('Remove the current disk dataset before importing another one.');return}
    setError('');setNotice('');setProgress(0);setBusy('Uploading');clearResults()
    let id = ''
    const controller = new AbortController();uploadController.current=controller
    try {
      // Start is not aborted: we need its ID for cleanup even if cancel is pressed immediately.
      const start = await request<{id:string;chunk_bytes:number}>('start',{name:file.name,size:file.size,all_text:String(allText)},'POST')
      id=start.id
      if(controller.signal.aborted)throw new DOMException('Upload cancelled','AbortError')
      const chunkSize=start.chunk_bytes
      if(!Number.isInteger(chunkSize)||chunkSize<=0)throw new Error('Invalid server chunk size.')
      for(let offset=0;offset<file.size;) {
        const end=Math.min(offset+chunkSize,file.size)
        const result=await request<{received:number}>('chunk',{id,offset},'POST',file.slice(offset,end),controller.signal)
        if(result.received!==end)throw new Error('Server upload offset does not match the local file.')
        offset=end;setProgress(offset/file.size*100)
      }
      if(controller.signal.aborted)throw new DOMException('Upload cancelled','AbortError')
      uploadController.current=null
      setBusy('Building disk dataset')
      const result=await request<Dataset>('finish',{id},'POST')
      const ready={...result,columns:asArray(result.columns),history:asArray(result.history)}
      setDataset(ready);onDataset(ready);const nums=ready.columns.filter(c=>isNumeric(c.type));setX(nums[0]?.name||'');setY(nums[1]?.name||'');setCleanColumn(ready.columns[0]?.name||'');setCategory(ready.columns[0]?.name||'');setFile(null)
      setBusy('Loading preview')
      // Once committed, retain the dataset even if the first preview fails.
      id=''
      await fetchPage(ready.id,1)
      setNotice('Import complete. Preview is ready.')
      setBusy('Profiling all records')
      await fetchProfile(ready.id)
      setNotice('Import and full-dataset profiling complete.')
    } catch(e) {
      let message=controller.signal.aborted?'Upload cancelled.':e instanceof Error?e.message:'Import failed.'
      if(id)try{await request('remove',{id},'POST')}catch{message+=' A temporary cache may remain in Data/bigdata.'}
      setError(message)
    }finally{uploadController.current=null;setBusy('')}
  }
  async function run(label:string,fn:()=>Promise<void>) {
    if(busy)return
    setBusy(label);setError('');setNotice('')
    try{await fn()}catch(e){setError(e instanceof Error?e.message:'Request failed.')}finally{setBusy('')}
  }
  function navigatePage(n:number){if(dataset)void run('Loading preview',()=>fetchPage(dataset.id,n))}
  function loadProfile(){if(dataset)void run('Scanning every column',()=>fetchProfile(dataset.id))}
  function loadCategories(n:number,q=appliedSearch,c=category){if(dataset&&c)void run('Counting categories',async()=>{const r=await request<CategoryPage>('categories',{id:dataset.id,column:c,search:q,page:n});setFrequencies({...r,values:asArray(r.values)});setAppliedSearch(q)})}
  function removeDataset(){if(dataset&&window.confirm('Remove this local DuckDB cache? Your original file will not be changed.'))void run('Removing cache',async()=>{await request('remove',{id:dataset.id},'POST');clearResults();onExit()})}
  function previewTreatment(){if(dataset)void run('Scanning for affected records',async()=>{setReview(null);const r=await request<CleanPreview>('clean/preview',{id:dataset.id,action,column: selectedTreatmentColumn,value:replacement},'POST');setReview({...r,examples:asArray(r.examples)})})}
  function applyTreatment(){if(dataset&&review?.can_apply&&review.affected>0&&window.confirm(`Apply this treatment to ${fmt(review.affected)} records in the working copy? This cannot be undone in this phase.`))void run('Applying treatment',async()=>{const result=await request<Dataset & {affected:number}>('clean/apply',{id:dataset.id,token:review.token},'POST');const updated={...result,columns:asArray(result.columns),history:asArray(result.history)};setDataset(updated);onDataset(updated);setReview(null);setProfile(null);setFrequencies(null);setPage(null);setExportPath('');setAccess(null);setDescriptive(null);setPearson(null);setNotice(`Treatment applied to ${fmt(result.affected)} records. Category and analysis results have been reset.`);setBusy('Refreshing dataset profile');await fetchProfile(result.id)})}
  function exportData(format:'csv'|'parquet'){if(dataset)void run('Writing cleaned dataset to disk',async()=>{const r=await request<{path:string;bytes:number;rows:number}>('export',{id:dataset.id,format},'POST');setExportPath(r.path);setNotice(`Exported ${fmt(r.rows)} records (${bytes(r.bytes)}).`)})}
  function loadDescriptive(){if(dataset)void run('Calculating numeric summaries',async()=>{const r=await request<{values:Descriptive[]}>('descriptive',{id:dataset.id});setDescriptive(asArray(r.values))})}
  function checkR(){if(dataset)void run('Checking full dataset for R analysis',async()=>{const result=await request<Access>('r-access',{id:dataset.id});if(result.eligible&&!profile)await fetchProfile(dataset.id);setAccess({...result,columns:asArray(result.columns)})})}
  function calculatePearson(){if(dataset)void run('Computing full-dataset correlation',async()=>{setPearson(null);setPearson(await request<{n:number;r:number|null}>('pearson',{id:dataset.id,x,y}))})}
  const numeric=dataset?.columns.filter(c=>isNumeric(c.type))??[]
  const treatmentColumns=dataset?.columns.filter(c=>action==='outliers'?isNumeric(c.type):['trim','uppercase','lowercase'].includes(action)?c.type==='VARCHAR':true)??[]
  const selectedTreatmentColumn=treatmentColumns.some(c=>c.name===cleanColumn)?cleanColumn:(treatmentColumns[0]?.name||'')
  return <section className="panel bd-workspace" aria-label={titles[tab]}>
    <div className="bd-heading"><div><div className="app-kicker">STAT STUDIO / WORKSPACE</div><h2>{titles[tab]}</h2><p className="muted">{tab==='import'?'Import a dataset and keep the original source unchanged.':'Working dataset — disk-backed processing'}</p></div><span className="bd-engine">DuckDB</span></div>
    {configError&&<div className="error" role="alert">{configError} <button type="button" className="secondary" onClick={()=>void loadConfig()}>Retry</button></div>}
    {config&&!config.available&&<div className="error" role="alert">DuckDB is not installed. Run backend/setup.R, restart the R server and refresh this page.</div>}
    {tab==='import'&&<div className="bd-note">CSV, TSV and Parquet use the disk engine at any size. Current upload limit: {config?bytes(config.max_bytes):'1 GiB'}. Large operations require free disk space.</div>}
    {!dataset&&<div className="bd-import"><div><strong>Selected dataset</strong>{file&&<p>{file.name} · {bytes(file.size)}</p>}<button type="button" className="secondary" disabled={!!busy} onClick={onExit}>Choose another file</button></div><div><label className="bd-check"><input type="checkbox" checked={allText} disabled={!!busy||/\.parquet$/i.test(file?.name||'')} onChange={e=>setAllText(e.target.checked)}/> Import CSV/TSV columns as text</label><p className="tiny-muted">Useful for leading-zero codes and mixed types. Otherwise types are inferred; malformed rows are rejected, not silently skipped.</p><button type="button" className="primary" disabled={!config?.available||!file||!!busy} onClick={()=>void startUpload()}>Analyze dataset</button></div></div>}
    {busy&&<div className="bd-progress" role="status"><strong>{busy}…</strong>{busy==='Uploading'?<><progress max={100} value={progress}/><span>{progress.toFixed(1)}% uploaded</span><button type="button" className="secondary" onClick={()=>uploadController.current?.abort()}>Cancel upload</button></>:<p className="tiny-muted">The server is working on disk. Do not close it; the current operation must finish before the next request.</p>}</div>}
    {error&&<div className="error" role="alert">{error}</div>}{notice&&<p className="bd-notice" role="status">{notice}</p>}
    {dataset&&<>
      <div className="bd-dataset"><div><strong>{dataset.name}</strong><p className="tiny-muted">Local disk dataset · {bytes(dataset.size)} source file</p></div>{tab==='import'&&<button className="secondary" type="button" disabled={!!busy} onClick={removeDataset}>Remove dataset / import another</button>}</div>
      <div className="bd-metrics"><div><span>Records</span><strong>{fmt(dataset.rows)}</strong></div><div><span>Columns</span><strong>{fmt(dataset.columns.length)}</strong></div><div><span>Missing cells</span><strong>{profile?fmt(profile.missing_cells):'Not scanned'}</strong></div><div><span>Engine</span><strong>DuckDB</strong></div></div>
      {tab==='history'&&<><p className="tiny-muted">50 records per page, retrieved from disk. Values are shown as text (up to 500 characters); import order may differ from source order.</p>{page?<><div className="bd-scroll"><table><thead><tr><th>#</th>{dataset.columns.map(c=><th key={c.name}>{c.name}<small>{c.type}</small></th>)}</tr></thead><tbody>{page.rows.map((r,i)=><tr key={i}><td>{fmt((page.page-1)*50+i+1)}</td>{dataset.columns.map(c=><td key={c.name} title={r[c.name]??'Missing'}>{r[c.name]===null?<span className="bd-null">NA</span>:r[c.name]??'—'}</td>)}</tr>)}</tbody></table></div><Pager page={page.page} pages={page.pages} onChange={navigatePage} disabled={!!busy}/></>:<button type="button" className="secondary" disabled={!!busy} onClick={()=>navigatePage(1)}>Load preview</button>}</>}
      {tab==='overview'&&<><p className="tiny-muted">Exact counts scan all imported records, including high-cardinality columns. Missing = SQL NULL. Distinct excludes NULL. Numeric means use finite double values; min/max retain the source type.</p>{!profile&&<button type="button" className="primary" disabled={!!busy} onClick={loadProfile}>Run full dataset profile</button>}<div className="bd-scroll"><table><thead><tr><th>Column</th><th>Detected type</th><th>Missing</th><th>Distinct values</th><th>Mean</th><th>Minimum</th><th>Maximum</th></tr></thead><tbody>{dataset.columns.map((c,i)=>{const p=profile?.columns[i];return <tr key={c.name}><td>{c.name}</td><td>{c.type}</td><td>{fmt(p?.missing)}</td><td>{fmt(p?.distinct_count)}</td><td>{fmt(p?.mean)}</td><td>{p?.minimum??'—'}</td><td>{p?.maximum??'—'}</td></tr>})}</tbody></table></div></>}
      {tab==='statistics'&&<><h3>Numerical descriptive statistics</h3><p className="tiny-muted">Full dataset, finite numeric values only. Quartiles and median are approximate; sample standard deviation uses n−1. Excluded counts include missing and non-finite values.</p>{descriptive===null?<button className="primary" disabled={!!busy} onClick={loadDescriptive}>Calculate numerical statistics</button>:<div className="bd-scroll"><table><thead><tr>{['Column','Valid N','Excluded N','Zeros','Mean','Median','SD','Min','Q1','Q3','Max'].map(h=><th key={h}>{h}</th>)}</tr></thead><tbody>{descriptive.map(d=><tr key={d.column}><td>{d.column}</td>{[d.valid,d.excluded,d.zeros,d.mean,d.median,d.sd,d.minimum,d.q1,d.q3,d.maximum].map((v,i)=><td key={i}>{fmt(v)}</td>)}</tr>)}</tbody></table>{!descriptive.length&&<p>No numeric columns.</p>}</div>}<h3>Categorical descriptive statistics</h3><p className="tiny-muted">Search all distinct non-missing values in any field. Counts are computed on the entire dataset, not the preview. Numeric codes can be explored as categories too.</p><form className="bd-category-form" onSubmit={e=>{e.preventDefault();loadCategories(1,search)}}><label>Column<select value={category} disabled={!!busy} onChange={e=>{setCategory(e.target.value);setFrequencies(null);setSearch('');setAppliedSearch('')}}>{dataset.columns.map(c=><option key={c.name} value={c.name}>{c.name}</option>)}</select></label><label>Search values<input type="search" placeholder="All values" maxLength={500} value={search} disabled={!!busy} onChange={e=>setSearch(e.target.value)}/></label><button className="primary" type="submit" disabled={!!busy||!category}>Find categories</button></form>{frequencies&&<><p className="tiny-muted">{fmt(frequencies.total)} matching distinct values{appliedSearch?` · Search: ${appliedSearch}`:''} · 50 per page</p><div className="bd-scroll"><table><thead><tr><th>Category</th><th>Frequency</th><th>Share of all records</th></tr></thead><tbody>{frequencies.values.map((v,i)=><tr key={i}><td>{v.value||'(empty text)'}{v.truncated?'… (display shortened)':''}</td><td>{fmt(v.count)}</td><td>{dataset.rows?fmt(v.count/dataset.rows*100):'0'}%</td></tr>)}</tbody></table></div><Pager page={frequencies.page} pages={frequencies.pages} disabled={!!busy} onChange={n=>loadCategories(n)}/></>}</>}
      {(tab==='quality'||tab==='duplicates'||tab==='transform')&&<div className="bd-clean"><h3>{tab==='transform'?'Text transformations':'Find & fix'}</h3>{tab!=='transform'&&<div className="bd-issue-grid">{([{key:'missing',title:'Missing Values',desc:'Remove or replace SQL NULL'},{key:'duplicates',title:'Duplicate Rows',desc:'Review extra identical records'},{key:'trim',title:'Inconsistent Text',desc:'Review leading/trailing spaces'},{key:'outliers',title:'Unusual Values',desc:'Review IQR outliers'}] as {key:Treatment;title:string;desc:string}[]).map(c=><button type="button" key={c.key} disabled={!!busy} className={action===c.key||(c.key==='missing'&&action==='fill')?'bd-issue selected':'bd-issue'} onClick={()=>{setAction(c.key);setReview(null);setReplacement('')}}><strong>{c.title}</strong><small>{c.desc}</small></button>)}</div>}<p className="tiny-muted">Scan the entire disk dataset, review a maximum of 10 affected records, then apply a treatment to the working copy. Your source file is unchanged. Treatments cannot be undone; export a checkpoint in History & preview first if needed. Advanced Smart Validation and custom rules are not yet migrated to DuckDB.</p>
        <div className="bd-category-form"><label>Treatment<select value={action} disabled={!!busy} onChange={e=>{setAction(e.target.value as Treatment);setReview(null)}}>{tab==='transform'?<><option value="trim">Trim spaces</option><option value="uppercase">Uppercase</option><option value="lowercase">Lowercase</option></>:<><option value="missing">Missing values — remove records</option><option value="fill">Missing values — fill constant</option><option value="trim">Text — trim spaces</option><option value="duplicates">Exact duplicate rows — remove extras</option><option value="outliers">Unusual values — IQR review</option></>}</select></label>{action!=='duplicates'&&<label>Column<select value={selectedTreatmentColumn} disabled={!!busy||!treatmentColumns.length} onChange={e=>{setCleanColumn(e.target.value);setReview(null)}}>{!treatmentColumns.length&&<option value="">No compatible columns</option>}{treatmentColumns.map(c=><option key={c.name} value={c.name}>{c.name} ({c.type})</option>)}</select></label>}{action==='fill'&&<label>Replacement<input value={replacement} maxLength={500} disabled={!!busy} onChange={e=>{setReplacement(e.target.value);setReview(null)}}/></label>}<button type="button" className="primary" disabled={!!busy||(action!=='duplicates'&&!selectedTreatmentColumn)} onClick={previewTreatment}>Preview affected records</button></div>
        {action==='outliers'&&<details><summary>What is IQR?</summary><p className="tiny-muted">IQR = Q3 − Q1 (middle 50% of numeric values). The fences are Q1 − 1.5 × IQR and Q3 + 1.5 × IQR. Approximate quartiles are used here; flagged observations are not automatically errors.</p></details>}
        {review&&<div className="bd-review"><strong>{fmt(review.affected)} affected records</strong><p>{review.note}</p>{action==='outliers'&&<div className="bd-metrics">{([['Q1',review.q1],['Q3',review.q3],['IQR',review.iqr],['Lower fence',review.lower],['Upper fence',review.upper]] as [string,number|undefined][]).map(([label,v])=><div key={label}><span>{label}</span><strong>{fmt(v)}</strong></div>)}</div>}{review.examples.length>0&&<div className="bd-scroll"><table><thead><tr>{dataset.columns.map(c=><th key={c.name}>{c.name}</th>)}</tr></thead><tbody>{review.examples.map((r,i)=><tr key={i}>{dataset.columns.map(c=><td key={c.name}>{r[c.name]??'NA'}</td>)}</tr>)}</tbody></table></div>}{review.can_apply&&<button type="button" className="primary" disabled={!!busy||review.affected===0} onClick={applyTreatment}>Apply treatment</button>}</div>}
      </div>}
      {tab==='history'&&<><h3>Preparation history</h3><p className="tiny-muted">Disk changes are logged for this session. Undo/redo is not available yet.</p>{dataset.history.length?<div className="bd-scroll"><table><thead><tr>{['Action','Column','Affected','Before','After','Time'].map(h=><th key={h}>{h}</th>)}</tr></thead><tbody>{dataset.history.map((h,i)=><tr key={i}><td>{h.action}</td><td>{h.column||'All'}</td><td>{fmt(h.affected)}</td><td>{fmt(h.rows_before)}</td><td>{fmt(h.rows_after)}</td><td>{h.at}</td></tr>)}</tbody></table></div>:<p>No changes yet.</p>}</>}
      {tab==='statistical'&&<div className="bd-clean"><h3>Full-dataset Pearson correlation</h3><p className="tiny-muted">Calculated by DuckDB on all finite paired values. No sampling, p-value or causal inference. Use R methods below for inference where eligible.</p><div className="bd-category-form"><label>First variable<select value={x} disabled={!!busy} onChange={e=>{setX(e.target.value);setPearson(null)}}>{numeric.map(c=><option key={c.name}>{c.name}</option>)}</select></label><label>Second variable<select value={y} disabled={!!busy} onChange={e=>{setY(e.target.value);setPearson(null)}}>{numeric.map(c=><option key={c.name}>{c.name}</option>)}</select></label><button type="button" className="primary" disabled={!!busy||!x||!y||x===y} onClick={calculatePearson}>Calculate Pearson r</button></div>{pearson&&<div className="bd-metrics"><div><span>Valid pairs</span><strong>{fmt(pearson.n)}</strong></div><div><span>Pearson r</span><strong>{fmt(pearson.r)}</strong></div></div>}</div>}
      {(tab==='statistical'||tab==='dashboard')&&<div className="bd-clean"><h3>{tab==='statistical'?'Advanced statistical methods':'Dashboard Builder'}</h3><p className="tiny-muted">Existing R tools are available when the entire current disk dataset fits the conservative R limits. No silent sampling or row truncation.</p>{!access?<button className="primary" disabled={!!busy} onClick={checkR}>Check availability</button>:<p className={access.eligible?'bd-notice':'bd-note'}>{access.reason}</p>}{refFile&&tab==='statistical'&&<StatisticalStudio key={`${dataset.id}:${dataset.revision}`} file={refFile} sheet="Data" rowCount={dataset.rows} columns={rColumns}/>}{refFile&&tab==='dashboard'&&<DashboardBuilder key={`${dataset.id}:${dataset.revision}`} file={refFile} sheet="Data" columns={rColumns.map(c=>c.name)} columnTypes={Object.fromEntries(rColumns.map(c=>[c.name,c.type]))} totalRows={dataset.rows}/>}</div>}
      {tab==='history'&&<div className="bd-export"><div><strong>Export current dataset</strong><p className="tiny-muted">Write the full working copy to Output/bigdata on this computer. Exports remain after removing the imported dataset.</p></div><div className="bd-tabs"><button type="button" className="secondary" disabled={!!busy} onClick={()=>exportData('csv')}>Export CSV</button><button type="button" className="secondary" disabled={!!busy} onClick={()=>exportData('parquet')}>Export Parquet</button></div>{exportPath&&<input aria-label="Export file path" readOnly value={exportPath} onFocus={e=>e.target.select()}/>}</div>}
    </>}
    <p className="tiny-muted">Local cache: Data/bigdata. Remove the dataset from Import data when finished. Restarting the R server ends the session; leftover caches can be deleted manually after stopping the server.</p>
  </section>
}
