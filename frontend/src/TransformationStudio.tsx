import {referenceBytes} from './datasetStorage'
import {useEffect,useMemo,useState} from 'react'
import './TransformationStudio.css'
export type TransformOptions={operation:string;column:string;target:string;otherColumn:string;operator:string;value:string;key:string;aggregation:string}
export type TransformRequest={kind:'transform';options:TransformOptions;other?:File;otherSheet:string}
export type TransformPlan={status:string;label:string;affected:number;unit:string;rows_before:number;rows_after:number;columns_before:number;columns_after:number;changes:{row:number;before:string;after:string}[];sample:Record<string,unknown>[];workbook?:string}
async function b64(file:File,signal?:AbortSignal){const a=await referenceBytes(file,signal);let binary='';for(let i=0;i<a.length;i+=8192)binary+=String.fromCharCode(...a.subarray(i,i+8192));return btoa(binary)}
export async function requestTransformation(file:File,sheet:string,request:TransformRequest,stage:'preview'|'apply',signal?:AbortSignal):Promise<TransformPlan>{
  const payload={workbook:await b64(file,signal),sheet,stage,options:request.options,otherWorkbook:request.other?await b64(request.other,signal):undefined,otherSheet:request.otherSheet}
  const response=await fetch('/api/excel/transform',{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:JSON.stringify(payload),signal})
  const json=await response.json()
  if(!response.ok||json.status!=='ok')throw new Error(json.error||'Transformation failed.')
  if(!Number.isInteger(json.rows_after)||!Number.isInteger(json.columns_after))throw new Error('Invalid server response.')
  return {...json,sample:Array.isArray(json.sample)?json.sample:json.sample?[json.sample]:[],changes:Array.isArray(json.changes)?json.changes:json.changes?[json.changes]:[]}
}
const ops=[
  {value:'rename',label:'Rename column',group:'Columns'}, {value:'duplicate_column',label:'Duplicate column',group:'Columns'}, {value:'remove_column',label:'Remove column',group:'Columns'},
  {value:'convert',label:'Change data type',group:'Columns'}, {value:'calculate',label:'Calculated numeric column',group:'Columns'},
  {value:'conditional',label:'Conditional column',group:'Columns'},
  {value:'auto_number',label:'Automatic row numbering',group:'Generate'},
  {value:'group_number',label:'Row numbering within groups',group:'Generate'},
  {value:'numeric_function',label:'Mathematical & statistical function',group:'Generate'},
  {value:'unit_conversion',label:'Measurement unit conversion',group:'Generate'},
  {value:'custom_bins',label:'Create numeric categories (bins)',group:'Generate'},
  {value:'text_function',label:'Text cleaning & formatting',group:'Text & Date'},
  {value:'date_extract',label:'Extract date component',group:'Text & Date'},
  {value:'filter',label:'Filter rows',group:'Rows'},
  {value:'sort',label:'Sort rows',group:'Rows'}, {value:'aggregate',label:'Group & aggregate',group:'Rows'},
  {value:'pivot_longer',label:'Unpivot to long format',group:'Reshape'}, {value:'pivot_wider',label:'Pivot to wide format',group:'Reshape'},
  {value:'append',label:'Append second file',group:'Combine'}, {value:'join',label:'Left join second file',group:'Combine'}
]
const compares=[{value:'eq',label:'Equals'},{value:'ne',label:'Not equal'},{value:'gt',label:'Greater than'},{value:'ge',label:'Greater or equal'},{value:'lt',label:'Less than'},{value:'le',label:'Less or equal'},{value:'contains',label:'Contains text'},{value:'missing',label:'Is missing'},{value:'not_missing',label:'Is not missing'}]

type Help = {what:string;example:string;tip:string}
const help:Record<string,Help>={
  auto_number:{what:'Add a stable row number based on the current working row order.',example:'row_id: 1, 2, 3, 4…',tip:'Sort first if you need a particular order. The identifier is not a permanent key if you reorder or filter later.'},
  group_number:{what:'Restart sequential numbering for each value of the selected group.',example:'Within state, numbers 1, 2, 3…',tip:'The original row order is preserved. Missing group values are treated as one group.'},
  unit_conversion:{what:'Convert between fixed, compatible measurement units.',example:'Distance 3.5 km → 3,500 m',tip:'Unit conversions are fixed mathematical factors, not currency or inflation conversions.'},
  numeric_function:{what:'Generate a mathematical, standardized, ranked or time-ordered numeric column.',example:'ln(income), Z-score(income), lag(income) or cumulative income',tip:'Lag and rolling operations follow the current row order. Sort rows and confirm time/group structure first. Logarithms require strictly positive values.'},
  text_function:{what:'Create a cleaned or formatted text column.',example:'  SELANGOR  → Selangor, or replace specific characters',tip:'Replacement uses OLD|||NEW; the search is literal, not a regular expression.'},
  date_extract:{what:'Extract a component from a YYYY-MM-DD or Date column.',example:'2025-11-22 → year 2025',tip:'Date extraction rejects unrecognized formats instead of silently guessing.'},
  custom_bins:{what:'Group a numerical variable using custom boundaries.',example:'Income cut points 3000,6000 produce three bins',tip:'Use ascending numeric cut points separated by commas. Left-inclusive intervals are used.'},
  rename:{what:'Change a column heading, not the values inside it.',example:'age → respondent_age',tip:'Enter a name that does not already exist.'},
  remove_column:{what:'Remove a column from your working dataset.',example:'Remove age_copy if it duplicates age.',tip:'Check the dataset preview first. Removing a column can affect later transformations.'},
  duplicate_column:{what:'Create an exact copy of a column in the working dataset.',example:'year → year_group, then convert the copy to Categorical.',tip:'Choose a new, unused column name. Missing values and original column are preserved.'},
  convert:{what:'Change how values are stored (numeric, text, categorical, date or logical).',example:'Convert a copy of year to Categorical: 2022 → Year 2022.',tip:'Categorical years receive explicit text labels to preserve their role through Excel. Actual dates keep their date labels. Invalid conversions are rejected.'},
  calculate:{what:'Create a new numeric column using another column or a fixed number.',example:'income ÷ household_size → income_per_person',tip:'Choose the first numeric column, an operation, then the second numeric column or fixed value.'},
  conditional:{what:'Create a new column containing one value when a condition is true, and another when false.',example:'If age ≥ 18, write Adult; otherwise write Minor.',tip:'Choose the column to check, the comparison, the value, and what to write for true/false.'},
  filter:{what:'Keep only rows that meet a condition.',example:'Keep rows where state equals Selangor.',tip:'Rows that do not match are excluded from the working dataset.'},
  sort:{what:'Reorder rows without changing the values.',example:'Sort income from highest to lowest.',tip:'Choose the column and Ascending or Descending.'},
  aggregate:{what:'Combine rows into one summary per group.',example:'Group by state, then calculate mean income.',tip:'Choose a group column, a numeric column (except for Count), and a summary method.'},
  pivot_longer:{what:'Convert several columns into two columns named variable and value.',example:'id | income_2024 | income_2025 → id | variable | value (two rows per id).',tip:'Choose the identifier column to KEEP. All other columns become variable/value rows; they must share a compatible type.'},
  pivot_wider:{what:'Turn category values from one column into separate new columns.',example:'id | year | income → id | 2024 | 2025',tip:'Choose an identifier, a category column for new headings, and a value column for cell values.'},
  append:{what:'Add the rows of another dataset underneath this one.',example:'Append 2025 survey rows underneath 2024 rows.',tip:'Both datasets must have the same column names and compatible types.'},
  join:{what:'Add columns from another dataset using matching identifiers.',example:'Join income data to population data by state_code.',tip:'Keys must be unique and nonmissing in both files. The left join keeps the current dataset rows.'},
}
const empty:TransformOptions={operation:'rename',column:'',target:'',otherColumn:'',operator:'eq',value:'',key:'',aggregation:'sum'}
const defaultsFor=(operation:string):TransformOptions=>({...empty,operation,
  operator:operation==='calculate'?'add':operation==='sort'?'asc':operation==='numeric_function'?'ln':operation==='text_function'?'trim':operation==='date_extract'?'year':'eq',
  value:operation==='numeric_function'?'1':''})
export default function TransformationStudio({file,sheet,columns,busy,onApply}:{file:File;sheet:string;columns:{name:string;type:string}[];busy:boolean;onApply:(r:TransformRequest)=>Promise<void>}){
 const [options,setOptions]=useState<TransformOptions>(empty)
 const [other,setOther]=useState<File|undefined>()
 const [otherSheet,setOtherSheet]=useState('Data')
 const [plan,setPlan]=useState<TransformPlan|null>(null)
 const [error,setError]=useState('')
 const [running,setRunning]=useState(false)
 const [mode,setMode]=useState('Columns')
 const [yes,setYes]=useState('Yes');const [no,setNo]=useState('No')
 const names=useMemo(()=>columns.map(c=>c.name),[columns])
 const selected=names.includes(options.column)?options.column:names[0]??''
 const set=(patch:Partial<TransformOptions>)=>{setOptions(v=>({...v,...patch}));setPlan(null);setError('')}
 useEffect(()=>{setPlan(null);setError('')},[file,sheet])
 const operation=options.operation
 const needsSecondary=['append','join'].includes(operation)
 const needsColumn=!['append','auto_number'].includes(operation)
 const needsTarget=['rename','duplicate_column','calculate','conditional','auto_number','group_number','unit_conversion','numeric_function','text_function','date_extract','custom_bins'].includes(operation)
 const second=['calculate','aggregate','pivot_wider'].includes(operation)
 const compare=operation==='filter'||operation==='conditional'
 const needsOperator=compare||['sort','calculate','numeric_function','text_function','date_extract'].includes(operation)
 const needsValue=(compare&&!['missing','not_missing'].includes(options.operator))||
 (operation==='calculate'&&!['log','sqrt','abs','round'].includes(options.operator)&&!options.otherColumn)||
 operation==='convert'||operation==='unit_conversion'||operation==='custom_bins'||
 (operation==='numeric_function'&&['lag','lead','rolling_mean','pct_change','round'].includes(options.operator))||
 (operation==='text_function'&&['replace','prefix','suffix'].includes(options.operator))
 const request:TransformRequest={kind:'transform',options:{...options,column:selected, value:operation==='conditional'?`${options.value}|||${yes}|||${no}`:options.value},other,otherSheet}
 async function preview(){setRunning(true);setError('');setPlan(null);try{setPlan(await requestTransformation(file,sheet,request,'preview'))}catch(e){setError(e instanceof Error?e.message:'Preview failed.')}finally{setRunning(false)}}
 async function apply(){if(!plan||!window.confirm(`Apply transformation: ${plan.label}?\n\n${plan.rows_before} → ${plan.rows_after} rows; ${plan.columns_before} → ${plan.columns_after} columns.\n\nThe original uploaded file will remain unchanged.`))return;setRunning(true);setError('');try{await onApply(request);setPlan(null)}catch(e){setError(e instanceof Error?e.message:'Could not apply transformation.')}finally{setRunning(false)}}
 return <section className="transform-studio">
 <header><div><p className="transform-kicker">DATA TRANSFORMATION</p><h2>Prepare data for analysis</h2><p>Choose a task, follow the short instructions, preview the result, then apply.</p></div><span>{sheet} · {names.length} columns</span></header>
 <nav className="transform-nav" aria-label="Transformation categories">{['Columns','Generate','Text & Date','Rows','Reshape','Combine'].map(g=><button type="button" key={g} className={g===mode?'active':''} onClick={()=>{setMode(g);set(defaultsFor(ops.find(o=>o.group===g)?.value??'rename'))}}>{g}</button>)}</nav>
 <aside className="transform-guide" aria-live="polite"><div><span className="transform-guide-label">WHAT THIS DOES</span><p>{help[operation].what}</p></div><details><summary>See a simple example</summary><p><strong>Example:</strong> {help[operation].example}</p><p><strong>Tip:</strong> {help[operation].tip}</p></details></aside>
 <div className="transform-fields">
 <label>What would you like to do?<select value={operation} onChange={e=>set(defaultsFor(e.target.value))}>{ops.filter(o=>o.group===mode).map(o=><option key={o.value} value={o.value}>{o.label}</option>)}</select></label>
 {needsColumn&&<label>{operation==='group_number'?'Number rows within groups of':operation==='pivot_wider'?'1. Identifier (stays as rows)':operation==='pivot_longer'?'1. Column to keep as identifier':operation==='aggregate'?'Group rows by':operation==='conditional'?'Check values in':operation==='join'?'Matching key in current data':'Choose column'}<select value={selected} onChange={e=>set({column:e.target.value})}>{names.map(n=><option key={n}>{n}</option>)}</select></label>}
 {needsTarget&&<label>{operation==='rename'?'Rename to': 'Name of new column'}<input value={options.target} onChange={e=>set({target:e.target.value})} placeholder="e.g. income_per_person"/></label>}
 {second&&<label>{operation==='pivot_wider'?'2. Column whose values become headings':operation==='aggregate'?'Numbers to summarize (except Count)':'Second numeric column (optional)'}<select value={options.otherColumn} onChange={e=>set({otherColumn:e.target.value})}><option value="">{operation==='calculate'?'Use a constant instead':'Select column'}</option>{names.filter(n=>n!==selected).map(n=><option key={n}>{n}</option>)}</select></label>}
 {operation==='pivot_wider'&&<label>3. Column containing the cell values<select value={options.key} onChange={e=>set({key:e.target.value})}><option value="">Select value column</option>{names.filter(n=>n!==selected&&n!==options.otherColumn).map(n=><option key={n}>{n}</option>)}</select></label>}
 {operation==='join'&&<label>Key in second file<input value={options.key} onChange={e=>set({key:e.target.value})} placeholder="Exact key column name in second file"/></label>}
 {operation==='aggregate'&&<label>Summary<select value={options.aggregation} onChange={e=>set({aggregation:e.target.value})}>{['count','sum','mean','median','min','max'].map(a=><option key={a} value={a}>{a}</option>)}</select></label>}
 {needsOperator&&<label>{operation==='sort'?'Sort direction':operation==='calculate'?'Calculate using':operation==='numeric_function'?'Choose numeric function':operation==='text_function'?'Choose text operation':operation==='date_extract'?'Extract':'Condition'}<select value={options.operator} onChange={e=>set({operator:e.target.value,value:['lag','lead','rolling_mean','pct_change','round'].includes(e.target.value)?'1':''})}>{operation==='numeric_function'?[{value:'ln',label:'Natural log (ln)'},{value:'log10',label:'Log base 10'},{value:'square',label:'Square'},{value:'sqrt',label:'Square root'},{value:'abs',label:'Absolute value'},{value:'zscore',label:'Z-score standardization'},{value:'minmax',label:'Min-max scaling (0–1)'},{value:'rank',label:'Rank (average for ties)'},{value:'lag',label:'Lag (previous rows)'},{value:'lead',label:'Lead (following rows)'},{value:'cumulative_sum',label:'Cumulative sum'},{value:'rolling_mean',label:'Rolling mean'},{value:'pct_change',label:'Percentage change from lag'},{value:'round',label:'Round decimals'}].map(o=><option key={o.value} value={o.value}>{o.label}</option>):
 operation==='text_function'?[{value:'trim',label:'Trim & remove extra spaces'},{value:'upper',label:'UPPERCASE'},{value:'lower',label:'lowercase'},{value:'title',label:'Title Case'},{value:'replace',label:'Replace literal text'},{value:'prefix',label:'Add prefix'},{value:'suffix',label:'Add suffix'}].map(o=><option key={o.value} value={o.value}>{o.label}</option>):
 operation==='date_extract'?[{value:'year',label:'Year'},{value:'month',label:'Month'},{value:'day',label:'Day'},{value:'weekday',label:'Weekday name'}].map(o=><option key={o.value} value={o.value}>{o.label}</option>):
 operation==='sort'?[{value:'asc',label:'Ascending'},{value:'desc',label:'Descending'}].map(o=><option key={o.value} value={o.value}>{o.label}</option>):operation==='calculate'?[{value:'add',label:'Add (+)'},{value:'subtract',label:'Subtract (−)'},{value:'multiply',label:'Multiply (×)'},{value:'divide',label:'Divide (÷)'},{value:'log',label:'Natural log'},{value:'sqrt',label:'Square root'},{value:'abs',label:'Absolute value'},{value:'round',label:'Round to 3 decimals'}].map(o=><option key={o.value} value={o.value}>{o.label}</option>):compares.map(o=><option key={o.value} value={o.value}>{o.label}</option>)}</select></label>}
 {needsValue&&<label>{operation==='convert'?'Convert values to':operation==='calculate'?'Fixed number to use':operation==='unit_conversion'?'Convert units':operation==='custom_bins'?'Comma-separated cut points':operation==='numeric_function'?'Number of periods / decimals':operation==='text_function'?'Text (for Replace use OLD|||NEW)':'Value to compare against'}{operation==='unit_conversion'?<select value={options.value} onChange={e=>set({value:e.target.value})}><option value="">Select conversion</option>{['km_to_m','m_to_km','cm_to_m','m_to_cm','kg_to_g','g_to_kg','lb_to_kg','kg_to_lb','litre_to_ml','ml_to_litre','mile_to_km','km_to_mile'].map(v=><option key={v} value={v}>{v.replace('_to_',' → ')}</option>)}</select>:operation==='convert'?<select value={options.value} onChange={e=>set({value:e.target.value})}><option value="">Select type</option>{['numeric','text','categorical','date','logical'].map(t=><option key={t} value={t}>{t.charAt(0).toUpperCase()+t.slice(1)}</option>)}</select>:<input value={options.value} onChange={e=>set({value:e.target.value})} placeholder={operation==='calculate'?'e.g. 100':operation==='custom_bins'?'e.g. 3000,6000':operation==='text_function'?'e.g. old|||new':'Enter value'}/>}</label>}
 {operation==='conditional'&&<><label>Write when condition is true<input value={yes} onChange={e=>{setYes(e.target.value);setPlan(null)}}/></label><label>Write when condition is false<input value={no} onChange={e=>{setNo(e.target.value);setPlan(null)}}/></label></>}
 {needsSecondary&&<><label>Second dataset (.xlsx, .xls, .xlsm, .csv, .tsv, .parquet)<input type="file" accept=".xlsx,.xls,.xlsm,.csv,.tsv,.parquet" onChange={e=>{const f=e.target.files?.[0];if(f&&f.size>50*1024**3){setError('Second dataset must be at most 50 GiB.');setOther(undefined)}else{setOther(f);setError('')}setPlan(null)}}/></label><label>Second worksheet<input value={otherSheet} onChange={e=>{setOtherSheet(e.target.value);setPlan(null)}} placeholder="Data for CSV/TSV"/></label></>}
 </div>
 <p className="transform-explain">The original uploaded file is preserved. Changes affect the current working worksheet and can be reviewed in Preparation history.</p>
 <div className="transform-actions"><button type="button" className="secondary" disabled={busy||running||(!other&&needsSecondary)} onClick={()=>void preview()}>{running?'Processing…':'1. Preview result'}</button><button type="button" className="primary" disabled={!plan||busy||running} onClick={()=>void apply()}>2. Apply this change</button></div>
 {error&&<p className="transform-error" role="alert">{error}</p>}
 {plan&&<section className="transform-preview"><h3>{plan.label}</h3><div className="transform-metrics"><div><small>Rows</small><strong>{plan.rows_before.toLocaleString()} → {plan.rows_after.toLocaleString()}</strong></div><div><small>Columns</small><strong>{plan.columns_before} → {plan.columns_after}</strong></div></div><h4>Preview of transformed data</h4><div className="table-scroll"><table><thead><tr>{Object.keys(plan.sample[0]??{}).map(k=><th key={k}>{k}</th>)}</tr></thead><tbody>{plan.sample.map((r,i)=><tr key={i}>{Object.keys(plan.sample[0]??{}).map(k=><td key={k}>{r[k]===null?'—':String(r[k]??'—')}</td>)}</tr>)}</tbody></table></div><p className="transform-explain">Showing up to 8 records. All rows and columns are affected when you apply this operation.</p></section>}
 </section>
}
