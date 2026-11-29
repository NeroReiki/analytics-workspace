import {studioFetch as fetch} from './datasetStorage'
import {useEffect,useMemo,useRef,useState, type MouseEvent} from 'react'
import {createPortal} from 'react-dom'
import {requestCleaning, type CleanRequest} from './CleaningStudio'
import type {ReviewDecision} from './QualityCentre'
import CleaningCharts,{type PlotData} from './CleaningCharts'
import {allReviewDecision,allReviewKey,rowReviewKey,rowIsReviewed,reviewedCount} from './CleaningReview'

export type IssueKind='missing'|'duplicates'|'smart'|'inconsistency'|'outliers'|'redundancy'|'custom'
export type CustomRule={id:string;column:string;op:string;value:string;label:string}
type Col={name:string;type:string}
type Variable={column:string;count:number;groups?:number}
type TextGroup={id:number;count:number;variations?:number;standard?:string;first_row?:number;last_row?:number}
type GroupChoice={method:string;value:string}
type ColumnIssue={column:string;kind:string;peer:string;nonmissing:number}
type Smart={id:string;column:string;label:string;detail:string;count:number}
type Row={row:number;values:string[]}
type Suggestion={key:string;value:number|string;usable:boolean}
type Stats={type:string;whole:boolean;reference_count:number;suggestions:Suggestion[]}
type Response={status:string;total:number;page:number;pages:number;columns:string[];rows:Row[];value_options?:{key:string;label:string;count:number}[];plot?:PlotData;stats?:Stats;standard?:string;pair?:{left:string;right:string;exact:boolean}}
type Preview={label:string;affected:number;unit?:string;rows_before:number;rows_after:number;columns_before?:number;columns_after?:number;changes:{row:number;before:string;after:string}[];preview_limit:number}
const array=<T,>(v:T[]|T|null|undefined):T[]=>v==null?[]:Array.isArray(v)?v:[v]
const nice=(n:number)=>n.toLocaleString('en-MY')
const types:{key:IssueKind;label:string;desc:string}[]=[
 {key:'missing',label:'Missing Values',desc:'Review empty cells and choose how to treat them.'},
 {key:'duplicates',label:'Duplicate Rows',desc:'Compare identical records and decide which copies to keep.'},
 {key:'smart',label:'Smart Validation',desc:'Inspect values that may have invalid formats or types.'},
 {key:'inconsistency',label:'Inconsistent Text',desc:'Standardize text groups separately without merging different categories.'},
 {key:'outliers',label:'Unusual Values (Outliers)',desc:'Outliers may be legitimate observations; verify before correcting.'},
 {key:'redundancy',label:'Column Issues',desc:'Review potentially empty, constant or duplicate columns.'},
 {key:'custom',label:'Custom Rules',desc:'Define checks and review the records that match them.'}
]
async function fetchUI(file:File,sheet:string,params:Record<string,string>,signal?:AbortSignal){
 const query=new URLSearchParams({sheet,...params})
 const r=await fetch(`/api/excel/clean/ui?${query}`,{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:file,signal})
 const d=await r.json()
 if(!r.ok||d.status!=='ok')throw Error(d.error||'Unable to load cleaning details.')
 return d
}
type FilterOption={key:string;label:string;count:number}
type ColumnFilters=Record<string,string[]>
function HeaderFilter({name,active,onApply,file,sheet,kind,column,group,filters,rule}:{name:string;active:string[];onApply:(values:string[])=>void;file:File;sheet:string;kind:IssueKind;column:string;group:string;filters:ColumnFilters;rule?:CustomRule}){
 const [open,setOpen]=useState(false)
 const [position,setPosition]=useState({top:80,left:40})
 const [options,setOptions]=useState<FilterOption[]>([])
 const [draft,setDraft]=useState<string[]>([])
 const [search,setSearch]=useState('')
 const [loading,setLoading]=useState(false)
 const [problem,setProblem]=useState('')
 const [truncated,setTruncated]=useState(false)
 const load=async(term:string)=>{
  setLoading(true);setProblem('')
  try{
   const result=await fetchUI(file,sheet,{view:'filter_options',kind,column,group,filter_column:name,column_filters:JSON.stringify(filters),filter_search:term,rule_op:rule?.op??'',rule_value:rule?.value??''})
   setOptions(array<FilterOption>(result.options));setTruncated(Boolean(result.truncated))
  }catch(e){setProblem(e instanceof Error?e.message:String(e))}finally{setLoading(false)}
 }
 const show=(e:MouseEvent<HTMLButtonElement>)=>{
  if(open){setOpen(false);return}
  const r=e.currentTarget.getBoundingClientRect()
  setPosition({top:Math.max(8,Math.min(window.innerHeight-365,r.bottom+6)),left:Math.max(8,Math.min(window.innerWidth-294,r.left))})
  setDraft(active);setSearch('');setOpen(true);void load('')
 }
 useEffect(()=>{if(!open)return;const close=(e:KeyboardEvent)=>{if(e.key==='Escape')setOpen(false)};window.addEventListener('keydown',close);return()=>window.removeEventListener('keydown',close)},[open])
 const toggle=(key:string,checked:boolean)=>setDraft(old=>checked?[...new Set([...old,key])]:old.filter(k=>k!==key))
 return <><button type="button" className={'ssv-header-filter'+(active.length?' active':'')} onClick={show} title={'Filter '+name} aria-label={'Filter '+name} aria-expanded={open}>▾{active.length?' •':''}</button>
  {open&&createPortal(<><div className="ssv-filter-backdrop" onClick={()=>setOpen(false)}/><div className="ssv-filter-menu" style={{top:position.top,left:position.left}} role="dialog" aria-label={'Filter values in '+name}>
   <div className="ssv-filter-heading"><strong>{name}</strong><button className="ssv-filter-close" type="button" onClick={()=>setOpen(false)} aria-label="Close filter">×</button></div>
   <div className="ssv-filter-search"><input type="search" placeholder="Find values..." value={search} onChange={e=>setSearch(e.target.value)} onKeyDown={e=>{if(e.key==='Enter'){e.preventDefault();void load(search)}}}/><button type="button" onClick={()=>void load(search)}>Find</button></div>
   <div className="ssv-filter-options">{loading?<small>Loading values…</small>:options.map(v=><label key={v.key}><input type="checkbox" checked={draft.includes(v.key)} onChange={e=>toggle(v.key,e.target.checked)}/><span title={v.label}>{v.label}</span><small>{nice(v.count)}</small></label>)}{!loading&&!options.length&&<small>No values match.</small>}</div>
   {truncated&&<small className="ssv-filter-notice">Showing first 100 values. Use Find for additional values.</small>}
   <div className="ssv-filter-actions"><button type="button" onClick={()=>{onApply([]);setOpen(false)}}>Clear</button><button type="button" className="ssv-filter-apply" onClick={()=>{onApply(draft);setOpen(false)}}>Apply</button></div>
   {problem&&<small className="ssv-filter-notice">{problem}</small>}
  </div></>,document.body)}
 </>
}
function TreatmentPreview({plan,source,proposed}:{plan:Preview|null;source:string;proposed:string}){
 if(!plan)return null
 return <div className="ssv-preview" aria-live="polite"><strong>Before → After</strong><p>{nice(plan.affected)} {plan.unit??'cells'} affected · {nice(plan.rows_before)} → {nice(plan.rows_after)} records{plan.columns_before!==undefined?` · ${plan.columns_before} → ${plan.columns_after} columns`:''}</p>
  {plan.changes.length>0?<div className="ssv-table-scroll"><table><thead><tr><th>Row</th><th>Before</th><th>After</th></tr></thead><tbody>{plan.changes.map((c,i)=><tr key={`${c.row}:${i}`}><td>{c.row||'—'}</td><td>{c.before}</td><td>{c.after}</td></tr>)}</tbody></table></div>:<p>No values need changing.</p>}
  {plan.affected>plan.preview_limit&&<small>First {plan.preview_limit} changes shown. All {nice(plan.affected)} affected items will be changed.</small>}
  <span className="ssv-hint">{source} {proposed}</span>
 </div>
}
const scrollToPanel=(panel:HTMLDivElement|null)=>{
 if(!panel)return
 const reduced=window.matchMedia('(prefers-reduced-motion: reduce)').matches
 panel.scrollIntoView({behavior:reduced?'instant':'smooth',block:'start',inline:'nearest'})
 }
export default function CleaningFindFix({kind,file,sheet,columns,busy,rules,setRules,accepted,onAccept,onUnaccept,onApply}:{
 kind:IssueKind;file:File;sheet:string;columns:Col[];busy:boolean;rules:CustomRule[];setRules:(value:CustomRule[]|((prev:CustomRule[])=>CustomRule[]))=>void;accepted:ReviewDecision[];onAccept:(key:string,label:string)=>void;onUnaccept:(key:string)=>void;onApply:(request:CleanRequest)=>Promise<void>
}){
 const [vars,setVars]=useState<Variable[]>([])
 const [smart,setSmart]=useState<Smart[]>([])
 const [issues,setIssues]=useState<ColumnIssue[]>([])
 const [dupCount,setDupCount]=useState(0)
 const [column,setColumn]=useState('')
 const [group,setGroup]=useState('')
 const [groupOpen,setGroupOpen]=useState(false)
 const [groupPage,setGroupPage]=useState(1)
 const [groups,setGroups]=useState<TextGroup[]>([])
 const [totalGroups,setTotalGroups]=useState(0)
 const [groupPages,setGroupPages]=useState(1)
 const [allGroupsOpen,setAllGroupsOpen]=useState(false)
 const [allGroups,setAllGroups]=useState<TextGroup[]>([])
 const [allGroupsLoading,setAllGroupsLoading]=useState(false)
 const [allGroupsPage,setAllGroupsPage]=useState(1)
 const [groupChoices,setGroupChoices]=useState<Record<string,GroupChoice>>({})
 const [allGroupsPreview,setAllGroupsPreview]=useState<Preview|null>(null)
 const [allGroupsRequest,setAllGroupsRequest]=useState<CleanRequest|null>(null)
 const [allGroupsKeepPreview,setAllGroupsKeepPreview]=useState(false)

 const [page,setPage]=useState(1)
 const [focus,setFocus]=useState<number|null>(null)
 const [locateRequest,setLocateRequest]=useState(0)
 const locatedRowRef=useRef<HTMLTableRowElement>(null)
 const [columnFilters,setColumnFilters]=useState<ColumnFilters>({})
 const [recordPage,setRecordPage]=useState<Response|null>(null)
 const [selected,setSelected]=useState<number[]>([])
 const [editor,setEditor]=useState<'single'|'bulk'|null>(null)
 const [editRow,setEditRow]=useState<number|null>(null)
 const [scope,setScope]=useState<'selected'|'all'>('selected')
 const [treatment,setTreatment]=useState('keep')
 const [custom,setCustom]=useState('')
 const [dupKeep,setDupKeep]=useState<'first'|'last'|'manual'>('first')
 const [dupRecord,setDupRecord]=useState<number|null>(null)
 const [dupScope,setDupScope]=useState<'group'|'all'>('group')
 const [columnChoice,setColumnChoice]=useState<'both'|'left'|'right'>('both')
 const [columnSelected,setColumnSelected]=useState<string[]>([])
 const [preview,setPreview]=useState<Preview|null>(null)
 const [previewRequest,setPreviewRequest]=useState<CleanRequest|null>(null)
 // Scroll only after the requested panel has rendered, not on every edit.
 const treatmentPanelRef=useRef<HTMLDivElement>(null)
 const previewPanelRef=useRef<HTMLDivElement>(null)
 const groupPanelRef=useRef<HTMLDivElement>(null)
 const groupPreviewRef=useRef<HTMLDivElement>(null)
 const groupKeepPreviewRef=useRef<HTMLDivElement>(null)
 const [editorScrollRequest,setEditorScrollRequest]=useState(0)
 useEffect(()=>{
  if(!editor||!editorScrollRequest)return
  const frame=requestAnimationFrame(()=>scrollToPanel(treatmentPanelRef.current))
  return()=>cancelAnimationFrame(frame)
 },[editor,editorScrollRequest])
 useEffect(()=>{
  if(!preview)return
  const frame=requestAnimationFrame(()=>scrollToPanel(previewPanelRef.current))
  return()=>cancelAnimationFrame(frame)
 },[preview])
 useEffect(()=>{
  if(!allGroupsOpen)return
  const frame=requestAnimationFrame(()=>scrollToPanel(groupPanelRef.current))
  return()=>cancelAnimationFrame(frame)
 },[allGroupsOpen])
 useEffect(()=>{
  if(!allGroupsPreview&&!allGroupsKeepPreview)return
  const frame=requestAnimationFrame(()=>scrollToPanel(allGroupsKeepPreview?groupKeepPreviewRef.current:groupPreviewRef.current))
  return()=>cancelAnimationFrame(frame)
 },[allGroupsPreview,allGroupsKeepPreview])
 const [working,setWorking]=useState(false)
 const [loading,setLoading]=useState(false)
 const [rowsLoading,setRowsLoading]=useState(false)
 const [error,setError]=useState('')
 const [formOpen,setFormOpen]=useState(false)
 const [newColumn,setNewColumn]=useState(columns[0]?.name??'')
 const [newOp,setNewOp]=useState('eq')
 const [newValue,setNewValue]=useState('')
 const [ruleId,setRuleId]=useState(rules[0]?.id??'')
 const activeRule=rules.find(r=>r.id===ruleId)
 const activeSmart=smart.find(s=>s.id===group&&s.column===column)
 const selectedGroup=groups.find(g=>String(g.id)===group)
 const targetIssue=issues.find(c=>c.column===column)
 const current=types.find(t=>t.key===kind)!
 const resetEditor=()=>{setEditor(null);setEditRow(null);setTreatment(kind==='outliers'||kind==='custom'||kind==='missing'?'keep':kind==='inconsistency'?'standard':'missing');setCustom('');setPreview(null);setPreviewRequest(null);setError('')}
 const resetRecords=()=>{setPage(1);setFocus(null);setRecordPage(null);setSelected([]);resetEditor()}
 const resetGroupBatch=()=>{setAllGroupsOpen(false);setAllGroups([]);setGroupChoices({});setAllGroupsPage(1);setAllGroupsPreview(null);setAllGroupsRequest(null);setAllGroupsKeepPreview(false)}
 // Load category summaries, not the entire set of individual findings.
 useEffect(()=>{
  const abort=new AbortController()
  setLoading(true);setError('');setVars([]);setSmart([]);setIssues([]);setGroups([]);setTotalGroups(0);setColumn('');setGroup('');setRecordPage(null);setColumnFilters({})
  fetchUI(file,sheet,{view:'variables',kind},abort.signal).then(d=>{
   if(abort.signal.aborted)return
   if(kind==='duplicates'){
    setDupCount(Number(d.total)||0);if(Number(d.total)>0){setGroup('1');setGroupPage(1)}
   }else if(kind==='redundancy'){
    const found=array<ColumnIssue>(d.columns);setIssues(found)
   }else if(kind==='smart'){
    const found=array<Smart>(d.rules).filter(x=>x.count>0);setSmart(found)
    if(found[0]){setColumn(found[0].column);setGroup(found[0].id)}
   }else if(kind!=='custom'){
    const found=array<Variable>(d.variables);setVars(found)
    if(found[0]){setColumn(found[0].column);if(kind==='inconsistency'&&found[0].groups)setGroup('1')}
   }
  }).catch(e=>{if(!abort.signal.aborted)setError(String(e.message||e))}).finally(()=>{if(!abort.signal.aborted)setLoading(false)})
  return()=>abort.abort()
 },[file,sheet,kind])
 // Only 20 group choices are returned per page, and the dropdown is scrollable.
 useEffect(()=>{
  if(!['duplicates','inconsistency'].includes(kind)||kind==='inconsistency'&&!column)return
  const abort=new AbortController()
  fetchUI(file,sheet,{view:'groups',kind,column,page:String(groupPage)},abort.signal).then(d=>{
   if(!abort.signal.aborted){setGroups(array<TextGroup>(d.groups));setTotalGroups(Number(d.total)||0);setGroupPages(Number(d.pages)||1)}
  }).catch(e=>{if(!abort.signal.aborted)setError(String(e.message||e))})
  return()=>abort.abort()
 },[file,sheet,kind,column,groupPage])
 // Read one 25-record page when a variable/group/rule has actually been chosen.
 useEffect(()=>{
  if(kind==='custom'&&!activeRule)return
  if(kind==='redundancy'&&!column)return
  if(kind==='duplicates'&&!group)return
  if(kind==='inconsistency'&&(!column||!group))return
  if(['missing','outliers','smart'].includes(kind)&&!column)return
  const abort=new AbortController()
  setRowsLoading(true);setRecordPage(null)
  fetchUI(file,sheet,{view:'records',kind,column:kind==='custom'?activeRule!.column:column,group,page:String(page),focus:focus===null?'':String(focus),rule_op:activeRule?.op??'',rule_value:activeRule?.value??'',column_filters:JSON.stringify(columnFilters)},abort.signal)
   .then(d=>{if(!abort.signal.aborted){setRecordPage({...d,rows:array<Row>(d.rows),columns:array<string>(d.columns)});setPage(Number(d.page)||1)}})
   .catch(e=>{if(!abort.signal.aborted)setError(String(e.message||e))})
   .finally(()=>{if(!abort.signal.aborted)setRowsLoading(false)})
  return()=>abort.abort()
 },[file,sheet,kind,column,group,page,focus,locateRequest,activeRule?.id,columnFilters])
 useEffect(()=>{
  if(focus===null||rowsLoading||!recordPage)return
  const frame=requestAnimationFrame(()=>{
   if(locatedRowRef.current){
    locatedRowRef.current.scrollIntoView({behavior:window.matchMedia('(prefers-reduced-motion: reduce)').matches?'auto':'smooth',block:'center',inline:'nearest'})
   }
  })
  return()=>cancelAnimationFrame(frame)
 },[focus,locateRequest,recordPage,rowsLoading])
 const recordRows=recordPage?.rows??[]
 const reviewGroup=kind==='custom'?activeRule?.id??'':group
 const allReviewed=allReviewDecision(accepted,kind,kind==='duplicates'?'':kind==='custom'?activeRule?.column??'':column,reviewGroup)
 const totalReviewed=reviewedCount(accepted,kind,kind==='custom'?activeRule?.column??'':column,reviewGroup)
 const remaining=Math.max(0,(recordPage?.total??0)-(kind==='duplicates'?1:0)-totalReviewed)
 const visibleIssues=issues.filter(i=>Object.entries(columnFilters).every(([name,values])=>{
  const v=name==='Column'?i.column:name==='Issue'?i.kind:name==='Matching column'?i.peer:''
  return values.includes('v:'+v)
 }))
 const allSelected=recordRows.length>0&&recordRows.every(r=>selected.includes(r.row))
 const suggestionList=useMemo(()=>array<Suggestion>(recordPage?.stats?.suggestions).filter(s=>['mean','median','mode'].includes(s.key)),[recordPage?.stats])
 const methodOptions=useMemo(()=>{
  if(kind==='inconsistency')return [{id:'standard',label:`Use suggested standard${recordPage?.standard?': '+recordPage.standard:''}`},{id:'trim',label:'Remove surrounding spaces'},{id:'upper',label:'Convert to UPPERCASE'},{id:'lower',label:'Convert to lowercase'},{id:'proper',label:'PROPER · Capitalize Each Word'},{id:'custom',label:'Enter a custom replacement'},{id:'keep',label:'Keep original · Mark reviewed'}]
  return [{id:'keep',label:'Keep original · Mark reviewed'},{id:'missing',label:'Mark as missing'},...suggestionList.map(s=>({id:s.key,label:`${s.key[0].toUpperCase()+s.key.slice(1)} — ${String(s.value)}${s.usable?'':' (reference only)'}`})),{id:'custom',label:'Enter a verified replacement'}]
 },[kind,recordPage?.standard,suggestionList])
 const suggestion=suggestionList.find(s=>s.key===treatment)
 const whole=recordPage?.stats?.whole===true
 const needsCustom=treatment==='custom'
 const customValid=custom.trim()!==''&&(recordPage?.stats?.type==='numeric'?(Number.isFinite(Number(custom))&&(!whole||Number.isInteger(Number(custom)))):true)
 const methodValid=!needsCustom||customValid
 const canPreviewTreatment=methodValid&&(!suggestion||suggestion.usable)&&!(Object.keys(columnFilters).length>0&&treatment==='keep'&&editor==='bulk'&&scope==='all')
 const effectiveColumn=kind==='custom'?activeRule?.column??'':column
 const reviewColumn=kind==='duplicates'?'':effectiveColumn
 const currentRowKey=editRow===null?'':rowReviewKey(kind,reviewColumn,reviewGroup,editRow)
 const canReviewAll=editor==='bulk'&&scope==='all'
 const reviewLabel=(row:number)=>`Reviewed ${kind} · ${reviewColumn||'all columns'} · ${reviewGroup||'ungrouped'} · row ${row}`
 const openEditor=(type:'single'|'bulk',row?:number)=>{resetEditor();setEditor(type);setEditorScrollRequest(n=>n+1);setEditRow(row??null);setScope(type==='single'?'selected':selected.length?'selected':'all');setTreatment(kind==='outliers'||kind==='custom'||kind==='missing'?'keep':kind==='inconsistency'?'standard':'missing')}
 const makeRequest=():CleanRequest|null=>{
  if(kind==='duplicates'){
   if(dupScope==='all')return {action:dupKeep==='last'?'duplicate_last':'duplicate_first',column:'',replacement:''}
   const selectedRow=dupKeep==='manual'?dupRecord:dupKeep==='last'?selectedGroup?.last_row:selectedGroup?.first_row
   if(!selectedRow)return null
   return {action:'duplicate_group',column:'',replacement:'',source_value:JSON.stringify({group:Number(group),keep:selectedRow,keep_mode:dupKeep})}
  }
  if(kind==='redundancy'){
   if(editor==='bulk'){
    if(!columnSelected.length)return null
    return {action:'issue_columns',column:'',replacement:'',source_value:JSON.stringify({columns:columnSelected})}
   }
   const drop=columnChoice==='left'?targetIssue?.peer:columnChoice==='right'?targetIssue?.column:(!targetIssue?.peer&&columnChoice!=='both'?targetIssue?.column:'')
   return drop?{action:'drop_column',column:drop,replacement:''}:null
  }
  if(treatment==='keep')return null
  const payload={kind,column:effectiveColumn,group,scope:editor==='single'?'selected':scope,method:treatment,column_filters:columnFilters,rule_op:activeRule?.op??'',rule_value:activeRule?.value??''}
  return {action:'issue_cells',column:effectiveColumn,replacement:treatment==='custom'?custom:'',row:editor==='single'?String(editRow):scope==='selected'?selected.join(','):'',source_value:JSON.stringify(payload)}
 }
 const startPreview=async()=>{
  setPreview(null);setPreviewRequest(null);setError('')
  if((kind==='redundancy'&&editor==='single'&&columnChoice==='both')||(kind!=='duplicates'&&kind!=='redundancy'&&treatment==='keep')){
   setPreview({label:'Keep as reviewed',affected:0,unit:'cells',rows_before:0,rows_after:0,changes:[],preview_limit:0});return
  }
  const request=makeRequest();if(!request){setError('Choose a valid action and at least one record or column.');return}
  try{setWorking(true);const result=await requestCleaning(file,sheet,request,'preview');setPreview(result);setPreviewRequest(request)}
  catch(e){setError(e instanceof Error?e.message:String(e))}
  finally{setWorking(false)}
 }
 const apply=async()=>{
  if(!preview)return
  if((kind==='redundancy'&&editor==='single'&&columnChoice==='both')||(kind!=='duplicates'&&kind!=='redundancy'&&treatment==='keep')){
   if(kind==='redundancy') {
    const key=rowReviewKey('redundancy',column,group,0)
    if(accepted.some(a=>a.key===key))onUnaccept(key)
    else onAccept(key,`Reviewed column ${column}`)
   } else if(editor==='single'&&editRow!==null){
    // A group-wide review supersedes per-row decisions. Reopening it is explicit.
    if(allReviewed)onUnaccept(allReviewed.key)
    else if(accepted.some(a=>a.key===currentRowKey))onUnaccept(currentRowKey)
    else onAccept(currentRowKey,reviewLabel(editRow))
   } else if(canReviewAll){
    if(allReviewed)onUnaccept(allReviewed.key)
    else onAccept(allReviewKey(kind,reviewColumn,reviewGroup,recordPage?.total??0),`Reviewed all ${recordPage?.total??0} ${kind} findings in ${reviewColumn||'dataset'}`)
   } else {
    // Keep selected records creates individual review decisions, not a page-level flag.
    for(const row of selected) {
     const key=rowReviewKey(kind,reviewColumn,reviewGroup,row)
     if(!accepted.some(a=>a.key===key)&&!allReviewed)onAccept(key,reviewLabel(row))
    }
   }
   resetEditor();return
  }
  if(!previewRequest||preview.affected===0)return
  try{setWorking(true);setError('');await onApply(previewRequest);resetEditor();setSelected([])}catch(e){setError(e instanceof Error?e.message:String(e))}finally{setWorking(false)}
 }
 const chooseVariable=(v:string)=>{resetGroupBatch();setColumn(v);setGroup(kind==='inconsistency'?'1':'');setGroupPage(1);setGroupOpen(false);resetRecords()}
 const chooseGroup=(g:string)=>{setGroup(g);setGroupOpen(false);setColumnFilters({});resetRecords();setDupRecord(null);setDupKeep('first');setDupScope('group')}
 const selectSmart=(id:string)=>{const rule=smart.find(s=>s.id===id);if(rule){setColumn(rule.column);setGroup(rule.id);setColumnFilters({});resetRecords()}}
 const openAllGroups=async()=>{
  if(allGroupsOpen){resetGroupBatch();return}
  setError('');setAllGroupsLoading(true);resetEditor()
  try{
   const result=await fetchUI(file,sheet,{view:'group_plans',kind,column})
   setAllGroups(array<TextGroup>(result.groups));setAllGroupsOpen(true);setAllGroupsPage(1);setGroupChoices({});setAllGroupsPreview(null)
  }catch(e){setError(e instanceof Error?e.message:String(e))}
  finally{setAllGroupsLoading(false)}
 }
 const chooseBatch=(id:number,method:string,value?:string)=>{
  setGroupChoices(old=>({...old,[String(id)]:{method,value:value??old[String(id)]?.value??''}}))
  setAllGroupsPreview(null);setAllGroupsRequest(null)
 }
 const previewAllGroups=async()=>{
  if(!allGroups.length)return
  const invalid=Object.values(groupChoices).some(c=>c.method==='custom'&&!c.value.trim())
  if(invalid){setError('Enter a replacement for every group using Custom text.');return}
  const request:CleanRequest={action:'issue_groups_all',column:kind==='inconsistency'?column:'',replacement:'',source_value:JSON.stringify({kind,choices:groupChoices})}
  setError('');setAllGroupsPreview(null);setAllGroupsRequest(null)
  try{setWorking(true);const p=await requestCleaning(file,sheet,request,'preview');setAllGroupsPreview(p);setAllGroupsRequest(request)}
  catch(e){setError(e instanceof Error?e.message:String(e))}finally{setWorking(false)}
 }
 const confirmKeepAllGroups=()=>{
  for(const g of allGroups){
   const c=kind==='duplicates'?'':column
   const review=allReviewKey(kind,c,String(g.id),kind==='duplicates'?Math.max(0,g.count-1):g.count)
   if(!accepted.some(x=>x.key===review))onAccept(review,`Reviewed ${kind} group ${g.id} in ${c||'dataset'}`)
  }
  setAllGroupsKeepPreview(false)
  resetGroupBatch()
 }
 const applyAllGroups=async()=>{
  if(!allGroupsRequest||!allGroupsPreview?.affected)return
  try{setWorking(true);setError('');await onApply(allGroupsRequest);resetGroupBatch();resetRecords()}
  catch(e){setError(e instanceof Error?e.message:String(e))}finally{setWorking(false)}
 }
 const addRule=()=>{
  const c=columns.find(c=>c.name===newColumn)
  if(!c)return setError('Choose an existing variable.')
  if(!['missing','notmissing'].includes(newOp)&&(!newValue.trim()||(['gt','lt'].includes(newOp)&&(!Number.isFinite(Number(newValue))||c.type!=='numeric'))))return setError('Enter a valid comparison value for the selected condition.')
  const id=`rule-${Date.now()}-${rules.length}`
  const label=`${newColumn} ${({gt:'>',lt:'<',eq:'=',ne:'≠',missing:'is missing',notmissing:'is not missing'} as Record<string,string>)[newOp]} ${['missing','notmissing'].includes(newOp)?'':newValue}`.trim()
  setRules(old=>[...old,{id,column:newColumn,op:newOp,value:newValue,label}]);setRuleId(id);setFormOpen(false);setError('');resetRecords()
 }
 const updateColumnFilter=(name:string,values:string[])=>{
  setColumnFilters(old=>{const next={...old};if(values.length)next[name]=values;else delete next[name];return next})
  resetRecords()
 }
 const header=(name:string)=><span className="ssv-th-content"><span>{name}</span><HeaderFilter key={kind+':'+column+':'+group+':'+name} name={name} active={columnFilters[name]??[]} onApply={values=>updateColumnFilter(name,values)} file={file} sheet={sheet} kind={kind} column={kind==='custom'?activeRule?.column??'':column} group={group} filters={columnFilters} rule={activeRule}/></span>
 return <div className="ssv-findfix">
  <div className="ssv-section-heading"><div><h3>{current.label}</h3><p>{current.desc}</p></div>{kind!=='custom'&&<span className="ssv-tag">{loading?'Loading…':'Counts only'}</span>}</div>
  {error&&<div className="ssv-error" role="alert">{error} <button className="ssv-text-link" type="button" onClick={()=>setError('')}>Dismiss</button></div>}
  {kind==='custom'&&<div className="ssv-field"><div className="ssv-row-split"><label>Your rules</label><button className="ssv-btn ssv-btn-outline" type="button" onClick={()=>setFormOpen(v=>!v)}>+ New Rule</button></div>
   {rules.length>0&&<select value={ruleId} onChange={e=>{setRuleId(e.target.value);resetRecords()}}>{rules.map(r=><option key={r.id} value={r.id}>{r.label}</option>)}</select>}
   {!rules.length&&!formOpen&&<p className="ssv-hint">No custom rules yet. Create one to check your data.</p>}
   {formOpen&&<div className="ssv-editor"><div className="ssv-editor-title"><strong>Create Custom Rule</strong><button className="ssv-btn ssv-btn-outline" type="button" onClick={()=>setFormOpen(false)}>Close</button></div>
    <div className="ssv-rule-form"><label>Variable<select value={newColumn} onChange={e=>{setNewColumn(e.target.value);setNewOp('eq')}}>{columns.map(c=><option key={c.name} value={c.name}>{c.name}</option>)}</select></label>
     <label>Condition<select value={newOp} onChange={e=>setNewOp(e.target.value)}>{[{key:'gt',text:'Greater than'},{key:'lt',text:'Less than'},{key:'eq',text:'Equal to'},{key:'ne',text:'Not equal to'},{key:'missing',text:'Is missing'},{key:'notmissing',text:'Is not missing'}].filter(x=>!['gt','lt'].includes(x.key)||columns.find(c=>c.name===newColumn)?.type==='numeric').map(o=><option key={o.key} value={o.key}>{o.text}</option>)}</select></label>
     {!['missing','notmissing'].includes(newOp)&&<label>Value<input value={newValue} onChange={e=>setNewValue(e.target.value)} placeholder="Comparison value"/></label>}
    </div><button className="ssv-btn ssv-btn-primary" type="button" onClick={addRule}>Save &amp; Run Rule</button>
   </div>}
  </div>}
  {kind==='redundancy'&&<div className="ssv-table-scroll"><table><thead><tr><th><input type="checkbox" aria-label="Select all flagged columns" checked={visibleIssues.length>0&&visibleIssues.every(i=>columnSelected.includes(i.column))} onChange={e=>setColumnSelected(e.target.checked?visibleIssues.map(i=>i.column):[])}/></th><th>{header("Column")}</th><th>{header("Issue")}</th><th>{header("Matching column")}</th><th>Action</th></tr></thead><tbody>{visibleIssues.map(i=><tr key={i.column}><td><input type="checkbox" checked={columnSelected.includes(i.column)} onChange={e=>setColumnSelected(old=>e.target.checked?[...old,i.column]:old.filter(v=>v!==i.column))}/></td><td><strong>{i.column}</strong></td><td>{i.kind}</td><td>{i.peer||'—'}</td><td><button className="ssv-btn ssv-btn-outline ssv-btn-sm" type="button" onClick={()=>{setColumn(i.column);setGroup(i.peer);setColumnChoice('both');openEditor('single')}}>Review</button></td></tr>)}{!issues.length&&!loading&&<tr><td colSpan={5}>No column issues detected.</td></tr>}</tbody></table>
   <div className="ssv-below-table"><span>{columnSelected.length} columns selected</span><button className="ssv-btn ssv-btn-outline" type="button" disabled={!columnSelected.length} onClick={()=>{setColumn('');setGroup('');setRecordPage(null);setColumnFilters({});openEditor('bulk')}}>Bulk Review</button></div></div>}
  {kind==='smart'&&smart.length>0&&<div className="ssv-field"><label>Select validation check</label><select value={group} onChange={e=>selectSmart(e.target.value)}>{smart.map(s=><option key={s.id} value={s.id}>{s.column} — {s.label} ({nice(Math.max(0,s.count-reviewedCount(accepted,'smart',s.column,s.id)))} unresolved)</option>)}</select>{activeSmart&&<small>{activeSmart.detail}</small>}</div>}
  {['missing','inconsistency','outliers'].includes(kind)&&vars.length>0&&<div className="ssv-field"><label>Select variable</label><select value={column} onChange={e=>chooseVariable(e.target.value)}>{vars.map(v=><option key={v.column} value={v.column}>{v.column} — {nice(Math.max(0,v.count-reviewedCount(accepted,kind,v.column)))} unresolved</option>)}</select></div>}
  {['duplicates','inconsistency'].includes(kind)&&!!(kind==='duplicates'?dupCount:vars.length)&&<div className="ssv-field ssv-group-field"><label>Group</label><button type="button" className="ssv-group-trigger" onClick={()=>setGroupOpen(o=>!o)} aria-expanded={groupOpen}><strong>Group {group||'—'}</strong><span>{kind==='inconsistency'&&selectedGroup?.standard?` · ${selectedGroup.standard}`:selectedGroup?.count?` · ${selectedGroup.count} records`:''}</span><b>{groupOpen?'⌃':'⌄'}</b></button>
   {groupOpen&&<div className="ssv-group-popup"><div className="ssv-group-scroll">{groups.map(g=><button key={g.id} type="button" className={String(g.id)===group?'active':''} onClick={()=>chooseGroup(String(g.id))}><strong>Group {g.id}{g.standard?` — ${g.standard}`:''}</strong><span>{nice(g.count)} rows{allReviewDecision(accepted,kind,kind==='duplicates'?'':column,String(g.id))?' · Reviewed':''}{g.variations?` · ${g.variations} variations`:''}</span></button>)}</div>
    <div className="ssv-pagination"><span>Page {groupPage} of {groupPages} · {totalGroups} groups</span><div><button className="ssv-btn ssv-btn-outline ssv-btn-sm" type="button" disabled={groupPage<=1} onClick={()=>setGroupPage(p=>p-1)}>Previous</button><button className="ssv-btn ssv-btn-outline ssv-btn-sm" type="button" disabled={groupPage>=groupPages} onClick={()=>setGroupPage(p=>p+1)}>Next</button></div></div>
   </div>}
  </div>}
  {['duplicates','inconsistency'].includes(kind)&&((kind==='duplicates'&&dupCount>0)||(kind==='inconsistency'&&vars.length>0))&&<div className="ssv-group-batch">
   <button type="button" className="ssv-btn ssv-btn-outline" disabled={working||busy||allGroupsLoading} onClick={()=>void openAllGroups()}>{allGroupsLoading?'Loading groups…':allGroupsOpen?'Close Fix All Groups':'Fix All Groups'}</button>
   <small>One combined preview; review the suggested action for each group. Individual and single-group tools remain available.</small>
  </div>}
  {allGroupsOpen&&<div ref={groupPanelRef} style={{scrollMarginTop:24}} className="ssv-editor ssv-group-all"><div className="ssv-editor-title"><div><strong>Fix All Groups</strong><p>{allGroups.length} groups · {kind==='duplicates'?'Suggested: Keep first copy in each group':'Suggested: Standardize each text group separately'}</p></div><button className="ssv-btn ssv-btn-outline" type="button" onClick={resetGroupBatch}>Close</button></div>
   <p className="ssv-hint">Each group has its own suggestion. You can adjust any group before a single combined preview. No data changes until Apply.</p>
   <div className="ssv-group-all-list">{allGroups.slice((allGroupsPage-1)*20,allGroupsPage*20).map(g=>{
    const selectedChoice=groupChoices[String(g.id)]??{method:kind==='duplicates'?'first':'standard',value:''}
    return <div key={g.id} className="ssv-group-all-item"><div><strong>Group {g.id}{g.standard?` — ${g.standard}`:''}</strong><small>{nice(g.count)} rows{g.variations?` · ${g.variations} variations`:''}</small></div>
     <div className="ssv-group-all-actions"><select aria-label={`Treatment for group ${g.id}`} value={selectedChoice.method} onChange={e=>chooseBatch(g.id,e.target.value)}>{kind==='duplicates'?<><option value="first">Keep first (suggested)</option><option value="last">Keep last</option><option value="keep">Leave all unchanged</option></>:<><option value="standard">Use {g.standard||'suggested standard'}</option><option value="trim">Trim spaces</option><option value="upper">UPPERCASE</option><option value="lower">lowercase</option><option value="proper">PROPER · Title Case</option><option value="custom">Custom text</option><option value="keep">Keep original</option></>}</select>
     {selectedChoice.method==='custom'&&<input aria-label={`Custom replacement for group ${g.id}`} value={selectedChoice.value} placeholder="Verified text" onChange={e=>chooseBatch(g.id,'custom',e.target.value)}/>}</div>
    </div>})}</div>
   <div className="ssv-pagination"><span>Page {allGroupsPage} of {Math.max(1,Math.ceil(allGroups.length/20))}</span><div><button className="ssv-btn ssv-btn-outline ssv-btn-sm" type="button" disabled={allGroupsPage===1} onClick={()=>setAllGroupsPage(p=>p-1)}>Previous</button><button className="ssv-btn ssv-btn-outline ssv-btn-sm" type="button" disabled={allGroupsPage>=Math.ceil(allGroups.length/20)} onClick={()=>setAllGroupsPage(p=>p+1)}>Next</button></div></div>
   <div className="ssv-group-batch"><button className="ssv-btn ssv-btn-primary" type="button" disabled={busy||working||!allGroups.length} onClick={()=>void previewAllGroups()}>Preview All Group Changes</button><button className="ssv-btn ssv-btn-outline" type="button" disabled={busy||working||!allGroups.length} onClick={()=>{setAllGroupsPreview(null);setAllGroupsKeepPreview(true)}}>Keep All Groups · Mark Reviewed…</button></div>
   {allGroupsKeepPreview&&<div ref={groupKeepPreviewRef} style={{scrollMarginTop:24}} className="ssv-preview"><strong>Review all {allGroups.length} groups?</strong><p>No data values or rows will change. This records each group as reviewed and removes its findings from the unresolved totals. You can reopen a reviewed group later.</p><button type="button" className="ssv-btn ssv-btn-primary" onClick={confirmKeepAllGroups}>Confirm Keep All Groups</button><button type="button" className="ssv-btn ssv-btn-outline" onClick={()=>setAllGroupsKeepPreview(false)}>Cancel</button></div>}
   {allGroupsPreview&&<div ref={groupPreviewRef} style={{scrollMarginTop:24}} className="ssv-confirm"><TreatmentPreview plan={allGroupsPreview} source="All groups reviewed separately." proposed="Original dataset remains preserved."/><button className="ssv-btn ssv-btn-primary" type="button" disabled={busy||working||!allGroupsPreview.affected} onClick={()=>void applyAllGroups()}>Apply {nice(allGroupsPreview.affected)} Changes</button>{allGroupsPreview.affected===0&&<p className="ssv-hint">No values would change. Keep Original group decisions require review confirmation, not a cleaning action.</p>}</div>}
  </div>}
  {kind==='duplicates'&&dupCount===0&&!loading&&<p className="ssv-hint">No exact duplicate rows were detected.</p>}
  {kind==='smart'&&!smart.length&&!loading&&<p className="ssv-hint">No Smart Validation findings detected in this dataset.</p>}
  {['missing','outliers','inconsistency'].includes(kind)&&!vars.length&&!loading&&<p className="ssv-hint">No {current.label.toLowerCase()} findings detected.</p>}
  {kind==='outliers'&&<CleaningCharts key={column} title={`${column} distribution`} data={recordPage?.plot??null} file={file} sheet={sheet} column={column} onPick={row=>{setColumnFilters({});resetEditor();setFocus(row);setLocateRequest(n=>n+1)}}/>}
  {kind==='redundancy'&&column&&<div className="ssv-field"><h4>Column comparison — {column}{group?` and ${group}`:''}</h4><p className="ssv-hint">{group?'These columns are identical across every record. Compare them side by side before removing either.':'Inspect sample values before deciding whether this column is needed.'}</p></div>}
  {kind!=='redundancy'&&(kind!=='custom'||activeRule)&&<div className="ssv-table-heading"><div><h4>{kind==='duplicates'?'Record Comparison':'Affected Records'}</h4><p>{rowsLoading?'Loading 25 rows…':recordPage?`${nice(remaining)} unresolved · ${nice(recordPage.total)} detected · ${nice(recordRows.length)} shown on this page`:'Select a variable or group to review.'}</p></div>
   <div className="ssv-row-split">{Object.keys(columnFilters).length>0&&<button className="ssv-btn ssv-btn-outline ssv-btn-sm" type="button" onClick={()=>{setColumnFilters({});resetRecords()}}>Clear Column Filters</button>}{kind!=='duplicates'&&<>{allReviewed&&<button className="ssv-btn ssv-btn-outline" type="button" onClick={()=>onUnaccept(allReviewed.key)}>Reopen All Reviewed</button>}<button className="ssv-btn ssv-btn-outline" type="button" disabled={!recordPage?.total||busy} onClick={()=>openEditor('bulk')}>Bulk Treatment</button></>}</div>
  </div>}
  {focus!==null&&!rowsLoading&&recordPage&&!recordRows.some(r=>r.row===focus)&&<p role="status" className="ssv-hint">Observation {focus} is no longer in the affected records.</p>}
  {recordPage&&<div className="ssv-table-scroll"><table><thead><tr>
   {kind==='duplicates'?<th>Keep</th>:kind==='redundancy'?null:<th><input type="checkbox" aria-label="Select all records on this page" checked={allSelected} onChange={e=>setSelected(old=>{const pageIds=recordRows.map(r=>r.row);return e.target.checked?[...new Set([...old,...pageIds])]:old.filter(i=>!pageIds.includes(i))})}/></th>}
   <th>{header("Row")}</th>{kind==='redundancy'&&group?<><th>{header(column)}</th><th>{header(group)}</th><th>Match</th></>:<>{recordPage.columns.map(c=><th key={c} className={c===effectiveColumn?'ssv-highlight-column':''}>{header(c)}</th>)}</>}
   {kind==='inconsistency'&&<th>Suggested standard</th>}{kind!=='duplicates'&&kind!=='redundancy'&&<th>Action</th>}
   </tr></thead><tbody>{recordRows.map(r=>{
    const keepRow=dupKeep==='manual'?dupRecord:dupKeep==='last'?selectedGroup?.last_row:selectedGroup?.first_row
    const get=(nm:string)=>r.values[recordPage.columns.indexOf(nm)]??'Missing'
    return <tr key={r.row} ref={focus===r.row?locatedRowRef:undefined} className={focus===r.row?'ssv-located-row':undefined}>
     {kind==='duplicates'?<td><input type="radio" name="ssv-duplicate-keep" checked={r.row===keepRow} onChange={()=>{setDupKeep('manual');setDupRecord(r.row);setPreview(null)}}/></td>:kind==='redundancy'?null:<td><input type="checkbox" checked={selected.includes(r.row)} onChange={e=>{setSelected(old=>e.target.checked?[...new Set([...old,r.row])]:old.filter(v=>v!==r.row));setPreview(null)}}/></td>}
     <td className="ssv-row-id">{r.row}{focus===r.row&&<span className="ssv-located-label">Located</span>}</td>
     {kind==='redundancy'&&group?<><td>{get(column)}</td><td>{get(group)}</td><td className="ssv-match">Same</td></>:recordPage.columns.map((c,i)=><td key={c} className={c===effectiveColumn?'ssv-flagged-cell':''}>{r.values[i]==='Missing'?<em>Missing</em>:r.values[i]}</td>)}
     {kind==='inconsistency'&&<td>{recordPage.standard??'—'}</td>}
     {kind!=='duplicates'&&kind!=='redundancy'&&<td><button className="ssv-btn ssv-btn-outline ssv-btn-sm" type="button" disabled={busy} onClick={()=>openEditor('single',r.row)}>{rowIsReviewed(accepted,kind,reviewColumn,reviewGroup,r.row)?'Reviewed · Reopen':kind==='outliers'||kind==='custom'?'Review':'Correct'}</button></td>}
    </tr>
   })}{!recordRows.length&&<tr><td colSpan={recordPage.columns.length+4}>No matching records.</td></tr>}</tbody></table></div>}
  {recordPage&&<div className="ssv-pagination"><span>{kind==='duplicates'?`${recordPage.total} identical records`:`${selected.length} selected`} · Page {recordPage.page} of {recordPage.pages}</span><div><button className="ssv-btn ssv-btn-outline ssv-btn-sm" type="button" disabled={page<=1} onClick={()=>{setFocus(null);setPage(p=>p-1)}}>Previous</button><button className="ssv-btn ssv-btn-outline ssv-btn-sm" type="button" disabled={page>=recordPage.pages} onClick={()=>{setFocus(null);setPage(p=>p+1)}}>Next</button></div></div>}
  {kind==='duplicates'&&!!recordPage?.total&&<div className="ssv-group-review"><button className="ssv-btn ssv-btn-outline" type="button" onClick={()=>{const current=allReviewDecision(accepted,'duplicates','',group);if(current)onUnaccept(current.key);else onAccept(allReviewKey('duplicates','',group,Math.max(0,recordPage.total-1)),`Reviewed duplicate group ${group}`)}}>{allReviewDecision(accepted,'duplicates','',group)?'Reopen Reviewed Group':'Keep All · Mark Group Reviewed'}</button><small>Keeping valid duplicates changes no records and removes their extra copies from the unresolved count.</small></div>}
  {kind==='duplicates'&&!!recordPage?.total&&<div className="ssv-editor"><div className="ssv-editor-title"><strong>Handle Duplicate Rows</strong></div>
   <div className="ssv-radio-row"><label><input type="radio" name="dup-keep" checked={dupKeep==='first'} onChange={()=>{setDupKeep('first');setPreview(null)}}/> Keep first</label><label><input type="radio" name="dup-keep" checked={dupKeep==='last'} onChange={()=>{setDupKeep('last');setPreview(null)}}/> Keep last</label><label><input type="radio" name="dup-keep" checked={dupKeep==='manual'} onChange={()=>{setDupKeep('manual');setDupRecord(recordRows[0]?.row??null);setPreview(null)}}/> Choose manually</label></div>
   <div className="ssv-radio-row"><label><input type="radio" name="dup-scope" checked={dupScope==='group'} onChange={()=>{setDupScope('group');setPreview(null)}}/> This group only</label><label><input type="radio" name="dup-scope" checked={dupScope==='all'} onChange={()=>{setDupScope('all');setPreview(null);setDupKeep('first')}}/> All duplicate groups</label></div>
   {dupScope==='all'&&<p className="ssv-hint">Preview will remove extra copies across all groups, not only those shown here. Manual selection is for one group.</p>}
   <button className="ssv-btn ssv-btn-primary" type="button" disabled={busy||working||dupScope==='all'&&dupKeep==='manual'} onClick={()=>void startPreview()}>Preview Duplicate Removal</button>
  </div>}
  {kind==='redundancy'&&editor&&<div ref={treatmentPanelRef} style={{scrollMarginTop:24}} className="ssv-editor"><div className="ssv-editor-title"><strong>{editor==='bulk'?'Review Selected Columns':`Review ${column}`}</strong><button className="ssv-btn ssv-btn-outline" type="button" onClick={resetEditor}>Close</button></div>
   {editor==='bulk'?<p className="ssv-hint">Remove {columnSelected.length} selected columns after preview. No records will be deleted.</p>:targetIssue?.peer?<div className="ssv-radio-stack"><label><input type="radio" name="col-keep" checked={columnChoice==='both'} onChange={()=>{setColumnChoice('both');setPreview(null)}}/> Keep both columns</label><label><input type="radio" name="col-keep" checked={columnChoice==='left'} onChange={()=>{setColumnChoice('left');setPreview(null)}}/> Keep {column} · Remove {targetIssue.peer}</label><label><input type="radio" name="col-keep" checked={columnChoice==='right'} onChange={()=>{setColumnChoice('right');setPreview(null)}}/> Keep {targetIssue.peer} · Remove {column}</label></div>:<div className="ssv-radio-stack"><label><input type="radio" name="col-keep" checked={columnChoice==='both'} onChange={()=>setColumnChoice('both')}/> Keep column unchanged</label><label><input type="radio" name="col-keep" checked={columnChoice==='right'} onChange={()=>setColumnChoice('right')}/> Remove {column}</label></div>}
   <button className="ssv-btn ssv-btn-primary" type="button" disabled={working||busy} onClick={()=>void startPreview()}>Preview Column Changes</button>
  </div>}
  {editor&&kind!=='redundancy'&&<div ref={treatmentPanelRef} style={{scrollMarginTop:24}} className="ssv-editor"><div className="ssv-editor-title"><div><strong>{editor==='single'?`Correct Row ${editRow}`:'Bulk Treatment'}</strong><p>{effectiveColumn} · {editor==='single'?'One cell':scope==='all'?`All ${recordPage?.total??0} matching cells`:`${selected.length} selected cells`}</p></div><button className="ssv-btn ssv-btn-outline" type="button" onClick={resetEditor}>Close</button></div>
   {editor==='bulk'&&<div className="ssv-radio-row"><label><input type="radio" name="scope" checked={scope==='selected'} disabled={!selected.length} onChange={()=>{setScope('selected');setPreview(null)}}/> Selected records ({selected.length})</label><label><input type="radio" name="scope" checked={scope==='all'} onChange={()=>{setScope('all');setPreview(null)}}/> All matching records ({recordPage?.total??0})</label></div>}
   <div className="ssv-treatments"><h4>Choose treatment</h4>{methodOptions.map(m=>{const option=suggestionList.find(s=>s.key===m.id);return <label key={m.id} className={treatment===m.id?'active':''}><input type="radio" name="treatment" checked={treatment===m.id} onChange={()=>{setTreatment(m.id);setPreview(null)}}/><span>{m.label}</span>{option&&!option.usable&&<small>Unavailable for this variable type</small>}</label>})}</div>
   {treatment==='custom'&&<label className="ssv-field">Verified replacement{recordPage?.stats?.type==='logical'?<select value={custom} onChange={e=>{setCustom(e.target.value);setPreview(null)}}><option value="">Choose TRUE or FALSE</option><option value="TRUE">TRUE</option><option value="FALSE">FALSE</option></select>:<input type={recordPage?.stats?.type==='numeric'?'number':'text'} value={custom} onChange={e=>{setCustom(e.target.value);setPreview(null)}} placeholder="Enter corrected value"/>}</label>}
   {kind==='outliers'&&<p className="ssv-hint">An outlier is not automatically an error. Mean and median are statistical references, not verified original values.</p>}
   {Object.keys(columnFilters).length>0&&<p className="ssv-hint">Column filters are applied to all pages. Bulk Treatment changes only matching cells. To mark values reviewed, select specific rows or clear filters first.</p>}
   {kind==='smart'&&<p className="ssv-hint">Invalid text does not mean zero. Use a verified value, a justified estimate, or mark it missing.</p>}
   {kind==='missing'&&<p className="ssv-hint">Missing does not mean zero. Calculated replacements are estimates and should be justified.</p>}
   {recordPage?.stats&&<p className="ssv-hint">{recordPage.stats.reference_count>0?`Suggestions use ${nice(recordPage.stats.reference_count)} valid reference values from the current worksheet.`:'No usable reference values are available. Do not invent a replacement unless it is verified.'}</p>}
   <button type="button" className="ssv-btn ssv-btn-primary" disabled={working||busy||!canPreviewTreatment||editor==='bulk'&&scope==='selected'&&!selected.length} onClick={()=>void startPreview()}>{working?'Preparing preview…':'Preview Changes'}</button>
  </div>}
  {preview&&<div ref={previewPanelRef} style={{scrollMarginTop:24}} className="ssv-editor ssv-confirm"><div className="ssv-editor-title"><strong>Confirm Preview</strong><button className="ssv-btn ssv-btn-outline" type="button" onClick={()=>{setPreview(null);setPreviewRequest(null)}}>Discard Preview</button></div>
   {((kind==='redundancy'&&editor==='single'&&columnChoice==='both')||(kind!=='duplicates'&&kind!=='redundancy'&&treatment==='keep'))?<p>No data values will change. Confirming this review removes the covered finding(s) from unresolved issue counts; they remain available to reopen.</p>:<TreatmentPreview plan={preview} source="Original uploaded data remains unchanged." proposed=""/>}
   <button className="ssv-btn ssv-btn-primary" type="button" disabled={working||busy||!!previewRequest&&preview.affected===0} onClick={()=>void apply()}>{working?'Applying…':((kind==='redundancy'&&editor==='single'&&columnChoice==='both')||(kind!=='duplicates'&&kind!=='redundancy'&&treatment==='keep'))?'Confirm Review Decision':`Apply ${nice(preview.affected)} ${preview.unit??'changes'}`}</button>
  </div>}
  {kind==='custom'&&activeRule&&<div className="ssv-below-table"><button type="button" className="ssv-btn ssv-btn-outline" onClick={()=>{setRules(old=>old.filter(x=>x.id!==activeRule.id));setRuleId(rules.find(x=>x.id!==activeRule.id)?.id??'');resetRecords()}}>Delete This Rule</button></div>}
  {loading&&<p className="ssv-hint" role="status">Loading issue summaries…</p>}
  <p className="ssv-footnote">25 records per page · Counts only · Original file preserved · Preview and undo through cleaning history</p>
 </div>
}
