import { useEffect, useMemo, useState } from 'react'
import './AdvancedAnalysis.css'

type Props={file:File;sheet:string;sheets:string[];columnTypes:Record<string,string>}
type Hist={lower:number;upper:number;count:number}
type Analysis={status:string;total_rows:number;paired_rows:number;correlation:number|null;regression:{intercept:number;slope:number;r_squared:number}|null;histogram:Hist[];note:string}
type Relationship={status:string;left_rows:number;right_rows:number;left_unique_keys:number;right_unique_keys:number;left_duplicate_keys:number;right_duplicate_keys:number;matching_keys:number;matching_left_rows:number;matching_right_rows:number;note:string}
const show=(n:number|null|undefined)=>n==null?'—':n.toLocaleString('en-MY',{maximumFractionDigits:5})
async function post<T>(file:File,url:string):Promise<T>{const response=await fetch(`/api${url}`,{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:file});const value=await response.json() as T&{error?:string};if(!response.ok)throw Error(value.error||`HTTP ${response.status}`);return value}
export default function AdvancedAnalysis({file,sheet,sheets,columnTypes}:Props){
  const numeric=useMemo(()=>Object.keys(columnTypes).filter(x=>columnTypes[x]==='numeric'),[columnTypes])
  const [x,setX]=useState(''),[y,setY]=useState(''),[bins,setBins]=useState(20)
  const [result,setResult]=useState<Analysis|null>(null),[busy,setBusy]=useState(false),[error,setError]=useState('')
  const [left,setLeft]=useState(sheet),[right,setRight]=useState(sheets.find(s=>s!==sheet)||sheet)
  const [leftKey,setLeftKey]=useState(''),[rightKey,setRightKey]=useState('')
  const [relationship,setRelationship]=useState<Relationship|null>(null),[relError,setRelError]=useState(''),[relBusy,setRelBusy]=useState(false)
  useEffect(()=>{setX(numeric[0]||'');setY(numeric[1]||numeric[0]||'');setResult(null)},[sheet,numeric])
  useEffect(()=>{setLeft(sheet);setRight(sheets.find(s=>s!==sheet)||sheet);setRelationship(null);setLeftKey('');setRightKey('')},[sheet,sheets])
  const [leftColumns,setLeftColumns]=useState<string[]>([]),[rightColumns,setRightColumns]=useState<string[]>([])
  useEffect(()=>{let cancelled=false;const load=async(s:string)=>{try{const r=await post<{columns:{name?:string;column?:string}[]}>(file,`/excel/preview?sheet=${encodeURIComponent(s)}`);return r.columns.map(c=>c.name??c.column??'').filter(Boolean)}catch{return []}};void Promise.all([load(left),load(right)]).then(([a,b])=>{if(!cancelled){setLeftColumns(a);setRightColumns(b);setLeftKey(prev=>a.includes(prev)?prev:a[0]||'');setRightKey(prev=>b.includes(prev)?prev:b[0]||'')}});return()=>{cancelled=true}},[file,left,right])
  const runAdvanced=async()=>{setBusy(true);setError('');setResult(null);try{const query=new URLSearchParams({sheet,x,y,bins:String(bins)});setResult(await post<Analysis>(file,`/excel/advanced?${query}`))}catch(e){setError(e instanceof Error?e.message:'Analysis failed')}finally{setBusy(false)}}
  const runRelationship=async()=>{setRelBusy(true);setRelError('');setRelationship(null);try{const query=new URLSearchParams({sheet_left:left,sheet_right:right,key_left:leftKey,key_right:rightKey});setRelationship(await post<Relationship>(file,`/excel/relationships?${query}`))}catch(e){setRelError(e instanceof Error?e.message:'Relationship check failed')}finally{setRelBusy(false)}}
  const max=Math.max(1,...(result?.histogram||[]).map(h=>h.count))
  return <div className="advanced-analysis">
    <section><h3>Advanced Statistics</h3><p className="muted">Histogram, Pearson correlation and simple linear regression. Exploratory calculations use all finite observations in the selected worksheet.</p>
      <div className="advanced-fields"><label>Numeric X column<select value={x} onChange={e=>setX(e.target.value)}>{numeric.map(n=><option key={n}>{n}</option>)}</select></label><label>Numeric Y column<select value={y} onChange={e=>setY(e.target.value)}>{numeric.map(n=><option key={n}>{n}</option>)}</select></label><label>Histogram bins<input type="number" min={5} max={80} value={bins} onChange={e=>setBins(Number(e.target.value))}/></label><button disabled={!x||!y||busy} onClick={()=>void runAdvanced()}>{busy?'Calculating…':'Run analysis'}</button></div>
      {error&&<p role="alert" className="advanced-error">{error}</p>}
      {result&&<><div className="advanced-stats-grid"><article><span>Paired observations</span><strong>{show(result.paired_rows)}</strong></article><article><span>Pearson r</span><strong>{show(result.correlation)}</strong></article><article><span>Regression slope</span><strong>{show(result.regression?.slope)}</strong></article><article><span>R²</span><strong>{show(result.regression?.r_squared)}</strong></article></div><h4>Histogram of {x}</h4><div className="advanced-histogram" role="img" aria-label={`Histogram of ${x}`}>{result.histogram.map((h,i)=><div key={i} className="advanced-bin" title={`${show(h.lower)} to ${show(h.upper)}: ${h.count} records`}><div style={{height:`${100*h.count/max}%`}}/></div>)}</div><p className="muted">{result.histogram.length} bins · Hover over a bar to view its interval and frequency.</p><p className="muted">{result.note}</p></>}
    </section>
    <section><h3>Worksheet relationship check</h3><p className="muted">Check whether keys match between two worksheets in this workbook. This is a validation aid, not an automatic merge.</p>
      <div className="advanced-fields"><label>First worksheet<select value={left} onChange={e=>setLeft(e.target.value)}>{sheets.map(s=><option key={s}>{s}</option>)}</select></label><label>Key from first worksheet<select value={leftKey} onChange={e=>setLeftKey(e.target.value)}>{leftColumns.map(c=><option key={c}>{c}</option>)}</select></label><label>Second worksheet<select value={right} onChange={e=>setRight(e.target.value)}>{sheets.map(s=><option key={s}>{s}</option>)}</select></label><label>Key from second worksheet<select value={rightKey} onChange={e=>setRightKey(e.target.value)}>{rightColumns.map(c=><option key={c}>{c}</option>)}</select></label><button disabled={!leftKey||!rightKey||relBusy} onClick={()=>void runRelationship()}>{relBusy?'Checking…':'Check keys'}</button></div>
      {relError&&<p role="alert" className="advanced-error">{relError}</p>}
      {relationship&&<><div className="advanced-stats-grid"><article><span>First-sheet rows</span><strong>{show(relationship.left_rows)}</strong></article><article><span>Second-sheet rows</span><strong>{show(relationship.right_rows)}</strong></article><article><span>Matching distinct keys</span><strong>{show(relationship.matching_keys)}</strong></article><article><span>First-sheet duplicated keys</span><strong>{show(relationship.left_duplicate_keys)}</strong></article><article><span>Second-sheet duplicated keys</span><strong>{show(relationship.right_duplicate_keys)}</strong></article><article><span>Matched first-sheet rows</span><strong>{show(relationship.matching_left_rows)}</strong></article></div><p className="muted">{relationship.note}</p></>}
    </section>
  </div>
}
