import {useEffect,useRef,useState} from 'react'
import './ClassificationStudio.css'

type Metric = {n:number;event_n:number;non_event_n:number;accuracy?:number|null;precision?:number|null;recall?:number|null;specificity?:number|null;auc?:number|null;brier?:number|null;log_loss?:number|null;confusion:{tp:number;tn:number;fp:number;fn:number}}
type CurvePoint = {threshold:number;tpr:number|null;fpr:number|null}
type CalPoint = {bin:number;n:number;predicted:number;observed:number}
type Response = {status:'ok';algorithm:string;validation:string;outcome:string;n_total:number;n_training:number;n_test:number;threshold:number;training:Metric;testing:Metric;cross_validation?:{folds:number;accuracy?:number|null;auc?:number|null;brier?:number|null};roc:CurvePoint[];calibration:CalPoint[];diagnosis:string;warnings:string[]|string;interpretations:{simple:string;detailed:string};model_information:string}
const pct=(x?:number|null)=>typeof x==='number'&&Number.isFinite(x)?`${(x*100).toFixed(1)}%`:'Unavailable'
const num=(x?:number|null,d=3)=>typeof x==='number'&&Number.isFinite(x)?x.toFixed(d):'Unavailable'
const algos=[{id:'logistic',name:'Logistic Regression',help:'Interpretable associations and estimated probabilities (R glm).'},
  {id:'tree',name:'Decision Tree',help:'Readable decision rules (R rpart).'},
  {id:'forest',name:'Random Forest',help:'Ensemble prediction; requires optional R ranger package.'},
  {id:'xgboost',name:'XGBoost',help:'Boosted trees; requires optional R xgboost package.'}]
async function runClassification(file:File,sheet:string,options:Record<string,unknown>,signal:AbortSignal):Promise<Response>{
  const bytes=new Uint8Array(await file.arrayBuffer());let binary=''
  for(let i=0;i<bytes.length;i+=16384)binary+=String.fromCharCode(...bytes.subarray(i,i+16384))
  const response=await fetch('/api/excel/classification-v1',{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:JSON.stringify({workbook:btoa(binary),sheet,options}),signal})
  const raw=await response.text();let json:Record<string,unknown>
  try{json=JSON.parse(raw)}catch{throw new Error(`The R model validation API returned a non-JSON response (HTTP ${response.status}). Check the R terminal.`)}
  if(!response.ok||json.status!=='ok')throw new Error(String(json.message||`Model validation failed (HTTP ${response.status})`))
  return json as Response
}
function LineGraph({points,kind}:{points:{x:number;y:number}[];kind:'roc'|'calibration'}){
  const x = (v: number): number => 34 + v * 262, y = (v: number): number => 178 - v * 150
  const valid=points.filter(p=>Number.isFinite(p.x)&&Number.isFinite(p.y)).sort((a,b)=>a.x-b.x)
  const path=valid.map((p,i)=>`${i===0?'M':'L'}${x(p.x).toFixed(1)},${y(p.y).toFixed(1)}`).join(' ')
  return <svg viewBox="0 0 314 211" role="img" aria-label={kind==='roc'?'ROC curve, test set':'Probability calibration, test set'} className="sr12-svg">
    {[0,.25,.5,.75,1].map(v=><g key={v}><line x1={x(v)} x2={x(v)} y1="28" y2="178" stroke="currentColor" opacity=".07"/><line x1="34" x2="296" y1={y(v)} y2={y(v)} stroke="currentColor" opacity=".07"/><text x={x(v)} y="195" fontSize="9" textAnchor="middle" fill="currentColor">{v.toFixed(2)}</text></g>)}
    <line x1="34" y1="28" x2="34" y2="178" stroke="currentColor" opacity=".5"/><line x1="34" y1="178" x2="296" y2="178" stroke="currentColor" opacity=".5"/>
    <line x1={x(0)} y1={y(0)} x2={x(1)} y2={y(1)} stroke="currentColor" strokeDasharray="4 4" opacity=".4"/>
    {kind==='roc'?<path d={path} stroke="#0d9488" strokeWidth="2.5" fill="none"/>:valid.map((p,i)=><circle key={i} cx={x(p.x)} cy={y(p.y)} r="4" fill="#0d9488"><title>Predicted {pct(p.x)} · observed {pct(p.y)}</title></circle>)}
    <text x="165" y="208" fontSize="10" textAnchor="middle" fill="currentColor">{kind==='roc'?'False positive rate':'Average predicted probability'}</text>
    <text x="8" y="20" fontSize="10" fill="currentColor">{kind==='roc'?'True positive rate':'Observed event fraction'}</text>
  </svg>
}
export default function ClassificationStudio({file,sheet,outcome,predictors,columns,embedded=false}:{file:File;sheet:string;outcome:string;predictors:string[];columns:{name:string;type:string}[];embedded?:boolean}){
  const [open,setOpen]=useState(embedded),[algorithm,setAlgorithm]=useState('logistic')
  const [validation,setValidation]=useState('holdout'),[fraction,setFraction]=useState('0.80')
  const [folds,setFolds]=useState('5'),[threshold,setThreshold]=useState('0.50'),[seed,setSeed]=useState('42')
  const [partition,setPartition]=useState('')
  const [busy,setBusy]=useState(false),[error,setError]=useState(''),[result,setResult]=useState<Response|null>(null)
  const controller=useRef<AbortController|null>(null)
  useEffect(()=>{controller.current?.abort();setResult(null);setError('')},[file,sheet,outcome,predictors.join(','),algorithm,validation,partition,fraction,folds,threshold,seed])
  useEffect(()=>()=>controller.current?.abort(),[])
  async function run(){
    if(!outcome||!predictors.length){setError('Choose a binary outcome (Y) and independent predictors (X) above.');return}
    if((validation==='time'||validation==='grouped')&&!partition){setError('Choose the time or group column for this split.');return}
    controller.current?.abort();const c=new AbortController();controller.current=c;setBusy(true);setError('');setResult(null)
    try{const data=await runClassification(file,sheet,{outcome,predictors,algorithm,validation,time_column:validation==='time'?partition:undefined,group_column:validation==='grouped'?partition:undefined,train_fraction:Number(fraction),folds:Number(folds),threshold:Number(threshold),seed:Number(seed)},c.signal);setResult(data)}
    catch(e){if(!c.signal.aborted)setError(e instanceof Error?e.message:'Classification evaluation failed.')}
    finally{if(controller.current===c)setBusy(false)}
  }
  const warnings=result?Array.isArray(result.warnings)?result.warnings:typeof result.warnings==='string'?[result.warnings]:[]:[]
  return <section className="sr12-classification">
    {!embedded&&<button type="button" className="sr12-header" onClick={()=>setOpen(v=>!v)} aria-expanded={open}>
      <span><strong>Classification models &amp; validation</strong><small>Compare algorithms, test accuracy, ROC/AUC and possible overfitting</small></span><b aria-hidden="true">{open?'−':'+'}</b>
    </button>}
    {(embedded||open)&&<div className="sr12-body">
      <p className="sr12-context">These are <strong>out-of-sample evaluation tools</strong>, separate from the regression coefficient significance tests above. Outcome: <strong>{outcome||'Not selected'}</strong>; predictors: <strong>{predictors.length?predictors.join(', '):'None selected'}</strong>.</p>
      <div className="sr12-grid">
        <label>Classification algorithm<select value={algorithm} onChange={e=>setAlgorithm(e.target.value)}>{algos.map(a=><option key={a.id} value={a.id}>{a.name}</option>)}</select></label>
        <label>Validation method<select value={validation} onChange={e=>setValidation(e.target.value)}><option value="holdout">Stratified train/test split</option><option value="cv">Train/test + stratified K-fold CV on training data</option><option value="time">Chronological train/test split (time column)</option><option value="grouped">Grouped train/test split (group ID)</option></select></label>
        {(validation==='time'||validation==='grouped')&&<label>{validation==='time'?'Time / year column':'Group / household identifier'}<select value={partition} onChange={e=>setPartition(e.target.value)}><option value="">Select column</option>{columns.filter(c=>c.name!==outcome&&(validation==='time'||!predictors.includes(c.name))).map(c=><option key={c.name} value={c.name}>{c.name}</option>)}</select></label>}
        <label>Training share<select value={fraction} onChange={e=>setFraction(e.target.value)}><option value="0.70">70% training / 30% test</option><option value="0.80">80% training / 20% test</option><option value="0.90">90% training / 10% test</option></select></label>
        {validation==='cv'&&<label>CV folds<select value={folds} onChange={e=>setFolds(e.target.value)}><option value="3">3 folds</option><option value="5">5 folds</option></select></label>}
        <label>Positive class threshold<input type="number" min="0.01" max="0.99" step="0.05" value={threshold} onChange={e=>setThreshold(e.target.value)}/></label>
        <label>Random seed<input type="number" min="0" max="999999" step="1" value={seed} onChange={e=>setSeed(e.target.value)}/></label>
      </div>
      <p className="sr12-muted">{algos.find(a=>a.id===algorithm)?.help} Rows with missing values are excluded. Use stratified splits for independent records, grouped splits to keep related entities together, or chronological splits for time-indexed observations. Preprocessing for each model is fitted using training rows only. Some splits can fail if a class is absent.</p>
      <div className="sr12-actions"><button type="button" className="sr6-primary" disabled={busy} onClick={()=>void run()}>{busy?'Training & evaluating…':'Train & validate model'}</button>{busy&&<button type="button" className="sr6-light-btn" onClick={()=>{controller.current?.abort();setBusy(false)}}>Cancel</button>}</div>
      {error&&<p role="alert" className="sr12-error">{error}</p>}
      {result&&<div className="sr12-results">
        <h4>{algos.find(a=>a.id===result.algorithm)?.name} — validation results</h4>
        <p className="sr12-muted">Training n = {result.n_training.toLocaleString()} · Held-out test n = {result.n_test.toLocaleString()} · Classification threshold = {num(result.threshold,2)}</p>
        <div className="sr12-metrics">{[
          ['Test accuracy',pct(result.testing.accuracy)],['ROC AUC',num(result.testing.auc)],['Precision',pct(result.testing.precision)],
          ['Recall / sensitivity',pct(result.testing.recall)],['Specificity',pct(result.testing.specificity)],['Brier score',num(result.testing.brier)]
        ].map(([name,value])=><div key={name}><small>{name}</small><strong>{value}</strong></div>)}</div>
        <div className="sr12-two">
          <div><h5>Confusion matrix · test observations</h5><table><thead><tr><th>Actual ↓ / Predicted →</th><th>0</th><th>1</th></tr></thead><tbody><tr><th>Actual 0</th><td>{result.testing.confusion.tn}</td><td>{result.testing.confusion.fp}</td></tr><tr><th>Actual 1</th><td>{result.testing.confusion.fn}</td><td>{result.testing.confusion.tp}</td></tr></tbody></table><p className="sr12-muted">Class 1 is the selected event. Class 0 is the non-event. Change the threshold to see how classification metrics change.</p></div>
          <div><h5>Training vs test</h5><table><thead><tr><th>Metric</th><th>Train</th><th>Test</th></tr></thead><tbody><tr><td>Accuracy</td><td>{pct(result.training.accuracy)}</td><td>{pct(result.testing.accuracy)}</td></tr><tr><td>ROC AUC</td><td>{num(result.training.auc)}</td><td>{num(result.testing.auc)}</td></tr><tr><td>Log loss</td><td>{num(result.training.log_loss)}</td><td>{num(result.testing.log_loss)}</td></tr></tbody></table><strong>{result.diagnosis}</strong></div>
        </div>
        {result.cross_validation&&<p className="sr12-cv"><strong>Stratified CV on training data ({result.cross_validation.folds} folds):</strong> mean accuracy {pct(result.cross_validation.accuracy)}, mean AUC {num(result.cross_validation.auc)}, mean Brier {num(result.cross_validation.brier)}. The test set is separate from these folds.</p>}
        <div className="sr12-two"><div><h5>ROC curve · held-out test</h5><LineGraph kind="roc" points={(Array.isArray(result.roc)?result.roc:[]).filter(p=>p.fpr!=null&&p.tpr!=null).map(p=>({x:p.fpr!,y:p.tpr!}))}/></div><div><h5>Probability calibration · held-out test</h5><LineGraph kind="calibration" points={(Array.isArray(result.calibration)?result.calibration:[]).map(p=>({x:p.predicted,y:p.observed}))}/><p className="sr12-muted">Each point summarizes a probability bin; sparse bins can be unreliable.</p></div></div>
        <div className="sr12-summary"><strong>Simple explanation</strong><p>{result.interpretations.simple}</p></div>
        <details><summary>Detailed interpretation, model information &amp; limitations</summary><p>{result.interpretations.detailed}</p><p><strong>Algorithm:</strong> {result.model_information}</p><p>Overfitting is a possibility when training performance is markedly better than holdout performance. No single diagnostic proves or rules out overfitting.</p></details>
        {warnings.map((w,i)=><p key={i} className="sr12-warning">{w}</p>)}
      </div>}
    </div>}
  </section>
}
