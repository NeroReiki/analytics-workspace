import {useEffect,useRef,useState,type ReactNode} from 'react'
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
type HelpItem = {title:string;description:string;guidance?:string}
const settingHelp:Record<string,HelpItem>={
  algorithm:{title:'Classification algorithm',description:'The learning method used to predict class 0 or class 1. Logistic Regression fits a probability model; Decision Tree makes branching rules; Random Forest averages many trees; XGBoost combines boosted trees.',guidance:'Start with Logistic Regression as an interpretable baseline. Compare tree models if you expect nonlinear patterns. Choose based on held-out performance, stability and explainability, not the algorithm name.'},
  validation:{title:'Validation method',description:'How the model is evaluated on records not used to train it. Stratified holdout keeps roughly the same class balance in train and test. K-fold CV assesses training stability while preserving a separate test set. Chronological split trains on earlier records; grouped split keeps related records together.',guidance:'Independent rows: stratified holdout or stratified CV. Repeated observations for the same person/household: grouped split. Future prediction from past data: chronological split. Avoid random splits that leak information.'},
  fraction:{title:'Training share',description:'The proportion of usable rows allocated to learning the model; the remaining rows form the held-out test set. For example, 80/20 means 80% train and 20% test.',guidance:'80/20 is a reasonable starting point. 70/30 gives a larger test set; 90/10 gives more training rows but less precise test metrics. Ensure both classes are adequately represented in each set.'},
  threshold:{title:'Positive class threshold',description:'Predicted probabilities at or above this cut-off are classified as class 1; lower values are classified as class 0. A 0.50 threshold means predicting class 1 when the estimated probability is at least 50%.',guidance:'Lowering the threshold usually increases recall but also false positives; raising it usually increases precision/specificity but can miss more positives. Select based on the cost of each error and validate the choice without tuning on the final test set.'},
  seed:{title:'Random seed',description:'A fixed number used to reproduce randomized data partitions and stochastic procedures.',guidance:'Keep the same seed when comparing algorithms so the random split is repeatable. A different seed is not automatically a better model.'},
  folds:{title:'Cross-validation folds',description:'The training partition is divided into K folds. Each fold serves as a validation fold once, with the others used for fitting. The held-out test set stays separate.',guidance:'Five folds is a good general default. Choose fewer folds if data are small or training is expensive; ensure each fold includes enough class 0 and class 1 cases.'},
  partition:{title:'Split identifier',description:'For chronological validation choose a date/year column; for grouped validation choose an identifier shared by related observations.',guidance:'Use the column that reflects how predictions will be made in real life; group IDs must represent the true entities to keep separate.'}
}
const metricHelp:Record<string,HelpItem>={
  'Test accuracy':{title:'Test accuracy',description:'The share of held-out observations classified correctly: (TP + TN) / all test observations.',guidance:'Higher is better, but accuracy can be misleading with imbalanced outcomes. Compare to a majority-class baseline and inspect recall and precision.'},
  'ROC AUC':{title:'ROC AUC',description:'A threshold-independent summary of how well the model ranks class 1 above class 0. AUC 0.5 is chance-level ranking; 1.0 is perfect ranking.',guidance:'Higher is better. An AUC of 0.825 indicates reasonably good ranking on this held-out sample, but it does not say the predicted probabilities are well calibrated.'},
  'Precision':{title:'Precision',description:'Of all cases predicted as class 1, the fraction that really are class 1: TP / (TP + FP).',guidance:'Higher is preferable when false alarms (false positives) are costly. Interpret together with recall and class prevalence.'},
  'Recall / sensitivity':{title:'Recall / sensitivity',description:'Of all actual class 1 cases, the fraction the model detects: TP / (TP + FN).',guidance:'Higher is preferable when missing a positive case (false negative) is costly. Higher recall may reduce precision.'},
  'Specificity':{title:'Specificity',description:'Of all actual class 0 cases, the fraction correctly classified as class 0: TN / (TN + FP).',guidance:'Higher is preferable when correctly ruling out negatives matters or false positives are costly.'},
  'Brier score':{title:'Brier score',description:'The mean squared difference between each predicted probability and the observed outcome (0 or 1). For binary outcomes, 0 is perfect.',guidance:'Lower is better. Check against a baseline predictor using the overall event rate; use the calibration plot too. Brier score is affected by event prevalence.'}
}
function HelpDisclosure({item}:{item:HelpItem}){
  return <details className="sr12-help"><summary aria-label={`Explain ${item.title}`} title={`Explain ${item.title}`}><span aria-hidden="true">ⓘ</span> What does this mean?</summary><div className="sr12-help-content"><p>{item.description}</p>{item.guidance&&<p><strong>How to use it:</strong> {item.guidance}</p>}</div></details>
}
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
export default function ClassificationStudio({file,sheet,outcome,predictors,columns,embedded=false,children}:{file:File;sheet:string;outcome:string;predictors:string[];columns:{name:string;type:string}[];embedded?:boolean;children?:ReactNode}){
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
      <p className="sr12-context">Train and evaluate a <strong>binary classification model</strong> with a held-out test set. Statistical GLM coefficient inference is available below when Logistic Regression is selected. Outcome: <strong>{outcome||'Not selected'}</strong>; predictors: <strong>{predictors.length?predictors.join(', '):'None selected'}</strong>.</p>
      <div className="sr15-flow-heading"><span className="sr15-flow-index">3</span><div><h3>Train and evaluate a classification model</h3><p>Choose one algorithm. Your performance results will match that algorithm.</p></div></div>
      <div className="sr12-grid">
        <div className="sr12-field"><label htmlFor="sr12-algorithm">Classification algorithm</label><select id="sr12-algorithm" value={algorithm} onChange={e=>setAlgorithm(e.target.value)}>{algos.map(a=><option key={a.id} value={a.id}>{a.name}</option>)}</select><HelpDisclosure item={settingHelp.algorithm}/></div>
        <div className="sr12-field"><label htmlFor="sr12-validation">Validation method</label><select id="sr12-validation" value={validation} onChange={e=>setValidation(e.target.value)}><option value="holdout">Stratified train/test split</option><option value="cv">Train/test + stratified K-fold CV on training data</option><option value="time">Chronological train/test split (time column)</option><option value="grouped">Grouped train/test split (group ID)</option></select><HelpDisclosure item={settingHelp.validation}/></div>
        {(validation==='time'||validation==='grouped')&&<div className="sr12-field"><label htmlFor="sr12-partition">{validation==='time'?'Time / year column':'Group / household identifier'}</label><select id="sr12-partition" value={partition} onChange={e=>setPartition(e.target.value)}><option value="">Select column</option>{columns.filter(c=>c.name!==outcome&&(validation==='time'||!predictors.includes(c.name))).map(c=><option key={c.name} value={c.name}>{c.name}</option>)}</select><HelpDisclosure item={settingHelp.partition}/></div>}
        <div className="sr12-field"><label htmlFor="sr12-fraction">Training share</label><select id="sr12-fraction" value={fraction} onChange={e=>setFraction(e.target.value)}><option value="0.70">70% training / 30% test</option><option value="0.80">80% training / 20% test</option><option value="0.90">90% training / 10% test</option></select><HelpDisclosure item={settingHelp.fraction}/></div>
        {validation==='cv'&&<div className="sr12-field"><label htmlFor="sr12-folds">CV folds</label><select id="sr12-folds" value={folds} onChange={e=>setFolds(e.target.value)}><option value="3">3 folds</option><option value="5">5 folds</option></select><HelpDisclosure item={settingHelp.folds}/></div>}
        <div className="sr12-field"><label htmlFor="sr12-threshold">Positive class threshold</label><input id="sr12-threshold" type="number" min="0.01" max="0.99" step="0.05" value={threshold} onChange={e=>setThreshold(e.target.value)}/><HelpDisclosure item={settingHelp.threshold}/></div>
        <div className="sr12-field"><label htmlFor="sr12-seed">Random seed</label><input id="sr12-seed" type="number" min="0" max="999999" step="1" value={seed} onChange={e=>setSeed(e.target.value)}/><HelpDisclosure item={settingHelp.seed}/></div>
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
        ].map(([name,value])=><div key={name} className="sr12-metric-card"><small>{name}</small><strong>{value}</strong>{metricHelp[name]&&<HelpDisclosure item={metricHelp[name]}/>}</div>)}</div>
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
      {algorithm==='logistic'&&children&&<details className="sr15-inference">
        <summary><strong>Optional: Statistical interpretation of Logistic Regression (GLM)</strong><span>Coefficients, odds ratios, significance tests and model equation</span></summary>
        <div className="sr15-inference-body">
          <p className="sr15-inference-note">This is a separate, full-data GLM inference fit for studying predictor relationships. The classifier above uses a training/test split for out-of-sample evaluation. The two fits may produce different estimates because they use different observations.</p>
          {children}
        </div>
      </details>}
    </div>}
  </section>
}
