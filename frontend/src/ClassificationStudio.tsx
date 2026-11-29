import {referenceBytes} from './datasetStorage'
import { repairReportEncoding } from './reportEncoding'
import {useEffect,useRef,useState,type ReactNode} from 'react'
import './ClassificationStudio.css'

type Metric = {n:number;event_n:number;non_event_n:number;accuracy?:number|null;precision?:number|null;recall?:number|null;specificity?:number|null;auc?:number|null;brier?:number|null;log_loss?:number|null;confusion:{tp:number;tn:number;fp:number;fn:number}}
type CurvePoint = {threshold:number;tpr:number|null;fpr:number|null}
type CalPoint = {bin:number;n:number;predicted:number;observed:number}
type FieldSpec={name:string;type:'categorical'|'numeric';levels?:string[]|null;min?:number|null;max?:number|null}
type Coefficient={term:string;estimate:number|null;odds_ratio:number|null;p_value:number|null;confidence_lower:number|null;confidence_upper:number|null}
type Importance={feature:string;value:number|null}
type ReductionProposal={available:boolean;method:string;alpha?:number|null;predictors:string[]|string;excluded:string[]|string;scores?:{predictor:string;p_value?:number|null;importance?:number|null}[];reason:string;caution:string}
const asNames=(v:string[]|string|undefined|null)=>Array.isArray(v)?v:(typeof v==='string'&&v?[v]:[])
const significanceLabel=(p?:number|null,alpha=.05)=>p==null||!Number.isFinite(p)?'Not estimable':p<=alpha?'Significant':'Not significant'
const pDisplay=(p?:number|null)=>p==null||!Number.isFinite(p)?'Unavailable':p<.001?'<0.001':p.toFixed(3)
type Response = {status:'ok';algorithm:string;validation:string;outcome:string;predictors:string[];predictor_schema:FieldSpec[];coefficients?:Coefficient[];feature_importance?:Importance[];reduction_proposal?:ReductionProposal;n_total:number;n_training:number;n_test:number;threshold:number;training:Metric;testing:Metric;cross_validation?:{folds:number;accuracy?:number|null;auc?:number|null;brier?:number|null};roc:CurvePoint[];calibration:CalPoint[];diagnosis:string;warnings:string[]|string;interpretations:{simple:string;detailed:string};model_information:string}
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
  const bytes=await referenceBytes(file,signal);let binary=''
  for(let i=0;i<bytes.length;i+=16384)binary+=String.fromCharCode(...bytes.subarray(i,i+16384))
  const response=await fetch('/api/excel/classification-v1',{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:JSON.stringify({workbook:btoa(binary),sheet,options}),signal})
  const raw=await response.text();let json:Record<string,unknown>
  try{json=repairReportEncoding(JSON.parse(raw)) as Record<string,unknown>}catch{throw new Error(`The R model validation API returned a non-JSON response (HTTP ${response.status}). Check the R terminal.`)}
  if(!response.ok||json.status!=='ok')throw new Error(String(json.message||`Model validation failed (HTTP ${response.status})`))
  return json as Response
}
type CompareResponse={selection?:ReductionProposal;status:'ok';algorithm:string;original:{predictors:string[];training:Metric;testing:Metric};reduced:{predictors:string[];training:Metric;testing:Metric};note:string}
type ScoreRow={row:number;probability_1:number|null;probability_0:number|null;predicted_class:number|null;status:string}
type PredictResponse={status:'ok';algorithm:string;model_version:string;predictors:string[];threshold:number;predictions:ScoreRow[];input_columns?:string[];input_rows?:Record<string,string|null>[];warnings:string[];evaluation:Metric;note:string}
const csvEscape=(v:unknown)=>{const t=v==null?'':String(v);return /[\",\r\n]/.test(t)?`\"${t.replace(/\"/g,'\"\"')}\"`:t}
function downloadCsv(filename:string,rows:(string|number|null|undefined)[][]){
  const body='\uFEFF'+rows.map(r=>r.map(csvEscape).join(',')).join('\r\n')
  const url=URL.createObjectURL(new Blob([body],{type:'text/csv;charset=utf-8'}))
  const a=document.createElement('a');a.href=url;a.download=filename;a.click()
  setTimeout(()=>URL.revokeObjectURL(url),2000)
}
async function runWorkflow(file:File,sheet:string,options:Record<string,unknown>,action:'compare'|'predict',signal:AbortSignal,extras:Record<string,unknown>={}){
  const bytes=await referenceBytes(file,signal);let binary=''
  for(let i=0;i<bytes.length;i+=16384)binary+=String.fromCharCode(...bytes.subarray(i,i+16384))
  const response=await fetch('/api/excel/classification-workflow-v1',{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:JSON.stringify({workbook:btoa(binary),sheet,options,action,...extras}),signal})
  const body=await response.text();let json:Record<string,unknown>
  try{json=repairReportEncoding(JSON.parse(body)) as Record<string,unknown>}catch{throw new Error(`Workflow API did not return JSON (HTTP ${response.status}). Restart the updated R backend.`)}
  if(!response.ok||json.status!=='ok')throw new Error(String(json.message||`Workflow API error (HTTP ${response.status})`))
  return json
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
export default function ClassificationStudio({file,sheet,outcome,predictors,columns,embedded=false}:{file:File;sheet:string;outcome:string;predictors:string[];columns:{name:string;type:string}[];embedded?:boolean;children?:ReactNode}){
  const [open,setOpen]=useState(embedded),[algorithm,setAlgorithm]=useState('logistic')
  const [validation,setValidation]=useState('holdout'),[fraction,setFraction]=useState('0.80')
  const [folds,setFolds]=useState('5'),[threshold,setThreshold]=useState('0.50'),[seed,setSeed]=useState('42')
  const [partition,setPartition]=useState('')
  const [stage,setStage]=useState<'train'|'evaluate'|'interpret'|'predict'|'export'>('train')
  const [compare,setCompare]=useState<CompareResponse|null>(null)
  const [modelVersion,setModelVersion]=useState<'original'|'reduced'>('original')
  const [manual,setManual]=useState<Record<string,string>>({})
  const [batchFile,setBatchFile]=useState<File|null>(null)
  const [score,setScore]=useState<PredictResponse|null>(null)
  const [scoreMode,setScoreMode]=useState<'manual'|'batch'>('manual')
  const [working,setWorking]=useState(false)
  const [busy,setBusy]=useState(false),[error,setError]=useState(''),[result,setResult]=useState<Response|null>(null)
  const controller=useRef<AbortController|null>(null)
  useEffect(()=>{controller.current?.abort();setResult(null);setCompare(null);setScore(null);setModelVersion('original');setStage('train');setError('')},[file,sheet,outcome,predictors.join(','),algorithm,validation,partition,fraction,folds,threshold,seed])
  useEffect(()=>()=>controller.current?.abort(),[])
  async function run(){
    if(!outcome||!predictors.length){setError('Choose a binary outcome (Y) and independent predictors (X) above.');return}
    if((validation==='time'||validation==='grouped')&&!partition){setError('Choose the time or group column for this split.');return}
    controller.current?.abort();const c=new AbortController();controller.current=c;setBusy(true);setError('');setResult(null);setCompare(null);setScore(null);setModelVersion('original')
    try{const data=await runClassification(file,sheet,{outcome,predictors,algorithm,validation,time_column:validation==='time'?partition:undefined,group_column:validation==='grouped'?partition:undefined,train_fraction:Number(fraction),folds:Number(folds),threshold:Number(threshold),seed:Number(seed)},c.signal);setResult(data);setStage('evaluate')}
    catch(e){if(!c.signal.aborted)setError(e instanceof Error?e.message:'Classification evaluation failed.')}
    finally{if(controller.current===c)setBusy(false)}
  }
  const options={outcome,predictors,algorithm,validation,time_column:validation==='time'?partition:undefined,group_column:validation==='grouped'?partition:undefined,train_fraction:Number(fraction),folds:Number(folds),threshold:Number(threshold),seed:Number(seed)}
  const [workflowError,setWorkflowError]=useState('')
  const schema=result?Array.isArray(result.predictor_schema)?result.predictor_schema:[result.predictor_schema].filter(Boolean) as FieldSpec[]:[]
  const proposed=result?.reduction_proposal
  const reduced=asNames(proposed?.predictors)
  const chosen=result?(modelVersion==='reduced'&&compare?asNames(compare.reduced.predictors):asNames(result.predictors)):[]
  async function trainReduced(){
    if(!result||!proposed?.available||!reduced.length){setWorkflowError(proposed?.reason||'No automatic reduced model is available.');return}
    const c=new AbortController();controller.current=c;setWorking(true);setWorkflowError('');setCompare(null);setScore(null)
    try{const data=await runWorkflow(file,sheet,{...options,model_version:'reduced',reduction_mode:'automatic'},'compare',c.signal) as unknown as CompareResponse;setCompare(data);setModelVersion('reduced')}
    catch(e){if(!c.signal.aborted)setWorkflowError(e instanceof Error?e.message:'Reduced fit failed.')}
    finally{setWorking(false)}
  }
  async function predict(){
    if(!result)return
    if(modelVersion==='reduced'&&!compare){setWorkflowError('Evaluate the reduced model before generating its predictions.');return}
    const c=new AbortController();controller.current=c;setWorking(true);setWorkflowError('');setScore(null)
    const spec={...options,model_version:modelVersion,reduction_mode:'automatic'}
    try{
      const extras:Record<string,unknown>={}
      if(scoreMode==='manual'){extras.prediction_rows=[Object.fromEntries(chosen.map(n=>[n,manual[n]??'']))]}
      else{
        if(!batchFile)throw new Error('Choose a CSV file containing the predictor columns.')
        if(!/\.csv$/i.test(batchFile.name))throw new Error('Batch prediction currently accepts CSV only.')
        extras.prediction_csv=await batchFile.text()
      }
      const data=await runWorkflow(file,sheet,spec,'predict',c.signal,extras) as unknown as PredictResponse
      setScore(data)
    }catch(e){if(!c.signal.aborted)setWorkflowError(e instanceof Error?e.message:'Prediction failed.')}
    finally{setWorking(false)}
  }
  function exportPredictions(){
    if(!score)return
    downloadCsv('statstudio_'+score.algorithm+'_'+score.model_version+'_predictions.csv',[
      ['row',...(score.input_columns||[]),'probability_class_0','probability_class_1','predicted_class','status'],
      ...score.predictions.map((r,i)=>[r.row,...(score.input_columns||[]).map(n=>score.input_rows?.[i]?.[n]??null),r.probability_0,r.probability_1,r.predicted_class,r.status])
    ])
  }
  function exportEvaluation(){
    if(!result)return
    const chosenMetrics=modelVersion==='reduced'&&compare?compare.reduced.testing:result.testing
    downloadCsv('statstudio_'+result.algorithm+'_'+modelVersion+'_evaluation.csv',[
      ['field','value'],['algorithm',result.algorithm],['model_version',modelVersion],
      ['outcome',result.outcome],['predictors',(modelVersion==='reduced'&&compare?asNames(compare.reduced.predictors):predictors).join('; ')],
      ['validation',result.validation],['training_n',result.n_training],['test_n',result.n_test],['threshold',result.threshold],
      ...(['accuracy','precision','recall','specificity','auc','brier','log_loss'] as const).map(k=>[k,chosenMetrics[k]])
    ])
  }
  const warnings=result?Array.isArray(result.warnings)?result.warnings:typeof result.warnings==='string'?[result.warnings]:[]:[]
  return <section className="sr12-classification">
    {!embedded&&<button type="button" className="sr12-header" onClick={()=>setOpen(v=>!v)} aria-expanded={open}>
      <span><strong>Classification models &amp; validation</strong><small>Compare algorithms, test accuracy, ROC/AUC and possible overfitting</small></span><b aria-hidden="true">{open?'−':'+'}</b>
    </button>}
    {(embedded||open)&&<div className="sr12-body">
      <p className="sr12-context">Train and evaluate a <strong>binary classification model</strong> with held-out testing. GLM coefficients appear directly in Interpret when Logistic Regression is selected. Proposed reduced models are configured in Predict. Outcome: <strong>{outcome||'Not selected'}</strong>; predictors: <strong>{predictors.length?predictors.join(', '):'None selected'}</strong>.</p>
      <nav className="sr20-workflow-nav" aria-label="Classification workflow">{([
        ['train','1. Train'],['evaluate','2. Evaluate'],['interpret','3. Interpret'],['predict','4. Predict'],['export','5. Export']
      ] as const).map(([id,label])=><button key={id} type="button" aria-current={stage===id?'step':undefined} className={stage===id?'active':''} disabled={id!=='train'&&!result} onClick={()=>{setStage(id);setWorkflowError('')}}>{label}</button>)}</nav>
      {stage==='train'&&<><div className="sr15-flow-heading"><span className="sr15-flow-index">1</span><div><h3>Train and evaluate a classification model</h3><p>Choose one algorithm. Your performance results will match that algorithm.</p></div></div>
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
      </>}
      {stage==='evaluate'&&result&&<div className="sr12-results">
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
      {stage==='interpret'&&result&&<div className="sr20-interpret">
        <h3>Interpret {algos.find(a=>a.id===result.algorithm)?.name}</h3>
        <p>{result.interpretations.simple}</p>
        {result.algorithm==='logistic'?<p>Logistic Regression uses fitted coefficients and odds ratios. The table below is from the actual training-partition model used for held-out evaluation; categorical terms are compared against their training reference category. Statistical significance is different from predictive usefulness.</p>
        :result.algorithm==='tree'?<p>A Decision Tree predicts by following a sequence of splitting rules. It does not have GLM-style coefficients or p-values.</p>
        :result.algorithm==='forest'?<p>Random Forest combines many trees. GLM coefficients and p-values do not apply. Its predictive quality is assessed using the evaluation results.</p>
        :<p>XGBoost combines boosted trees. GLM coefficients and p-values do not apply. Inspect validation metrics and the training/test gap.</p>}
        {result.algorithm==='logistic'&&!!result.coefficients?.length&&<section className="sr20-reduce"><h4>Model coefficients · fitted training model</h4><p>These estimates come from the training-partition Logistic Regression used for held-out evaluation. Odds ratios describe fitted associations, while statistical significance is not the same as predictive importance.</p>
          <div className="sr20-table-scroll"><table><thead><tr><th>Term</th><th>Coefficient</th><th>Odds ratio</th><th>p-value</th><th>Statistical significance (α = 0.05)</th><th>Approx. OR 95% CI</th></tr></thead><tbody>{result.coefficients.map(c=><tr key={c.term}><td>{c.term}</td><td>{num(c.estimate)}</td><td>{num(c.odds_ratio)}</td><td>{pDisplay(c.p_value)}</td><td className={significanceLabel(c.p_value)==='Significant'?'sr20-significant':''}>{significanceLabel(c.p_value)}</td><td>{num(c.confidence_lower)} – {num(c.confidence_upper)}</td></tr>)}</tbody></table></div>
          <p className="sr20-significance-summary">{result.coefficients.filter(c=>c.term!=='(Intercept)'&&significanceLabel(c.p_value)==='Significant').length} significant coefficient terms · {result.coefficients.filter(c=>c.term!=='(Intercept)'&&significanceLabel(c.p_value)==='Not significant').length} not significant · α = 0.05 (intercept excluded). These counts are coefficient terms, not necessarily complete categorical predictors.</p>
          <p className="sr12-muted">Training-model Wald p-values and approximate confidence intervals can be unreliable with sparse categories or separation. The reduced-model recommendation uses whole-predictor likelihood-ratio tests on training data, so it may differ from individual coefficient statuses. Non-significance is not evidence that a variable is predictively useless.</p></section>}
        {result.algorithm!=='logistic'&&<section className="sr20-reduce"><h4>Feature importance · {algos.find(a=>a.id===result.algorithm)?.name}</h4>
          {result.feature_importance?.length?<><p>These model-specific importance values are not GLM coefficients. Values from different algorithms should not be compared directly.</p><div className="sr20-importance-list">{result.feature_importance.map((v,i)=><div key={i}><span>{v.feature}</span><strong>{num(v.value,4)}</strong></div>)}</div></>
          :<p>Feature importance is unavailable for this fitted model. Model evaluation remains available in Evaluate.</p>}</section>}
        <details><summary>Detailed model explanation and limitations</summary><p>{result.interpretations.detailed}</p><p>{result.model_information}</p></details>

      </div>}
      {stage==='predict'&&result&&<div className="sr20-predict">
        <h3>Predict with {algos.find(a=>a.id===result.algorithm)?.name}</h3>
        <p>The selected trained algorithm, not a substitute GLM, generates these probabilities. A reduced model must be fitted and evaluated first.</p>
        <section className="sr20-reduce sr20-auto-reduce">
          <h4>Choose a model for prediction</h4>
          <div className="sr20-version-picker">
            <label><input type="radio" checked={modelVersion==='original'} onChange={()=>{setModelVersion('original');setScore(null);setWorkflowError('')}}/> <strong>Original model</strong> — all {predictors.length} originally selected predictors</label>
            <label><input type="radio" checked={modelVersion==='reduced'} disabled={working||!proposed?.available} onChange={()=>{setScore(null);setWorkflowError('');if(compare)setModelVersion('reduced');else void trainReduced()}}/> <strong>Reduced model</strong> — {proposed?.available?`${reduced.length} automatically proposed predictors`:'not available for this training fit'} {working?'(fitting and validating…)':''}</label>
          </div>
          <div className="sr20-reduction-details">
            <p><strong>How the reduced model is chosen:</strong> {proposed?.method||'Train a model first.'}</p>
            <p><strong>Recommended predictors:</strong> {proposed?.available?reduced.join(', '):'Unavailable'}</p>
            {proposed?.available&&<p><strong>Excluded from proposal:</strong> {asNames(proposed.excluded).join(', ')}</p>}
            <p className="sr12-muted">{proposed?.reason}</p>
            {proposed?.available&&<p className="sr12-muted">The proposal is created using <strong>training data only</strong>. Selecting Reduced refits the same algorithm and compares its separate test results. Do not repeatedly tune predictor selection on the held-out test set.</p>}
          </div>
          {compare&&<div className="sr20-table-scroll"><h4>Original vs reduced — evaluation on the same held-out records</h4><table><thead><tr><th>Metric</th><th>Original</th><th>Reduced</th></tr></thead><tbody>
            <tr><td>Predictors</td><td>{asNames(compare.original.predictors).join(', ')}</td><td>{asNames(compare.reduced.predictors).join(', ')}</td></tr>
            <tr><td>Accuracy</td><td>{pct(compare.original.testing.accuracy)}</td><td>{pct(compare.reduced.testing.accuracy)}</td></tr>
            <tr><td>ROC AUC</td><td>{num(compare.original.testing.auc)}</td><td>{num(compare.reduced.testing.auc)}</td></tr>
            <tr><td>Precision</td><td>{pct(compare.original.testing.precision)}</td><td>{pct(compare.reduced.testing.precision)}</td></tr>
            <tr><td>Recall</td><td>{pct(compare.original.testing.recall)}</td><td>{pct(compare.reduced.testing.recall)}</td></tr>
            <tr><td>Specificity</td><td>{pct(compare.original.testing.specificity)}</td><td>{pct(compare.reduced.testing.specificity)}</td></tr>
            <tr><td>Brier score</td><td>{num(compare.original.testing.brier)}</td><td>{num(compare.reduced.testing.brier)}</td></tr>
          </tbody></table><p className="sr12-muted">{compare.note}</p></div>}
        </section>
        <div className="sr20-score-tabs"><button type="button" className={scoreMode==='manual'?'active':''} onClick={()=>{setScoreMode('manual');setScore(null)}}>Single observation</button><button type="button" className={scoreMode==='batch'?'active':''} onClick={()=>{setScoreMode('batch');setScore(null)}}>Batch CSV</button></div>
        {scoreMode==='manual'?<div className="sr12-grid">{schema.filter(sp=>chosen.includes(sp.name)).map(sp=><div key={sp.name} className="sr12-field"><label htmlFor={'sr20-input-'+sp.name}>{sp.name}</label>
          {sp.type==='categorical'?<select id={'sr20-input-'+sp.name} value={manual[sp.name]??''} onChange={e=>setManual(v=>({...v,[sp.name]:e.target.value}))}><option value="">Choose a category</option>{(sp.levels||[]).map(level=><option key={level} value={level}>{level}</option>)}</select>
          :<input id={'sr20-input-'+sp.name} type="number" value={manual[sp.name]??''} placeholder={sp.min!=null&&sp.max!=null?`Training range: ${sp.min}–${sp.max}`:'Enter a value'} onChange={e=>setManual(v=>({...v,[sp.name]:e.target.value}))}/>}</div>)}</div>
        :<div className="sr20-batch-input"><label>Choose a CSV file with headers matching the selected predictors (maximum 5,000 rows)<input type="file" accept=".csv,text/csv" onChange={e=>{setBatchFile(e.target.files?.[0]||null);setScore(null)}}/></label><p>For Excel, save the worksheet as CSV first. Missing or unseen categories will be marked as unscored.</p></div>}
        <button className="sr6-primary" type="button" disabled={working} onClick={()=>void predict()}>{working?'Predicting…':'Generate predictions'}</button>
        {score&&<div className="sr20-scores"><h4>{score.predictions.length} prediction result(s) · {score.model_version} {score.algorithm}</h4><p>Threshold = {score.threshold}. The selected model uses {asNames(score.predictors).join(', ')}.</p>
          <div className="sr20-table-scroll"><table><thead><tr><th>Row</th><th>Class 0</th><th>Class 1</th><th>Predicted class</th><th>Status</th></tr></thead><tbody>{score.predictions.slice(0,100).map(row=><tr key={row.row}><td>{row.row}</td><td>{pct(row.probability_0)}</td><td>{pct(row.probability_1)}</td><td>{row.predicted_class??'—'}</td><td>{row.status}</td></tr>)}</tbody></table></div>
          {score.predictions.length>100&&<p>Showing the first 100 rows; export CSV for the complete prediction output.</p>}
          {(score.warnings||[]).map((w,i)=><p className="sr12-warning" key={i}>{w}</p>)}<button type="button" className="sr6-light-btn" onClick={exportPredictions}>Download prediction CSV</button>
        </div>}
      </div>}
      {stage==='export'&&result&&<div className="sr20-export"><h3>Export classification results</h3><p>Download performance metrics for the chosen model version or the prediction results generated above. Exports identify the algorithm, threshold and model version.</p><div className="sr12-actions"><button className="sr6-light-btn" type="button" onClick={exportEvaluation}>Download evaluation CSV</button><button className="sr6-light-btn" type="button" disabled={!score} onClick={exportPredictions}>Download predictions CSV</button></div><p className="sr12-muted">Saving an R model file for reuse in a future session is not included in this version. Predictions are refitted reproducibly from the original data and fixed split on each request.</p></div>}
      {workflowError&&<p role="alert" className="sr12-error">{workflowError}</p>}

    </div>}
  </section>
}
