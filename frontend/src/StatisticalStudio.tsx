import {referenceBytes} from './datasetStorage'
import {studioFetch as fetch} from './datasetStorage'
import {Component,useEffect,useMemo,useRef,useState,type ErrorInfo,type ReactNode} from 'react'
import './StatisticalStudio.css'
import { repairReportEncoding } from './reportEncoding'
import './StatisticalStudioVisuals.css'
import ClassificationStudio from './ClassificationStudio'

type Method='categorical_describe'|'describe'|'normality'|'correlation_matrix'|'ttest'|'wilcoxon'|'paired_ttest'|'paired_wilcoxon'|'anova'|'kruskal'|'chisquare'|'fisher'|'linear'|'logistic'|'trend'|'pca'|'kmeans'
type Level='simple'|'detailed'
type AnovaType='one_way'|'welch'|'two_way'|'factorial'|'ancova'|'manova'
type AnovaPosthoc={method:string;tables:ReportTable[];summary:string;interpretation?:string;available:boolean}
type ModelTerm={term:string;label:string;kind:string;predictor?:string;reference?:string|null;level?:string|null;estimate?:number|null;p?:number|null;odds_ratio?:number|null;interpretation?:string;significant?:boolean|null}
type PredictorSpec={variable?:string;kind:'numeric'|'category';minimum?:number|null;maximum?:number|null;levels?:string[]|string;reference?:string|null}
type PredictionResult={status:'ok';method:'linear'|'logistic';outcome:string;n_training:number;estimate?:number|null;prediction_interval?:{lower:number|null;upper:number|null;level:number};probability?:number|null;non_event_probability?:number|null;predicted_class?:number;threshold?:number;probability_confidence_interval?:{lower:number|null;upper:number|null;level:number};explanation?:string;warnings?:string[]}
type Column={name:string;type:string;unique?:number;missing?:number}
type Point={x?:number|null;y?:number|null;name?:string;n?:number;mean?:number|null;group?:string;lower?:number;upper?:number;fit?:number|null;sd?:number|null;label?:string;values?:Record<string,number>;row?:number}
type Pair={a:string;b:string;r:number|null;p:number|null;p_adjusted:number|null;n:number;ci_low?:number|null;ci_high?:number|null;points?:Point[];warning?:string|null}
type ReportTable={name:string;columns:string[];rows:unknown[][]}
type ReadinessIssue={severity:'block'|'warning'|'info';code:string;title:string;detail:string;action:string;variables?:string[]|string;scope?:string}
type Readiness={status:'ready'|'review_required'|'cannot_run';label:string;issues:ReadinessIssue[];checked:string[];observations:number;caveat?:string}
type StatResult={status:'ok';method:Method;title:string;alpha?:number;stats:Record<string,unknown>;plot?:{type:string;points?:Point[];raw_points?:Point[];annual?:boolean;x_label?:string;y_label?:string;mean?:number|null;sd?:number|null;median?:number|null};tables?:ReportTable[];warnings?:string[];readiness?:Readiness;hypothesis?:{null:string;alternative:string};decision?:string|null;interpretations?:{simple?:string;detailed?:string};context?:string;posthoc?:AnovaPosthoc}
type Prop={file:File;sheet:string;columns:Column[];rowCount?:number;initialColumn?:string;initialMetric?:string}
type Meta={key:Method;name:string;summary:string;needs:string;example:string;watch:string;advanced:boolean}
const catalog:Meta[]=[
 {key:'categorical_describe',name:'Categorical Descriptive Statistics — Frequencies',summary:'Summarize text categories with frequencies, percentages, a mode, and a bar chart.',needs:'One categorical column such as state, district, gender or category.',example:'How many records belong to each state?',watch:'Counts describe dataset records, not necessarily population proportions.',advanced:false},
 {key:'describe',name:'Descriptive Statistics — Distribution',summary:'Understand a numerical variable with mean, median, SD and a histogram.',needs:'One numerical measurement such as age or income.',example:'How widely do values vary across observations?',watch:'Avoid treating IDs and year codes as measured quantities.',advanced:false},
 {key:'normality',name:'Shapiro–Wilk — Normality Test',summary:'Compare a numerical distribution with normality using a test and Q–Q plot.',needs:'One numerical column with 3–5,000 complete values.',example:'Do the measurements show evidence of departing from normality?',watch:'A large p-value does not prove that the data are normal.',advanced:false},
 {key:'correlation_matrix',name:'Correlation — Pearson / Spearman / Kendall',summary:'Study associations among two or more numerical variables.',needs:'Select at least two numerical columns; we calculate every unique pair.',example:'Are age, income and household size related?',watch:'Interpretation depends on method and design; correlations are not causal.',advanced:false},
 {key:'ttest',name:'Independent Samples t-Test — Welch',summary:'Compare the mean of one numerical outcome between two independent groups.',needs:'One numeric outcome and one categorical group with exactly two levels.',example:'Do two groups differ in average income?',watch:'Confirm observations are independent; Welch does not require equal variances.',advanced:false},
 {key:'paired_ttest',name:'Paired Samples t-Test',summary:'Compare the mean of two measurements from matched observations.',needs:'Two numeric columns, each row representing the same person or unit.',example:'Did scores change before and after an intervention?',watch:'Correct matching cannot be confirmed from column types.',advanced:false},
 {key:'anova',name:'ANOVA — Group Mean Comparisons',summary:'Choose One-way, Welch, Two-way, Factorial, ANCOVA or MANOVA with appropriate follow-up comparisons.',needs:'Select the design, numeric outcome(s), categorical factor(s), and covariates if required.',example:'Does average income differ by state and gender? Which groups differ?',watch:'Multi-outcome One-way ANOVA uses separate tests; select MANOVA for a joint multivariate test.',advanced:false},
 {key:'wilcoxon',name:'Mann–Whitney / Wilcoxon Rank-Sum',summary:'Compare two independent groups using ranks.',needs:'One numeric outcome and a two-level grouping variable.',example:'Do two groups tend to have different measurement distributions?',watch:'Not always interpretable as a difference of medians.',advanced:false},
 {key:'paired_wilcoxon',name:'Wilcoxon Signed-Rank — Matched Pairs',summary:'Compare paired differences using ranks.',needs:'Two corresponding numeric measurements per row.',example:'Do before–after paired measurements differ?',watch:'Requires valid matched pairs and a meaningful difference scale.',advanced:false},
 {key:'kruskal',name:'Kruskal–Wallis — Multi-Group Rank Test',summary:'Compare ranked measurements across several groups.',needs:'One numeric outcome and one categorical group.',example:'Do income distributions differ across states?',watch:'Different distribution shapes complicate median interpretations.',advanced:false},
 {key:'chisquare',name:'Chi-Square — Categorical Association',summary:'Test whether two categorical variables are associated.',needs:'Two categorical columns with at least two levels each.',example:'Are employment categories associated with gender?',watch:'Expected frequencies and independence must be assessed.',advanced:false},
 {key:'fisher',name:"Fisher's Exact Test — Small Tables",summary:'Test association in a small categorical contingency table.',needs:'Two categorical columns with a small number of levels.',example:'Are two Yes/No classifications related?',watch:'Large tables may be computationally expensive.',advanced:false},
 {key:'linear',name:'Multiple Linear Regression',summary:'Examine a numerical outcome using multiple predictors.',needs:'One numerical outcome and one or more numeric or categorical predictors.',example:'How does income vary with age and household size?',watch:'Coefficient significance is not the same as overall model significance.',advanced:true},
 {key:'logistic',name:'Classification & Logistic Regression',summary:'Train and evaluate binary classification models; optionally inspect logistic-regression statistical inference.',needs:'One binary 0/1 outcome and one or more predictors.',example:'Can age and household size predict a binary outcome? Which relationships matter?',watch:'Check class balance, data leakage, independence and whether validation matches the intended prediction task.',advanced:true},
 {key:'trend',name:'Time Trend — Exploratory',summary:'Examine how a measured variable varies across ordered time.',needs:'One numeric measure and a suitable year/date/time column.',example:'How did an indicator change across reporting periods?',watch:'This is a trend, not a forecast; repeated units may need panel methods.',advanced:true},
 {key:'pca',name:'Principal Component Analysis (PCA)',summary:'Summarize patterns across correlated measurements.',needs:'Select at least two numerical measurement columns.',example:'Which indicator combinations explain the greatest variation?',watch:'Use loadings to interpret components; they are not causal factors.',advanced:true},
 {key:'kmeans',name:'K-Means Clustering',summary:'Group observations using similarity across numerical variables.',needs:'Two or more numerical measurement columns and number of clusters.',example:'Which districts have similar socioeconomic profiles?',watch:'Results depend on scaling, variables and cluster count.',advanced:true}
]
const anovaHelp:Record<AnovaType,{name:string;purpose:string;question:string;variables:string;assumptions:string;followup:string}>={
  one_way:{name:'One-Way ANOVA',purpose:'Test whether group population means of one numerical outcome are all equal.',question:'Does average income differ across states?',variables:'One categorical factor (X), one numerical outcome (Y). Multiple selected Y outcomes are tested separately.',assumptions:'Independent records, meaningful group means, residual behavior and reasonably similar variances.',followup:'Tukey HSD pairwise group comparisons when appropriate.'},
  welch:{name:'Welch ANOVA',purpose:'Compare group means without assuming equal population variances.',question:'Does mean income differ across states when variances are unequal?',variables:'One categorical factor (X), one numerical outcome (Y).',assumptions:'Independent records and suitable group distributions; large differences in variance are allowed.',followup:'Games–Howell for pairwise differences with unequal variances.'},
  two_way:{name:'Two-Way ANOVA',purpose:'Test two categorical factors and their interaction on a single numerical outcome.',question:'Do income means differ by state, gender, or their interaction?',variables:'Two categorical X variables, one numerical Y.',assumptions:'Independent records, adequate samples in factor combinations, model residual assumptions.',followup:'Check interactions first; then conditional/simple-effect comparisons where appropriate.'},
  factorial:{name:'Factorial ANOVA',purpose:'Test the main effects and interactions of several categorical factors.',question:'Does income differ by state, gender, and education group?',variables:'Two or three categorical X variables and one numerical Y.',assumptions:'Adequate observations in category combinations; interaction and residual diagnostics.',followup:'Model-based marginal or conditional comparisons depending on interactions.'},
  ancova:{name:'ANCOVA',purpose:'Compare group means after adjusting for numerical covariates.',question:'Does income vary by state after accounting for age?',variables:'Categorical X factor(s), numerical Y, one to three numerical covariates.',assumptions:'Suitable relationship with covariates, approximately equal covariate slopes when modeled, residual checks.',followup:'Adjusted group means and model-based contrasts.'},
  manova:{name:'MANOVA',purpose:'Test whether groups differ jointly across multiple related numerical outcomes.',question:'Do income and expenditure jointly differ across states?',variables:'One or two categorical X factors, two or more numerical Y outcomes.',assumptions:'Multivariate distribution/covariance behavior, independent records and enough data for each factor combination.',followup:'Pillai multivariate tests followed by clearly labelled exploratory univariate analyses.'}
}
const correlationHelp:Record<string,string>={
  pearson:'Pearson r measures direction and strength of a LINEAR relationship between numerical variables. Choose it when a scatterplot is approximately straight rather than curved. Check outliers and independence.',
  spearman:'Spearman ρ uses ranks to measure a MONOTONIC relationship (generally increasing or decreasing), even when it is curved. Helpful with ordinal or skewed data, but does not establish causation.',
  kendall:'Kendall τ measures rank agreement using concordant and discordant pairs. Useful for ordinal variables, modest samples and comparisons with ties. It measures association, not a fitted regression line.'
}
const isYear=(n:string)=>/^(year|tahun|date|tarikh|period|time|month|bulan|fiscal[ _-]?year|reporting[ _-]?year)(?:[ _-].*)?$/i.test(n.trim())
const isId=(n:string)=>/^(id|ids|index|uuid|record[ _-]?id|respondent[ _-]?id|household[ _-]?id|person[ _-]?id|.*[ _-]id|.*[ _-]code|kod[ _-].*|row[ _-]?number)$/i.test(n.trim())
const numericType=(v:string)=>/numeric|integer|double|number/i.test(v)
const dual=new Set<Method>(['paired_ttest','paired_wilcoxon','chisquare','fisher'])
const grouped=new Set<Method>(['ttest','wilcoxon','anova','kruskal'])
const multiple=new Set<Method>(['linear','logistic','pca','kmeans'])
const displayed=(v:unknown)=>typeof v==='number'&&Number.isFinite(v)?v.toLocaleString('en-MY',{minimumFractionDigits:3,maximumFractionDigits:3}):v===null||v===undefined?'—':String(v)
const pText=(v:unknown)=>typeof v==='number'&&Number.isFinite(v)?(v<.001?'< 0.001':v.toFixed(3)):'—'
const whole=(v:unknown)=>typeof v==='number'&&Number.isFinite(v)?Math.round(v).toLocaleString('en-MY'):v===null||v===undefined?'—':String(v)
const readable=(s:string)=>s.replace(/_/g,' ').replace(/^./,c=>c.toUpperCase())
const classify=(r:number)=>{const a=Math.abs(r);return a<.2?'very weak':a<.4?'weak':a<.6?'moderate':a<.8?'strong':'very strong'}
const csv=(v:unknown)=>`"${String(v??'').replace(/"/g,'""')}"`
function download(content:string,filename:string){const u=URL.createObjectURL(new Blob(['\uFEFF'+content],{type:'text/csv;charset=utf-8'}));const a=document.createElement('a');a.href=u;a.download=filename;a.click();window.setTimeout(()=>URL.revokeObjectURL(u),1000)}
const glossary:Record<string,string>={
  'n':'The number of valid observations used in this particular calculation. It counts records, so it is shown as a whole number. The number may differ by pair when values are missing.',
  'Mean':'Arithmetic average: add all available measurements and divide by the number of observations. It can be affected by extreme values.',
  'Median':'Middle value after sorting the observations. It is less sensitive to extreme values than the mean.',
  'SD':'Sample standard deviation, measuring how widely values vary around the mean. It has the same unit as the variable; it does not establish normality.',
  'Skewness':'Describes asymmetry. Positive skewness usually means a longer right-hand tail; negative skewness a longer left-hand tail. Near zero suggests approximate symmetry, not necessarily normality.',
  'Shapiro–Wilk p-value':'For the Shapiro–Wilk test, H₀ states that the population is normally distributed. A small p-value supports rejecting H₀; a large p-value is not proof of normality.',
  'α (alpha)':'The significance threshold selected before testing. At α = 0.05, a valid procedure has at most a 5% long-run probability of rejecting a true null hypothesis per test. It is not the probability that H₀ is true.',
  'p-value':'Assuming the null hypothesis and statistical model hold, the probability of seeing a result at least as extreme as the observed result. A low p-value is evidence against H₀, not the probability that H₀ is false.',
  'H₀ / null hypothesis':'The specific statistical claim being tested, such as a population correlation of zero or equal group means. A nonsignificant result does not prove H₀.',
  'Correlation (r)':'For Pearson, a value from −1 to +1 measuring direction and strength of a linear relationship. Positive means values tend to move together; negative means they tend to move in opposite directions.',
  't-statistic':'A standardized statistic comparing an estimated effect (or difference) with its standard error. Its p-value depends on degrees of freedom.',
  'F-statistic':'A ratio of estimated variation used in ANOVA and regression. In one-way ANOVA it compares between-group and within-group mean squares.',
  'df':'Degrees of freedom: the amount of independent information remaining after estimating model quantities. Used to determine reference distributions.',
  'SS':'Sum of Squares: squared deviations used to measure variation in ANOVA or regression.',
  'MS':'Mean Square: sum of squares divided by its corresponding degrees of freedom.',
  'Confidence interval':'A range from a method designed to cover the true parameter at a stated long-run rate, under its assumptions. It is not a 95% probability assigned to a fixed parameter.',
  'Effect size':'A measure of magnitude, which can be meaningful even when statistical significance is absent or present.',
  'R²':'The proportion of observed outcome variation explained by a fitted linear model in the sample. It does not measure causal strength or future prediction accuracy.',
  'Adjusted p-value':'A p-value modified to account for multiple tests. Holm adjustment controls family-wise false-positive risk across a chosen family of comparisons.',
  'Significance':'A decision based on p compared with the selected alpha, conditional on the test assumptions. It does not necessarily mean the effect is large or important.',
  'Odds ratio':'In logistic regression, the odds ratio is exp(coefficient). Values above 1 indicate higher odds and below 1 lower odds, holding other predictors constant. Odds are not the same as probabilities.',
  'Adjusted R²':'R² adjusted for the number of model terms and sample size. Adding weak predictors can lower Adjusted R². Compare only suitable models fitted to the same response and observations.',
  'RMSE':'Root mean squared error. It measures the typical size of prediction errors in the outcome units. Lower is generally better for comparable models; evaluation on unseen observations is more useful than training RMSE.',
  'Reference category':'The baseline group for a categorical predictor. Each other category is compared with this group, after adjusting for other variables in the fitted model.'
}
// Plumber/jsonlite may serialize a single R character warning as a JSON string.
// Normalize to an array so every analysis can render and export safely.
function normalizeWarnings(value:unknown):string[]{
  // Repair the known mojibake in the extreme-value warning without changing its threshold.
  const fixEncoding=(message:string)=>message.replace(/3\s+(?:Â[—–×]|Ã[—–×]|â[^\s]{0,5}|[—–×])\s*IQR/g,'3 × IQR')
  if(Array.isArray(value))return value.filter((item):item is string=>typeof item==='string'&&item.trim().length>0).map(fixEncoding)
  if(typeof value==='string')return value.trim()?[fixEncoding(value)]:[]
  return []
}
function normalizeReadiness(value:unknown):Readiness|null{
  if(!value||typeof value!=='object')return null
  const r=value as Partial<Readiness>
  if(!r.status||!['ready','review_required','cannot_run'].includes(r.status))return null
  const items=Array.isArray(r.issues)?r.issues:r.issues&&typeof r.issues==='object'?[r.issues as ReadinessIssue]:[]
  const issues=items.filter((item):item is ReadinessIssue=>!!item&&typeof item==='object'&&typeof item.title==='string')
  const checked=Array.isArray(r.checked)?r.checked:typeof r.checked==='string'?[r.checked]:[]
  return {status:r.status,label:typeof r.label==='string'?r.label:r.status==='ready'?'Ready':r.status==='cannot_run'?'Cannot run':'Review required',
    issues,checked:checked.filter((v):v is string=>typeof v==='string'),
    observations:typeof r.observations==='number'&&Number.isFinite(r.observations)?r.observations:0,
    caveat:typeof r.caveat==='string'?r.caveat:undefined}
}

async function callCategoryValues(file:File,sheet:string,column:string,signal:AbortSignal):Promise<string[]>{
  const response=await fetch(`/api/excel/values?sheet=${encodeURIComponent(sheet)}&column=${encodeURIComponent(column)}`,{
    method:'POST',headers:{'Content-Type':'application/octet-stream'},body:file,signal
  })
  if(!response.ok)throw new Error('Cannot load category values.')
  const data=await response.json() as {values?:unknown}
  const raw=Array.isArray(data.values)?data.values:typeof data.values==='string'?[data.values]:[]
  return raw.filter((x):x is string=>typeof x==='string'&&x.trim().length>0).slice(0,25)
}

async function callStats(file:File,sheet:string,options:Record<string,unknown>,signal:AbortSignal):Promise<StatResult>{
  const bytes=await referenceBytes(file,signal);let binary='';for(let i=0;i<bytes.length;i+=16384)binary+=String.fromCharCode(...bytes.subarray(i,i+16384))
  const payload=JSON.stringify({workbook:btoa(binary),sheet,options})
  let response:Response
  try{response=await fetch('/api/excel/statistics-v2',{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:payload,signal})}
  catch(e){if(signal.aborted)throw e;throw new Error('Cannot contact the R analysis endpoint. Check http://127.0.0.1:8000/health and restart the backend after installation.')}
  const raw=await response.text();let data:Record<string,unknown>
  try{data=repairReportEncoding(JSON.parse(raw)) as Record<string,unknown>}
  catch{throw new Error(`R returned a non-JSON response (HTTP ${response.status}). Check the R terminal for an error; ensure statistics_v2.R is sourced by backend/server.R.`)}
  if(!response.ok||data.status!=='ok')throw new Error(typeof data.message==='string'?data.message:`Statistical analysis failed (HTTP ${response.status}).`)
  const posthocRaw=(data.posthoc&&typeof data.posthoc==='object')?data.posthoc as Partial<AnovaPosthoc>:null
  const postTables=Array.isArray(posthocRaw?.tables)?posthocRaw.tables:posthocRaw?.tables&&typeof posthocRaw.tables==='object'?[posthocRaw.tables as ReportTable]:[]
  const posthoc=posthocRaw?{method:typeof posthocRaw.method==='string'?posthocRaw.method:'Follow-up comparisons',summary:typeof posthocRaw.summary==='string'?posthocRaw.summary:'',interpretation:typeof posthocRaw.interpretation==='string'?posthocRaw.interpretation:'',available:postTables.length>0,tables:postTables.filter(t=>t&&typeof t.name==='string'&&Array.isArray(t.columns)&&Array.isArray(t.rows))}:undefined
  return {...(data as unknown as StatResult), warnings:normalizeWarnings(data.warnings), readiness:normalizeReadiness(data.readiness)||undefined,posthoc}
}


async function callPrediction(file:File,sheet:string,options:Record<string,unknown>,inputs:Record<string,string|number>,threshold:number,signal:AbortSignal):Promise<PredictionResult>{
  const bytes=await referenceBytes(file,signal);let binary=''
  for(let i=0;i<bytes.length;i+=16384)binary+=String.fromCharCode(...bytes.subarray(i,i+16384))
  const payload=JSON.stringify({workbook:btoa(binary),sheet,options,inputs,threshold})
  let response:Response
  try{response=await fetch('/api/excel/predict-v2',{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:payload,signal})}
  catch(e){if(signal.aborted)throw e;throw new Error('Cannot reach the R prediction endpoint. Ensure the Stage 5 backend is running.')}
  let data:Record<string,unknown>
  try{data=repairReportEncoding(JSON.parse(await response.text())) as Record<string,unknown>}
  catch{throw new Error(`The prediction endpoint returned a non-JSON response (HTTP ${response.status}). Check the R terminal.`)}
  if(!response.ok||data.status!=='ok')throw new Error(typeof data.message==='string'?data.message:`Prediction failed (HTTP ${response.status}).`)
  return {...data as unknown as PredictionResult,warnings:normalizeWarnings(data.warnings)}
}

type PredictionProps={file:File;sheet:string;outcome:string;method:'linear'|'logistic';predictors:string[];schema:Record<string,PredictorSpec>;referenceLevels:Record<string,string>}
function PredictionCalculator({file,sheet,outcome,method,predictors,schema,referenceLevels}:PredictionProps){
  const initial=()=>Object.fromEntries(predictors.map(name=>{const spec=schema[name];const levels=Array.isArray(spec?.levels)?spec.levels:typeof spec?.levels==='string'?[spec.levels]:[];return [name,spec?.kind==='category'?(spec.reference||levels[0]||''):'']})) as Record<string,string>
  const [values,setValues]=useState<Record<string,string>>(initial)
  const [threshold,setThreshold]=useState('0.50')
  const [outcomeBounds,setOutcomeBounds]=useState<'unrestricted'|'nonnegative'|'proportion'|'percentage'>('unrestricted')
  const [prediction,setPrediction]=useState<PredictionResult|null>(null)
  const [error,setError]=useState('')
  const [busy,setBusy]=useState(false)
  const req=useRef<AbortController|null>(null)
  useEffect(()=>()=>req.current?.abort(),[])
  const hasSchema=predictors.length>0&&predictors.every(n=>schema[n]?.kind==='numeric'||schema[n]?.kind==='category')
  const update=(name:string,value:string)=>{setValues(v=>({...v,[name]:value}));setPrediction(null);setError('')}
  async function predict(){
    if(!hasSchema){setError('Model predictor metadata is unavailable. Rerun regression with the updated backend.');return}
    const prepared:Record<string,string|number>={}
    for(const name of predictors){
      const spec=schema[name],raw=values[name]??''
      if(spec.kind==='category'){
        const levels=Array.isArray(spec.levels)?spec.levels:typeof spec.levels==='string'?[spec.levels]:[]
        if(!levels.includes(raw)){setError(`Choose an available category for ${name}.`);return}
        prepared[name]=raw
      }else{
        if(!raw.trim()||!Number.isFinite(Number(raw))){setError(`Enter a valid numerical value for ${name}.`);return}
        prepared[name]=Number(raw)
      }
    }
    const parsedThreshold=Number(threshold)
    if(method==='logistic'&&(!Number.isFinite(parsedThreshold)||parsedThreshold<=0||parsedThreshold>=1)){
      setError('Enter a classification threshold between 0 and 1.');return
    }
    req.current?.abort()
    const controller=new AbortController();req.current=controller
    setBusy(true);setPrediction(null);setError('')
    const options={method,x:outcome,predictors,reference_levels:referenceLevels}
    try{
      const response=await callPrediction(file,sheet,options,prepared,method==='logistic'?parsedThreshold:0.5,controller.signal)
      if(!controller.signal.aborted)setPrediction(response)
    }catch(e){if(!controller.signal.aborted)setError(e instanceof Error?e.message:String(e))}
    finally{if(req.current===controller){req.current=null;setBusy(false)}}
  }
  const amount=(value:number|null|undefined)=>typeof value==='number'&&Number.isFinite(value)?value.toLocaleString('en-MY',{minimumFractionDigits:2,maximumFractionDigits:2}):'Unavailable'
  const percent=(value:number|null|undefined)=>typeof value==='number'&&Number.isFinite(value)?`${(100*value).toFixed(1)}%`:'Unavailable'
  return <section className="sr10-predict" aria-label="Try Prediction calculator">
    <div className="sr10-predict-intro"><strong>Enter predictor values</strong><p>Calculated by R from the same fitted model and reference categories. Your working dataset is not changed.</p></div>
    {!hasSchema?<div className="sr6-error">Predictor details are missing. Rerun the regression with the Stage 5 backend before using the calculator.</div>:<>
      <div className="sr10-predict-grid">{predictors.map(name=>{const spec=schema[name];const levels=Array.isArray(spec?.levels)?spec.levels:typeof spec?.levels==='string'?[spec.levels]:[];return <label key={name} className="sr10-predict-field"><span>{name}{spec.kind==='category'?' · Category':' · Numerical'}</span>
        {spec.kind==='category'?<select value={values[name]||''} onChange={e=>update(name,e.target.value)}>{levels.map(level=><option value={level} key={level}>{level}{level===spec.reference?' (reference)':''}</option>)}</select>
         :<><input type="number" step="any" value={values[name]||''} placeholder={`Enter ${name}`} onChange={e=>update(name,e.target.value)}/>{typeof spec.minimum==='number'&&typeof spec.maximum==='number'&&<small>Observed range: {amount(spec.minimum)} – {amount(spec.maximum)}</small>}</>}
      </label>})}</div>
      {method==='logistic'&&<label className="sr10-predict-field sr10-threshold"><span>Classification threshold (0–1)</span><input type="number" step="0.05" min="0.01" max="0.99" value={threshold} onChange={e=>{setThreshold(e.target.value);setPrediction(null);setError('')}}/><small>Probability at or above this value is classified as event = 1.</small></label>}
      {method==='linear'&&<label className="sr10-predict-field"><span>Valid outcome range (warnings only)</span><select value={outcomeBounds} onChange={e=>setOutcomeBounds(e.target.value as typeof outcomeBounds)}><option value="unrestricted">Unrestricted numerical outcome</option><option value="nonnegative">Non-negative (0 or above)</option><option value="proportion">Proportion (0–1)</option><option value="percentage">Percentage or rate (0–100)</option></select><small>Does not change the model or alter the calculated interval.</small></label>}
      <div className="sr10-predict-actions"><button type="button" className="sr6-primary" disabled={busy} onClick={()=>void predict()}>{busy?'Calculating…':'Calculate prediction'}</button>{busy&&<button type="button" className="sr6-light-btn" onClick={()=>{req.current?.abort();req.current=null;setBusy(false)}}>Cancel</button>}</div>
      {error&&<div className="sr6-error" role="alert">{error}</div>}
      {prediction&&<div className="sr10-predict-answer" aria-live="polite">
        <span className="sr10-predict-kicker">Prediction from your fitted model</span>
        {prediction.method==='linear'?<>
          <strong className="sr10-predict-number">{amount(prediction.estimate)}</strong>
          <p className="sr10-predict-label">Predicted {prediction.outcome} (in the dataset's original units)</p>
          {prediction.prediction_interval&&<p><strong>95% prediction interval for one new observation:</strong> {amount(prediction.prediction_interval.lower)} to {amount(prediction.prediction_interval.upper)}</p>}
          {outcomeBounds!=='unrestricted'&&(()=>{const upper=outcomeBounds==='nonnegative'?Infinity:outcomeBounds==='proportion'?1:100;const outside=(v:number|null|undefined)=>typeof v==='number'&&(v<0||v>upper);return outside(prediction.estimate)||outside(prediction.prediction_interval?.lower)||outside(prediction.prediction_interval?.upper)?<p className="sr6-note"><strong>Valid-range warning:</strong> This linear model predicts a value or interval outside the chosen outcome range. The original statistical values are retained. Consider a model suitable for bounded outcomes.</p>:null})()}

        </>:<>
          <div className="sr13-binary-probs"><div><small>Outcome 0 (non-event)</small><strong>{percent(prediction.non_event_probability??(1-(prediction.probability??0)))}</strong></div><div><small>Outcome 1 (event)</small><strong>{percent(prediction.probability)}</strong></div></div>
          <p className="sr10-predict-label"><strong>Predicted class: {prediction.predicted_class===1?'1 (event)':'0 (non-event)'}</strong> at threshold {prediction.threshold}. This classification uses the event probability, not two separate regression models.</p>
          {prediction.probability_confidence_interval&&<p><strong>Approximate 95% confidence interval for event probability:</strong> {percent(prediction.probability_confidence_interval.lower)} to {percent(prediction.probability_confidence_interval.upper)}</p>}
        </>}
        {prediction.method==='logistic'&&<p><strong>Simple prediction explanation:</strong> Based on your inputs, the model estimates {percent(prediction.probability)} for class 1 and {percent(prediction.non_event_probability??(1-(prediction.probability??0)))} for class 0. At the chosen classification threshold, it predicts class {prediction.predicted_class}. This is a model-based estimate, not certainty.</p>}
        <p>{prediction.explanation}</p>
        {normalizeWarnings(prediction.warnings).map((warning,i)=><div key={i} className="sr6-note">{warning}</div>)}
        <p className="sr6-footnote">In-sample model estimates are not an out-of-sample accuracy test. Predictions may be inappropriate for populations or combinations not represented in your data.</p>
      </div>}
    </>}
  </section>
}


async function callReadiness(file:File,sheet:string,options:Record<string,unknown>,signal:AbortSignal):Promise<Readiness>{
  const bytes=await referenceBytes(file,signal);let binary=''
  for(let i=0;i<bytes.length;i+=16384)binary+=String.fromCharCode(...bytes.subarray(i,i+16384))
  const payload=JSON.stringify({workbook:btoa(binary),sheet,options})
  let response:Response
  try{response=await fetch('/api/excel/statistics-readiness',{method:'POST',headers:{'Content-Type':'application/octet-stream'},body:payload,signal})}
  catch(e){if(signal.aborted)throw e;throw new Error('Cannot contact the R readiness endpoint. Restart the backend with the Stage 2 source files.')}
  let data:Record<string,unknown>
  try{data=repairReportEncoding(JSON.parse(await response.text())) as Record<string,unknown>}
  catch{throw new Error(`R returned an invalid readiness response (HTTP ${response.status}). Check the R terminal.`)}
  if(!response.ok||data.status!=='ok')throw new Error(typeof data.message==='string'?data.message:'Readiness check failed.')
    const r=normalizeReadiness(data.readiness)
  if(!r)throw new Error('R returned an incomplete readiness report.')
  return r
}

function ReadinessPanel({report,heading='Statistical readiness'}:{report:Readiness;heading?:string}){
  const icons={ready:'✓',review_required:'!',cannot_run:'×'}
  const blocks=report.issues.filter(v=>v.severity==='block').length
  const warnings=report.issues.filter(v=>v.severity==='warning').length
  const notes=report.issues.filter(v=>v.severity==='info').length
  return <div className={`sr7-readiness sr7-${report.status}`} role="status">
    <div className="sr7-readiness-head"><strong>{heading}</strong><span className="sr7-readiness-status">{icons[report.status]} {report.label}</span></div>
    <p className="sr7-count">{blocks} blockers · {warnings} warnings · {notes} information notes{report.observations>0?` · ${Math.round(report.observations).toLocaleString('en-MY')} complete observations`:''}</p>
    {report.issues.length?<details className="sr13-issues" open={report.status==='cannot_run'}><summary>View affected variables, issues and recommendations</summary><div className="sr7-readiness-issues">{report.issues.map((item,i)=>{const affected=Array.isArray(item.variables)?item.variables:typeof item.variables==='string'?[item.variables]:[];return <div key={`${item.code}-${i}`} className={`sr7-readiness-issue sr7-issue-${item.severity}`}>
      <strong>{item.severity==='block'?'Cannot proceed':item.severity==='warning'?'Review':'Information'}: {item.title}</strong>
      <p><b>{affected.length?'Affected variable(s)':'Scope'}:</b> {affected.length?affected.join(', '):(item.scope||'Dataset or study design')}</p>
      <p>{item.detail}</p><p><b>Recommended action:</b> {item.action}</p>
    </div>})}</div></details>:<p>No issues were detected by the available automated checks.</p>}
    <p className="sr7-caveat">{report.caveat||'Automated checks do not prove all assumptions are satisfied.'}</p>
  </div>
}

function TrendChart({points,rawPoints=[],xLabel,yLabel,annual=false}:{points:Point[];rawPoints?:Point[];xLabel:string;yLabel:string;annual?:boolean}){
  const [showRaw,setShowRaw]=useState(false)
  const means=points.filter(p=>typeof p.x==='number'&&Number.isFinite(p.x)&&typeof p.y==='number'&&Number.isFinite(p.y)).slice().sort((a,b)=>Number(a.x)-Number(b.x))
  if(means.length<2)return <p className="sr6-muted">A trend chart needs at least two valid time periods.</p>
  const raw=showRaw?rawPoints.filter(p=>typeof p.x==='number'&&Number.isFinite(p.x)&&typeof p.y==='number'&&Number.isFinite(p.y)):[]
  const w=Math.max(720,Math.min(1600,means.length*38+140)),h=340,L=94,R=35,T=28,B=65
  const xx=means.map(p=>Number(p.x)),yy=[...means.map(p=>Number(p.y)),...means.map(p=>typeof p.fit==='number'?p.fit:Number(p.y)),...raw.map(p=>Number(p.y))]
  let minX=Math.min(...xx),maxX=Math.max(...xx),minY=Math.min(...yy),maxY=Math.max(...yy)
  const xPad=(maxX-minX)*.03||.5
  minX-=xPad;maxX+=xPad
  const yPad=(maxY-minY)*.12||1
  minY-=yPad;maxY+=yPad
  const x=(v:number)=>L+(v-minX)/(maxX-minX)*(w-L-R)
  const y=(v:number)=>h-B-(v-minY)/(maxY-minY)*(h-T-B)
  const numberLabel=(v:number)=>v.toLocaleString('en-MY',{maximumFractionDigits:1})
  const indices=Array.from(new Set(Array.from({length:Math.min(7,means.length)},(_,i)=>Math.round(i*(means.length-1)/Math.max(1,Math.min(7,means.length)-1)))))
  const yearLabel=(p:Point)=>annual?String(Math.round(Number(p.x))):String(p.label||numberLabel(Number(p.x)))
  const fitted=means.filter(p=>typeof p.fit==='number'&&Number.isFinite(p.fit))
  return <div className="sr11-trend">
    <div className="sr11-trend-head"><p>Solid line: observed period averages · Dashed line: fitted row-level linear trend</p><label className="sr11-toggle"><input type="checkbox" checked={showRaw} onChange={e=>setShowRaw(e.target.checked)}/> Show individual observations</label></div>
    <div className="sr6-chart-scroll"><svg viewBox={`0 0 ${w} ${h}`} className="sr11-trend-svg" style={{minWidth:w}} role="img" aria-label={`Observed average ${yLabel} and fitted linear trend by ${xLabel}`}>
      {[0,.25,.5,.75,1].map(k=>{const v=minY+k*(maxY-minY);return <g key={k}><line x1={L} x2={w-R} y1={y(v)} y2={y(v)} stroke="currentColor" strokeOpacity=".10"/><text x={L-10} y={y(v)+4} textAnchor="end" fill="currentColor" fontSize="11">{numberLabel(v)}</text></g>})}
      <line x1={L} x2={L} y1={T} y2={h-B} stroke="currentColor" strokeOpacity=".42"/>
      <line x1={L} x2={w-R} y1={h-B} y2={h-B} stroke="currentColor" strokeOpacity=".42"/>
      {raw.map((p,i)=><circle key={`r${i}`} cx={x(Number(p.x))} cy={y(Number(p.y))} r="2.8" fill="#94a3b8" opacity=".5"><title>{`${xLabel}: ${numberLabel(Number(p.x))} · ${yLabel}: ${numberLabel(Number(p.y))}`}</title></circle>)}
      {means.length>1&&<polyline fill="none" stroke="#0d9488" strokeWidth="2.8" strokeLinejoin="round" points={means.map(p=>`${x(Number(p.x))},${y(Number(p.y))}`).join(' ')}/>}
      {fitted.length>1&&<polyline fill="none" stroke="#a16207" strokeWidth="2.5" strokeDasharray="7 5" points={fitted.map(p=>`${x(Number(p.x))},${y(Number(p.fit))}`).join(' ')}/>}
      {means.map((p,i)=><circle key={`m${i}`} cx={x(Number(p.x))} cy={y(Number(p.y))} r="4.5" fill="#0d9488" stroke="white" strokeWidth="1.4"><title>{`${yearLabel(p)}: average ${numberLabel(Number(p.y))} · n = ${p.n??'—'} · fitted trend ${p.fit==null?'—':numberLabel(p.fit)}`}</title></circle>)}
      {indices.map(i=><g key={i}><line x1={x(Number(means[i].x))} x2={x(Number(means[i].x))} y1={h-B} y2={h-B+5} stroke="currentColor"/><text x={x(Number(means[i].x))} y={h-B+19} textAnchor="middle" fontSize="11" fill="currentColor">{yearLabel(means[i])}</text></g>)}
      <text x={w/2} y={h-9} textAnchor="middle" fontSize="12" fill="currentColor">{xLabel}</text>
      <text x={L} y={14} fontSize="11" fill="currentColor">{yLabel}</text>
    </svg></div>
    <div className="sr11-trend-key"><span><i className="sr11-line-mean"/> Period average</span><span><i className="sr11-line-fit"/> Fitted linear trend</span>{showRaw&&<span><i className="sr11-dot-raw"/> Individual rows</span>}</div>
    <p className="sr6-muted sr11-trend-note">Averaging for the chart does not change the test: the fitted trend and p-value use individual rows. If observations are repeated, clustered or serially dependent, review the suitability warnings before interpreting the p-value.</p>
  </div>
}
function Plot({points,type='scatter',xLabel='',yLabel='',mean,sd,normal}:{points:Point[];type?:string;xLabel?:string;yLabel?:string;mean?:number|null;sd?:number|null;normal?:boolean}){
  const isGroup=type==='groups',isHist=type==='histogram',isClusters=type==='clusters'
  const clean=points.filter(p=>isGroup?typeof p.mean==='number'&&Number.isFinite(p.mean):typeof p.x==='number'&&Number.isFinite(p.x)&&typeof p.y==='number'&&Number.isFinite(p.y)).slice(0,500)
  if(!clean.length)return <p className="sr6-muted">No graph is available for this result. Review the statistical tables instead.</p>
  const w=isGroup?Math.max(680,clean.length*90+112):680,h=300,L=88,R=24,T=25,B=63
  const plotWidth=w-L-R,plotHeight=h-T-B
  const xs=clean.map((p,i)=>isGroup?i:Number(p.x)),ys=clean.map(p=>Number(isGroup?p.mean:p.y))
  let loX=Math.min(...xs),hiX=Math.max(...xs),loY=Math.min(0,...ys),hiY=Math.max(...ys)
  if(loX===hiX){loX-=1;hiX+=1}if(loY===hiY){loY-=1;hiY+=1}
  // A small upper margin prevents the tallest group bar from touching the chart border.
  hiY+=Math.max(1,(hiY-loY)*.08)
  const x=(v:number)=>L+(v-loX)/(hiX-loX)*plotWidth
  const y=(v:number)=>h-B-(v-loY)/(hiY-loY)*plotHeight
  const center=(index:number)=>L+(index+.5)*plotWidth/clean.length
  const axisY=(v:number)=>Number.isFinite(v)?v.toLocaleString('en-MY',{maximumFractionDigits:1}):'—'
  const axisX=(v:number)=>isYear(xLabel)?String(Math.round(v)):displayed(v)
  const histWidth=isHist&&clean.length>1?Math.abs(Number(clean[1].x)-Number(clean[0].x)):0
  const histTotal=isHist?clean.reduce((total,p)=>total+Number(p.y),0):0
  const normalPoints=normal&&isHist&&typeof mean==='number'&&typeof sd==='number'&&sd>0&&histWidth>0?Array.from({length:120},(_,i)=>{const v=loX+(hiX-loX)*i/119;const z=(v-mean)/sd;const expected=histTotal*histWidth*Math.exp(-.5*z*z)/(sd*Math.sqrt(2*Math.PI));return [x(v),y(expected)]}):[]
  const timeTicks=isYear(xLabel)?Array.from({length:Math.min(6,Math.round(hiX-loX)+1)},(_,i)=>Math.round(loX+(hiX-loX)*i/Math.max(1,Math.min(6,Math.round(hiX-loX)+1)-1))):[]
  return <div className="sr6-chart-scroll"><svg viewBox={`0 0 ${w} ${h}`} style={{minWidth:w}} className="sr6-plot" role="img" aria-label={`${type} chart for ${xLabel||'variable'}`}>
    {[0,.25,.5,.75,1].map(k=>{const v=loY+k*(hiY-loY);return <g key={k}><line x1={L} x2={w-R} y1={y(v)} y2={y(v)} stroke="currentColor" strokeOpacity=".11"/><text x={L-12} y={y(v)+4} fill="currentColor" textAnchor="end" fontSize="11">{axisY(v)}</text></g>})}
    <line x1={L} x2={L} y1={T} y2={h-B} stroke="currentColor" strokeOpacity=".35"/>
    <line x1={L} x2={w-R} y1={h-B} y2={h-B} stroke="currentColor" strokeOpacity=".35"/>
    {isGroup?clean.map((p,i)=>{
      const value=Number(p.mean),barWidth=Math.min(100,plotWidth/clean.length*.56),yValue=y(value),base=y(0)
      return <g key={i}><rect x={center(i)-barWidth/2} y={Math.min(yValue,base)} width={barWidth} height={Math.abs(yValue-base)} fill="#0d9488" opacity=".73"><title>{`${p.name||i+1}: ${whole(value)} records${p.n?` · n=${whole(p.n)}`:""}`}</title></rect><text x={center(i)} y={h-B+19} textAnchor="middle" fontSize="11" fill="currentColor">{String(p.name||i+1).slice(0,17)}</text></g>
    }):isHist?clean.map((p,i)=><rect key={i} x={x(Number(p.x))-plotWidth/clean.length*.44} y={y(Number(p.y))} width={plotWidth/clean.length*.88} height={Math.max(0,y(0)-y(Number(p.y)))} fill="#0d9488" opacity=".72"><title>{`Bin centre: ${displayed(p.x)} · Frequency: ${whole(p.y)}`}</title></rect>):clean.map((p,i)=><circle key={i} cx={x(Number(p.x))} cy={y(Number(p.y))} r="3.5" fill={isClusters?['#0d9488','#d97706','#7c3aed','#be185d','#2563eb','#65a30d','#db2777','#64748b'][Math.max(0,(Number(String(p.group||'').replace(/[^0-9]/g,''))||1)-1)%8]:'#0d9488'} opacity=".7"><title>{[p.row?`Record ${p.row}`:null,p.group||null,`${xLabel}: ${displayed(p.x)}`,`${yLabel}: ${displayed(p.y)}`,...Object.entries(p.values||{}).map(([key,value])=>`${key}: ${displayed(value)}`)].filter(Boolean).join(" · ")}</title></circle>)}
    {isHist&&typeof mean==='number'&&<line x1={x(mean)} x2={x(mean)} y1={T} y2={h-B} stroke="#2563eb" strokeWidth="2"/>}
    {isHist&&typeof mean==='number'&&typeof sd==='number'&&[mean-sd,mean+sd].filter(v=>v>=loX&&v<=hiX).map((v,i)=><line key={i} x1={x(v)} x2={x(v)} y1={T} y2={h-B} stroke="#b45309" strokeWidth="1.4" strokeDasharray="6 4"/>)}
    {normalPoints.length>0&&<polyline points={normalPoints.map(p=>p.join(',')).join(' ')} fill="none" stroke="#b45309" strokeWidth="2" strokeDasharray="5 4"/>}
    {!isGroup&&(timeTicks.length?timeTicks.map(v=><g key={v}><line x1={x(v)} x2={x(v)} y1={h-B} y2={h-B+5} stroke="currentColor"/><text x={x(v)} y={h-B+18} textAnchor="middle" fontSize="11" fill="currentColor">{axisX(v)}</text></g>):<><text x={L} y={h-B+22} fill="currentColor" fontSize="11">{axisX(loX)}</text><text x={w-R} y={h-B+22} textAnchor="end" fill="currentColor" fontSize="11">{axisX(hiX)}</text></>)}
    <text x={w/2} y={h-8} textAnchor="middle" fill="currentColor" fontSize="12">{xLabel}</text>{yLabel&&<text x={L} y={13} fill="currentColor" fontSize="11">{yLabel}</text>}
  </svg></div>
}

const clusterPalette=['#0d9488','#d97706','#7c3aed','#be185d','#2563eb','#65a30d','#db2777','#64748b']
function ClusterExplorer({points,variables,profiles}:{points:Point[];variables:string[];profiles:Array<{cluster:string;n:number;means:Record<string,number>}>}){
  const [axisX,setAxisX]=useState(variables[0]||'')
  const [axisY,setAxisY]=useState(variables[1]||'')
  const [scaled,setScaled]=useState(true)
  const xName=variables.includes(axisX)?axisX:variables[0]
  const yName=variables.includes(axisY)&&axisY!==xName?axisY:variables.find(v=>v!==xName)||''
  const standardized=useMemo(()=>{
    const out:Record<string,{mean:number;sd:number}>={}
    for(const variable of variables){const vals=points.map(p=>p.values?.[variable]).filter((v):v is number=>typeof v==='number'&&Number.isFinite(v));const mean=vals.reduce((a,b)=>a+b,0)/Math.max(vals.length,1);const sd=Math.sqrt(vals.reduce((a,b)=>a+(b-mean)**2,0)/Math.max(vals.length-1,1))||1;out[variable]={mean,sd}}
    return out
  },[points,variables.join('|')])
  const projected=points.map(p=>({...p,x:typeof p.values?.[xName]==='number'?(scaled?(p.values[xName]-standardized[xName].mean)/standardized[xName].sd:p.values[xName]):null,y:typeof p.values?.[yName]==='number'?(scaled?(p.values[yName]-standardized[yName].mean)/standardized[yName].sd:p.values[yName]):null}))
  const clusterNames=profiles.map(p=>p.cluster)
  const valueMeans=Object.fromEntries(variables.map(v=>{const vals=profiles.map(p=>Number(p.means?.[v])).filter(Number.isFinite);const mean=vals.reduce((a,b)=>a+b,0)/Math.max(vals.length,1);const sd=Math.sqrt(vals.reduce((a,b)=>a+(b-mean)**2,0)/Math.max(vals.length-1,1))||1;return [v,{mean,sd}]})) as Record<string,{mean:number;sd:number}>
  return <div className="sr-vis-explorer">
    <div className="sr-vis-controls"><label>X axis<select value={xName} onChange={e=>{setAxisX(e.target.value);if(e.target.value===yName)setAxisY(variables.find(v=>v!==e.target.value)||'')}}>{variables.map(v=><option key={v} value={v}>{v}</option>)}</select></label><label>Y axis<select value={yName} onChange={e=>{setAxisY(e.target.value);if(e.target.value===xName)setAxisX(variables.find(v=>v!==e.target.value)||'')}}>{variables.map(v=><option key={v} value={v}>{v}</option>)}</select></label><label className="sr-vis-toggle"><input type="checkbox" checked={scaled} onChange={e=>setScaled(e.target.checked)}/> Standardized axis values</label></div>
    <p className="sr6-muted">Changing axes changes only the visualization, not cluster assignments. Each dot represents one complete record. Hover to inspect its values.</p>
    <Plot points={projected} type="clusters" xLabel={`${xName}${scaled?' (standardized)':''}`} yLabel={`${yName}${scaled?' (standardized)':''}`}/>
    <div className="sr-vis-legend">{clusterNames.map((name,i)=><span key={name}><i style={{background:clusterPalette[i%clusterPalette.length]}}/>{name}</span>)}</div>
    <div style={{display:'flex',alignItems:'center',gap:12,flexWrap:'wrap',marginBottom:8}}>
      <h4 style={{margin:0}}>Cluster profile heatmap — all selected variables</h4>
      <details style={{flexBasis:'100%',border:'1px solid #b8ded9',borderRadius:10,padding:'10px 14px',background:'#f1faf9'}}>
        <summary style={{cursor:'pointer',fontWeight:600,color:'#075e59',listStyle:'revert'}} aria-label="How to read this heatmap">? How to read this heatmap</summary>
        <div style={{marginTop:12,color:'#18324a',lineHeight:1.6}}>
          <p><strong>Rows</strong> represent the numerical variables used in K-Means. <strong>Columns</strong> represent the clusters; the number in each column heading is the number of records assigned to that cluster.</p>
          <p><strong>Cell values</strong> show each cluster's mean for that variable in the original data units, such as RM for income or the original scale for Gini and poverty.</p>
          <p><strong>Cell colours compare cluster averages within the same variable row:</strong> teal means above the average of the displayed cluster means, orange means below it. Stronger shading indicates a larger relative difference. A neutral shade indicates a value close to that reference.</p>
          <p><strong>Do not compare colour strength across different rows.</strong> Income, expenditure, Gini and poverty have different scales. Higher values are not automatically better or worse.</p>
          <p><strong>Scatterplot versus heatmap:</strong> scatterplot colours identify which cluster an individual observation belongs to. Heatmap colours indicate the relative size of cluster averages; they do not identify clusters. Use the column headings to identify each cluster.</p>
          <p><strong>Example:</strong> if Cluster 1 has the highest poverty average, its poverty-row cell is coloured teal, even though teal is also used to identify Cluster 1 on the scatterplot. This is coincidence: the two charts use colours for different purposes.</p>
          <p style={{marginBottom:0}}><strong>Remember:</strong> the heatmap summarizes cluster averages, not every observation. Cluster numbers are labels, not rankings.</p>
        </div>
      </details>
    </div>
    <p className="sr6-muted">Colours compare cluster averages for each variable (relative to the other cluster averages). The number in each cell is the actual mean in the original units.</p>
    <div className="sr6-table-scroll"><table className="sr-vis-heatmap"><thead><tr><th>Variable</th>{profiles.map(p=><th key={p.cluster}>{p.cluster} (n={whole(p.n)})</th>)}</tr></thead><tbody>{variables.map(v=><tr key={v}><th>{v}</th>{profiles.map(p=>{const val=Number(p.means?.[v]);const z=(val-valueMeans[v].mean)/valueMeans[v].sd;return <td key={p.cluster} style={{background:Number.isFinite(z)?`rgba(${z>=0?'13,148,136':'194,106,54'},${Math.min(.5,.08+Math.abs(z)*.18)})`:undefined}} title={`${p.cluster} · ${v}: ${displayed(val)} · ${z>=0?'Above':'Below'} cluster-average reference`}>{displayed(val)}</td>})}</tr>)}</tbody></table></div>
    <p className="sr6-muted">Heatmap colour compares cluster profiles, not individual rows. Cluster numbers do not imply rankings.</p>
  </div>
}
// Build data-driven explanations from the R results. These describe the fitted
// exploratory analysis without inventing significance tests or causal claims.
type ExploratoryNarratives={simple:string[];detailed:string[]}
function buildExploratoryNarratives(method:Method,stats:Record<string,unknown>):ExploratoryNarratives|null{
  const percent=(v:number)=>`${(v*100).toFixed(1)}%`
  const fmt=(v:number)=>v.toLocaleString('en-MY',{maximumFractionDigits:3})
  if(method==='pca'){
    type Loading={variable:string;pc1:number;pc2:number}
    const rawVariance=Array.isArray(stats.explained_variance)?stats.explained_variance:[]
    const ev=rawVariance.map(Number).filter(Number.isFinite)
    const rawLoadings=Array.isArray(stats.loadings)?stats.loadings:[]
    const loadings=rawLoadings.filter((item):item is Loading=>
      item!==null&&typeof item==='object'&&typeof item.variable==='string'&&
      Number.isFinite(Number(item.pc1))&&Number.isFinite(Number(item.pc2)))
    if(ev.length<2||loadings.length<2)return null
    const top=(component:'pc1'|'pc2',count:number)=>[...loadings].sort((a,b)=>Math.abs(b[component])-Math.abs(a[component])).slice(0,count)
    const signed=(v:number)=>`${v>=0?'+':''}${v.toFixed(3)}`
    const describe=(component:'pc1'|'pc2')=>top(component,3).map(p=>`${p.variable} (${signed(p[component])})`).join(', ')
    const direction=(component:'pc1'|'pc2')=>{
      const leading=top(component,3)
      const positive=leading.filter(v=>v[component]>0).map(v=>v.variable)
      const negative=leading.filter(v=>v[component]<0).map(v=>v.variable)
      if(positive.length&&negative.length)return `Its leading positive-loading variables are ${positive.join(', ')}, while its leading negative-loading variables are ${negative.join(', ')}. This is a contrast between directions of standardized measurements, not a comparison of good versus bad outcomes.`
      if(positive.length)return `Its strongest contributions point in the positive direction (${positive.join(', ')}); higher component scores tend to align with higher standardized values for these measurements.`
      return `Its strongest contributions point in the negative direction (${negative.join(', ')}); higher component scores tend to align with lower standardized values for these measurements.`
    }
    // Interpret a component from the strongest *observed* loadings. Never
    // assume a fixed dataset or that positive scores mean better outcomes.
    const componentMeaning=(component:'pc1'|'pc2')=>{
      const ordered=top(component,loadings.length)
      const peak=Math.abs(ordered[0]?.[component]||0)
      if(peak<0.15)return 'No variable has a clearly prominent loading; review the complete loading table before assigning a substantive meaning.'
      const important=ordered.filter(item=>Math.abs(item[component])>=Math.max(0.25,peak*0.45)).slice(0,4)
      const positive=important.filter(item=>item[component]>0).map(item=>item.variable)
      const negative=important.filter(item=>item[component]<0).map(item=>item.variable)
      const names=(items:string[])=>items.join(items.length===2?' and ':', ')
      const dominant=ordered[0]
      const runnerUp=Math.abs(ordered[1]?.[component]||0)
      if(peak>=0.65&&(runnerUp<0.001||peak>=runnerUp*1.7)){
        return `This component is mainly associated with ${dominant.variable}, whose loading (${signed(dominant[component])}) is much stronger than the others. ${dominant[component]>0?'Higher':'Lower'} component scores generally align with higher standardized ${dominant.variable} values, holding the other loading contributions in mind. This is a descriptive interpretation, not an established real-world factor.`
      }
      if(positive.length&&negative.length){
        return `This component chiefly contrasts ${names(positive)} against ${names(negative)}. Higher scores tend to align with higher standardized ${names(positive)} and lower standardized ${names(negative)}; lower scores show the opposite pattern. The axis can be sign-reversed without changing the analysis.`
      }
      const same=positive.length?positive:negative
      return `This component primarily captures shared variation in ${names(same)}. ${positive.length?'Higher':'Lower'} component scores tend to align with higher standardized values of these variables. The component name should be treated as a descriptive summary of the loadings, not a validated latent construct.`
    }
    const cumulative=ev.reduce((sum,v)=>sum+v,0)
    const n=typeof stats.n==='number'&&Number.isFinite(stats.n)?`${whole(stats.n)} complete records`:'complete records'
    const rest=ev.slice(2).map((v,i)=>`PC${i+3}: ${percent(v)}`).join('; ')
    return {
      simple:[
        `What we found: PCA used ${n} and ${loadings.length} standardized variables. PC1 explains ${percent(ev[0])} of the variation and PC2 explains ${percent(ev[1])}; together they explain ${percent(ev[0]+ev[1])}.`,
        `What it means: PC1 is influenced most by ${top('pc1',2).map(v=>v.variable).join(' and ')}. PC2 is influenced most by ${top('pc2',2).map(v=>v.variable).join(' and ')}. These components summarize patterns across variables rather than measuring individual income, risk, or a probability.`,
        `Be careful: Component directions can be reversed without changing the PCA. The results describe variation; PCA does not test statistical significance or prove causation.`
      ],
      detailed:[
        `Analysis: ${n} were analyzed across ${loadings.length} standardized numerical variables. PC1 accounts for ${percent(ev[0])} of total standardized variance; PC2 accounts for ${percent(ev[1])}. The first two orthogonal components jointly explain ${percent(ev[0]+ev[1])}.`,
        `PC1 — dominant loadings: ${describe('pc1')}. ${direction('pc1')}`,
        `PC1 — what this component represents: ${componentMeaning('pc1')}`,
        `PC2 — dominant loadings: ${describe('pc2')}. ${direction('pc2')}`,
        `PC2 — what this component represents: ${componentMeaning('pc2')}`,
        ...(rest?[`Other components explain the remaining variance: ${rest}. Together all reported components account for ${percent(cumulative)}. The current R output provides variable loadings only for PC1 and PC2, so higher components cannot be assigned reliable variable-based interpretations here.`]:[]),
        `Interpretation: Each scatterplot point is an observation positioned by its PC1 and PC2 scores. Loadings are signed weights in standardized-variable directions, not percentages, p-values, or regression coefficients. A component's entire sign can be flipped without changing the solution.`,
        `Limitations: PCA is an exploratory dimensionality-reduction method. Scaling, correlated variables, outliers and the selected columns influence the solution. No null-hypothesis test or causal inference is provided.`
      ]
    }
  }
  if(method==='kmeans'){
    type Profile={cluster:string;n:number;means:Record<string,number>}
    const rawProfiles=Array.isArray(stats.cluster_profile)?stats.cluster_profile:[]
    const profiles=rawProfiles.filter((item):item is Profile=>
      item!==null&&typeof item==='object'&&typeof item.cluster==='string'&&
      typeof item.means==='object'&&item.means!==null&&Number.isFinite(Number(item.n)))
    if(profiles.length<2)return null
    const selected=Array.isArray(stats.selected_variables)?stats.selected_variables.filter((v):v is string=>typeof v==='string'):[]
    const variables=selected.length?selected:Object.keys(profiles[0].means)
    const nTotal=profiles.reduce((sum,p)=>sum+Number(p.n),0)
    if(!nTotal)return null
    const sizeSummary=profiles.map(p=>`${p.cluster}: ${whole(p.n)} records (${percent(Number(p.n)/nTotal)})`).join('; ')
    const profileSummary=profiles.map(p=>`${p.cluster} (${percent(Number(p.n)/nTotal)}): ${variables.map(v=>`${v} ${fmt(Number(p.means[v]))}`).join(', ')}`).join('; ')
    const compare=(variable:string)=>{
      const valid=profiles.map(p=>({cluster:p.cluster,value:Number(p.means?.[variable])})).filter(p=>Number.isFinite(p.value))
      if(valid.length<2)return null
      const highest=valid.reduce((a,b)=>b.value>a.value?b:a)
      const lowest=valid.reduce((a,b)=>b.value<a.value?b:a)
      if(highest.value===lowest.value)return `${variable}: the reported cluster averages are equal (${fmt(highest.value)}).`
      return `${variable}: ${highest.cluster} has the highest average (${fmt(highest.value)}), while ${lowest.cluster} has the lowest (${fmt(lowest.value)}).`
    }
    const allComparisons=variables.map(compare).filter((v):v is string=>v!==null)
    const ratio=typeof stats.between_total_ratio==='number'&&Number.isFinite(stats.between_total_ratio)?stats.between_total_ratio:null
    const separated=ratio!==null?`The between-cluster/total sum-of-squares ratio is ${fmt(ratio)} (${percent(ratio)}). It describes separation within this fitted sample, not an external validation score or proof that the chosen cluster count is optimal.`:''
    return {
      simple:[
        `What we found: K-Means divided ${whole(nTotal)} complete observations into ${profiles.length} clusters using ${variables.length} standardized numerical variables. Cluster sizes: ${sizeSummary}.`,
        `What it means: ${allComparisons.slice(0,Math.min(2,allComparisons.length)).join(' ')} Review the heatmap to compare the other selected measurements.`,
        `Be careful: The cluster numbers and scatterplot colours identify groups, not rankings. Cluster averages do not describe every individual record, and this exploratory method does not provide p-values.`
      ],
      detailed:[
        `Analysis: ${whole(nTotal)} complete observations were grouped into ${profiles.length} clusters. K-Means used standardized numerical variables to calculate Euclidean distances, although the profile means below are reported in the original measurement units. Cluster membership and sizes: ${sizeSummary}.`,
        `Profiles by cluster (original units): ${profileSummary}.`,
        `Highest-versus-lowest averages across clusters: ${allComparisons.join(' ')}`,
        ...(separated?[separated]:[]),
        `Interpretation: A cluster mean summarizes observations assigned to that group. Relative heatmap shading compares cluster means within each variable row, while the scatterplot colours identify membership. A larger numerical mean is not automatically a better or worse outcome.`,
        `Limitations: Cluster selection, feature scaling, outliers, correlated features and repeated observations can change the solution. Check stability, overlap and domain relevance before treating the clusters as meaningful real-world categories. K-Means performs no hypothesis test, so there is no statistical significance decision or p-value.`
      ]
    }
  }
  return null
}

function CorrelationScatter({points,xLabel,yLabel,showCurve}:{points:Point[];xLabel:string;yLabel:string;showCurve:boolean}){
  const clean=points.filter(p=>typeof p.x==='number'&&Number.isFinite(p.x)&&typeof p.y==='number'&&Number.isFinite(p.y)).map(p=>({x:Number(p.x),y:Number(p.y)}))
  if(clean.length<2)return <p className="sr6-muted">Too few valid data points for a scatterplot.</p>
  const w=590,h=290,L=54,R=24,T=24,B=50
  const minX=Math.min(...clean.map(p=>p.x)),maxX=Math.max(...clean.map(p=>p.x))
  const minY=Math.min(...clean.map(p=>p.y)),maxY=Math.max(...clean.map(p=>p.y))
  const spanX=Math.max(1e-9,maxX-minX),spanY=Math.max(1e-9,maxY-minY)
  const px=(v:number)=>L+(v-minX)/spanX*(w-L-R)
  const py=(v:number)=>h-B-(v-minY)/spanY*(h-B-T)
  // A descriptive, local weighted-linear smoother computed from DISPLAYED points only.
  // Not a formal regression model or correlation significance test.
  const sorted=[...clean].sort((a,b)=>a.x-b.x)
  const smooth:{x:number;y:number}[]=[]
  if(showCurve && sorted.length>=6 && spanX>1e-9){
    const count=Math.min(65,sorted.length),bandwidth=Math.max(6,Math.ceil(sorted.length*.42))
    for(let j=0;j<count;j++){
      const center=minX+spanX*j/(count-1)
      const distances=sorted.map(p=>Math.abs(p.x-center)).sort((a,b)=>a-b)
      const radius=Math.max(distances[Math.min(bandwidth-1,distances.length-1)]*1.001,spanX*.02)
      let sw=0,sxx=0,sy=0,sxy=0,sx=0
      for(const p of sorted){const u=Math.abs(p.x-center)/radius;if(u>=1)continue
        const wt=(1-u*u*u)**3;const dx=p.x-center
        sw+=wt;sx+=wt*dx;sxx+=wt*dx*dx;sy+=wt*p.y;sxy+=wt*dx*p.y
      }
      if(sw<=0)continue
      const denom=sw*sxx-sx*sx
      const fitted=Math.abs(denom)>1e-12?(sy*sxx-sx*sxy)/denom:sy/sw
      if(Number.isFinite(fitted))smooth.push({x:center,y:fitted})
    }
  }
  return <div className="sr13-scatter"><svg viewBox={`0 0 ${w} ${h}`} width="100%" role="img" aria-label={`${xLabel} versus ${yLabel} scatterplot with optional smoothed trend`}>
    {[0,.25,.5,.75,1].map(t=><g key={t}><line x1={L} x2={w-R} y1={T+(h-T-B)*t} y2={T+(h-T-B)*t} stroke="currentColor" opacity=".09"/><text x={L-7} y={py(minY+(1-t)*spanY)+4} fontSize="11" textAnchor="end" fill="currentColor">{Math.round(minY+(1-t)*spanY).toLocaleString()}</text></g>)}
    <line x1={L} x2={L} y1={T} y2={h-B} stroke="currentColor" opacity=".5"/><line x1={L} x2={w-R} y1={h-B} y2={h-B} stroke="currentColor" opacity=".5"/>
    {clean.map((p,i)=><circle key={i} cx={px(p.x)} cy={py(p.y)} r="3" fill="#0d9488" opacity=".64"><title>{p.x}, {p.y}</title></circle>)}
    {smooth.length>2&&<polyline fill="none" stroke="#c26a36" strokeWidth="2.6" points={smooth.map(p=>`${px(p.x).toFixed(2)},${py(p.y).toFixed(2)}`).join(' ')}/>}
    <text x={L} y={h-B+18} fontSize="11" fill="currentColor">{minX.toLocaleString()}</text><text x={w-R} y={h-B+18} fontSize="11" textAnchor="end" fill="currentColor">{maxX.toLocaleString()}</text>
    <text x={w/2} y={h-9} fontSize="12" textAnchor="middle" fill="currentColor">{xLabel}</text><text x={L} y={14} fontSize="12" fill="currentColor">{yLabel}</text>
  </svg><p className="sr6-muted">{showCurve?'Orange line: descriptive locally smoothed trend fitted to displayed sample points; it is not a correlation coefficient or a prediction model.':'Trend curve hidden. Correlation statistics still use all eligible pairs.'}</p></div>
}
function IsInfo({name,onClick}:{name:string;onClick:(name:string)=>void}){return <button type="button" className="sr6-info" title={`Explain ${name}`} onClick={()=>onClick(name)} aria-label={`Explain ${name}`}>?</button>}
function ResearchTable({table,alpha,onTerm}:{table:ReportTable;alpha:number;onTerm:(s:string)=>void}){
  const cols=Array.isArray(table.columns)?table.columns:[],rows=Array.isArray(table.rows)?table.rows:[]
  const computedSignificance=cols.some(c=>/hol[m]? p-value|p-value|raw p-value/i.test(c))&&!cols.some(c=>/^significance$/i.test(c))
  const pIndex=cols.findIndex(c=>/holm p-value|adjusted p-value/i.test(c))>=0?cols.findIndex(c=>/holm p-value|adjusted p-value/i.test(c)):cols.findIndex(c=>/^p-value$|^p$|raw p-value/i.test(c))
  function termFor(col:string){
    const name=col.trim()
    if(/^n$|^paired n$/i.test(name))return 'n'
    if(/^mean$/i.test(name))return 'Mean'
    if(/^median$/i.test(name))return 'Median'
    if(/^sd$|std\.? dev\.?/i.test(name))return 'SD'
    if(/skewness/i.test(name))return 'Skewness'
    if(/holm|adjusted p/i.test(name))return 'Adjusted p-value'
    if(/p-value|^p$/i.test(name))return 'p-value'
    if(/^ss$|sum of squares/i.test(name))return 'SS'
    if(/^ms$|mean square/i.test(name))return 'MS'
    if(/^df$|degrees of freedom/i.test(name))return 'df'
    if(/^F$|F-statistic/i.test(name))return 'F-statistic'
    if(/^t$|t-statistic/i.test(name))return 't-statistic'
    if(/^r$|correlation/i.test(name))return 'Correlation (r)'
    if(/significance/i.test(name))return 'Significance'
    if(/effect size|eta-squared/i.test(name))return 'Effect size'
    return ''
  }
  const formatCell=(value:unknown,col:string)=>value!==null&&typeof value==='object'?'—':/^n$|^paired n$|^size$|^df$|degrees of freedom/i.test(col)?whole(value):/p-value|^p$/i.test(col)?pText(value):typeof value==='string'?value:displayed(value)
  return <section className="sr6-table"><h4>{table.name}</h4><div className="sr6-table-scroll"><table><thead><tr>{cols.map((col,i)=><th key={i}>{col}{termFor(col)&&<IsInfo name={termFor(col)} onClick={onTerm}/>}</th>)}{computedSignificance&&pIndex>=0&&<th>Significance <IsInfo name="Significance" onClick={onTerm}/></th>}</tr></thead><tbody>{rows.map((r,i)=><tr key={i}>{cols.map((col,j)=><td key={j}>{formatCell(Array.isArray(r)?r[j]:null,col)}</td>)}{computedSignificance&&pIndex>=0&&<td>{Array.isArray(r)&&typeof r[pIndex]==='number'?<span className={r[pIndex]<alpha?'sr6-positive':'sr6-muted'}>{r[pIndex]<alpha?'Significant':'Not significant'}</span>:'—'}</td>}</tr>)}</tbody></table></div></section>
}

function StatisticalStudioInner({file,sheet,columns,rowCount,initialColumn,initialMetric}:Prop){
  const numeric=useMemo(()=>columns.filter(c=>numericType(c.type)).map(c=>c.name),[columns])
  const measures=useMemo(()=>numeric.filter(n=>!isYear(n)&&!isId(n)),[numeric])
  const cats=useMemo(()=>columns.filter(c=>!numericType(c.type)&&!/^(year|date|time|datetime)$/i.test(c.type)&&!isId(c.name)).map(c=>c.name),[columns])
  const times=useMemo(()=>columns.filter(c=>/date|time|^year$/i.test(c.type)||(numericType(c.type)&&isYear(c.name))).map(c=>c.name),[columns])
  const suggested=useMemo(()=>{
    const yes=(m:Method)=>{if(m==='categorical_describe')return cats.length>0;if(['describe','normality'].includes(m))return measures.length>=1;if(m==='correlation_matrix'||m==='linear'||m==='pca'||m==='kmeans')return measures.length>=2;if(m==='logistic')return columns.some(c=>numeric.includes(c.name)&&c.unique===2)&&measures.length>=2;if(m==='trend')return times.length>0&&measures.length>0;if(['ttest','wilcoxon'].includes(m))return measures.length>0&&columns.some(c=>cats.includes(c.name)&&c.unique===2);if(['anova','kruskal'].includes(m))return measures.length>0&&cats.length>0;if(m==='chisquare'||m==='fisher')return cats.length>=2;return false}
    return catalog.filter(m=>yes(m.key)).map(m=>m.key)
  },[columns,measures,cats,times,numeric])
  const preferred=useMemo(()=>measures.find(n=>/income|wages|salary|pendapatan|gaji/i.test(n))||measures.find(n=>/age|umur/i.test(n))||measures[0]||'', [measures])
  const req=useRef<AbortController|null>(null)
  const [goalMode,setGoalMode]=useState<'suggested'|'all'>('suggested')
  const [method,setMethod]=useState<Method>('describe')
  const [x,setX]=useState(''),[y,setY]=useState(''),[group,setGroup]=useState(''),[time,setTime]=useState('')
  const [variables,setVariables]=useState<string[]>([]),[outcomes,setOutcomes]=useState<string[]>([]),[rawPredictors,setPredictors]=useState<string[]>([])
  // Regression must never submit its outcome as a predictor, even when a hidden selection is stale.
  const predictors=useMemo(()=>method==='linear'||method==='logistic'?rawPredictors.filter(v=>v!==x):rawPredictors,[method,x,rawPredictors])
  useEffect(()=>{if(method==='linear'||method==='logistic')setPredictors(old=>old.includes(x)?old.filter(v=>v!==x):old)},[method,x])
  const [predictorSearch,setPredictorSearch]=useState('')
  const [variant,setVariant]=useState('pearson'),[clusters,setClusters]=useState(3)
  const [anovaType,setAnovaType]=useState<AnovaType>('one_way'),[anovaFactors,setAnovaFactors]=useState<string[]>([]),[anovaCovariates,setAnovaCovariates]=useState<string[]>([]),[posthocOpen,setPosthocOpen]=useState(false)
  const [alpha,setAlpha]=useState('0.05'),[adjust,setAdjust]=useState(true),[language,setLanguage]=useState<Level>('simple')
  const [guide,setGuide]=useState(false),[contextOpen,setContextOpen]=useState(false)
  const [datasetTitle,setDatasetTitle]=useState(''),[rowUnit,setRowUnit]=useState('Unknown'),[description,setDescription]=useState('')
  const [result,setResult]=useState<StatResult|null>(null),[error,setError]=useState(''),[busy,setBusy]=useState(false),[normal,setNormal]=useState(false)
  const [readiness,setReadiness]=useState<Readiness|null>(null)
  const [pairKey,setPairKey]=useState(''),[showMatrix,setShowMatrix]=useState(true),[showCurve,setShowCurve]=useState(true),[info,setInfo]=useState('')
  const [predictionOpen,setPredictionOpen]=useState(false)
  const [categoryLevels,setCategoryLevels]=useState<Record<string,string[]>>({})
  const [referenceLevels,setReferenceLevels]=useState<Record<string,string>>({})
  const methodGroups=[
    {name:'Descriptive & distributions',keys:['describe','categorical_describe','normality']},
    {name:'Correlation',keys:['correlation_matrix']},
    {name:'Group comparisons',keys:['ttest','paired_ttest','wilcoxon','paired_wilcoxon','kruskal','chisquare','fisher']},
    {name:'ANOVA',keys:['anova']},
    {name:'Regression',keys:['linear','logistic']},
    {name:'Exploratory methods',keys:['trend','pca','kmeans']},
  ] as const
  const current=catalog.find(m=>m.key===method)||catalog[0]
  const allItems=catalog
  const visible=allItems.filter(m=>goalMode==='all'||suggested.includes(m.key))
  const activePair:Pair|undefined=(result?.stats?.pair_results as Pair[]|undefined)?.find(p=>`${p.a}|${p.b}`===pairKey) ?? (result?.stats?.pair_results as Pair[]|undefined)?.[0]
  const pairs=result?.method==='correlation_matrix'?(result.stats?.pair_results as Pair[]|undefined)||[]:[]
  const matrixVariables=(result?.stats.variables as string[]|undefined)||[]
  const alphaNumber=Number(alpha)
  const select=(opts:string[],val:string,fn:(v:string)=>void,placeholder='Select variable')=><select value={opts.includes(val)?val:''} onChange={e=>fn(e.target.value)}><option value="">{placeholder}</option>{opts.map(v=><option key={v} value={v}>{v}</option>)}</select>
  const checkList=(opts:string[],selected:string[],set:(v:string[])=>void,exclude?:string)=><div className="sr6-checklist">{opts.filter(v=>v!==exclude).map(v=><label key={v}><input type="checkbox" checked={selected.includes(v)} onChange={e=>set(e.target.checked?[...selected,v]:selected.filter(z=>z!==v))}/>{v}</label>)}{!opts.length&&<span className="sr6-muted">No matching variables in this worksheet.</span>}</div>
  useEffect(()=>{const chosen=initialColumn&&measures.includes(initialColumn)?initialColumn:preferred;setX(chosen);setY(measures.find(n=>n!==chosen)||'');setGroup(cats[0]||'');setAnovaFactors(cats.slice(0,2));setAnovaCovariates(measures.filter(n=>n!==chosen).slice(0,1));setAnovaType('one_way');setTime(times[0]||'');setVariables(measures.slice(0,Math.min(3,measures.length)));setOutcomes(chosen?[chosen]:[]);setPredictors(measures.filter(n=>n!==chosen).slice(0,2));setResult(null);setError('')},[file,sheet,initialColumn,preferred,measures.join(','),cats.join(','),times.join(',')])
  useEffect(()=>{if(goalMode==='suggested'&&suggested.length&&!suggested.includes(method))switchMethod(suggested[0])},[goalMode,suggested.join(',')])
  // Fetch actual categorical levels rather than guessing them from the column metadata.
  // A chosen reference is passed to R; the fitted model uses R's treatment contrasts.
  useEffect(()=>{
    const relevant=(method==='linear'||method==='logistic')?predictors.filter(n=>cats.includes(n)):[]
    const controller=new AbortController()
    if(!relevant.length){setCategoryLevels({});setReferenceLevels({});return ()=>controller.abort()}
    Promise.all(relevant.map(async name=>{
      try{return {name,levels:await callCategoryValues(file,sheet,name,controller.signal)}}
      catch{return {name,levels:[] as string[]}}
    })).then(items=>{
      if(controller.signal.aborted)return
      const levels:Record<string,string[]>={}
      for(const item of items)levels[item.name]=item.levels
      setCategoryLevels(levels)
      setReferenceLevels(old=>{
        const next:Record<string,string>={}
        for(const item of items)if(item.levels.length)next[item.name]=item.levels.includes(old[item.name])?old[item.name]:item.levels[0]
        return JSON.stringify(old)===JSON.stringify(next)?old:next
      })
    })
    return ()=>controller.abort()
  },[method,predictors.join(','),cats.join(','),sheet,file])

  useEffect(()=>{req.current?.abort();req.current=null;setBusy(false);setResult(null);setReadiness(null);setPosthocOpen(false);setError('')},[method,x,y,group,time,variant,variables.join(','),outcomes.join(','),predictors.join(','),clusters,alpha,anovaType,anovaFactors.join(','),anovaCovariates.join(','),JSON.stringify(referenceLevels),file,sheet])
  useEffect(()=>()=>{req.current?.abort()},[file,sheet])
  function switchMethod(m:Method){req.current?.abort();req.current=null;setBusy(false);setResult(null);setError('');setMethod(m);setGuide(false);setPairKey('');if(m==='chisquare'||m==='fisher'){setX(cats[0]||'');setY(cats[1]||'')}else if(m==='categorical_describe'){setX(cats[0]||'')}else if(m==='logistic'){const bin=columns.find(c=>numeric.includes(c.name)&&c.unique===2)?.name;setX(bin||preferred)}else{setX(initialColumn&&measures.includes(initialColumn)?initialColumn:preferred);setY(measures.find(n=>n!==preferred)||'')}setGroup(columns.find(c=>cats.includes(c.name)&&c.unique===2)?.name||cats[0]||'');setAnovaFactors(cats.slice(0,2));setAnovaCovariates(measures.filter(n=>n!==preferred).slice(0,1));setAnovaType('one_way');setPosthocOpen(false);setVariables(measures.slice(0,Math.min(3,measures.length)));setOutcomes(preferred?[preferred]:[]);setPredictors(measures.filter(n=>n!==preferred).slice(0,2))}
  function validate():string{
    if(method==='categorical_describe')return !cats.includes(x)?'Choose a categorical variable.':''
    if(method==='correlation_matrix')return variables.length<2?'Select at least two numerical variables.':''
    if(method==='anova'){
      const factors=anovaType==='one_way'||anovaType==='welch'?[group]:anovaFactors
      const minFactors=anovaType==='two_way'||anovaType==='factorial'?2:1
      const maxFactors=anovaType==='factorial'?3:anovaType==='one_way'||anovaType==='welch'?1:2
      if(factors.length<minFactors||factors.length>maxFactors||factors.some(z=>!z))return `Choose ${minFactors}${minFactors===maxFactors?'':`–${maxFactors}`} categorical grouping factor(s).`
      const minOutcomes=anovaType==='manova'?2:1
      const maxOutcomes=anovaType==='manova'?6:anovaType==='one_way'||anovaType==='welch'?8:1
      if(outcomes.length<minOutcomes||outcomes.length>maxOutcomes)return `Choose ${minOutcomes}${minOutcomes===maxOutcomes?'':`–${maxOutcomes}`} numerical outcome(s).`
      if(anovaType==='ancova'&&(anovaCovariates.length<1||anovaCovariates.length>3))return 'ANCOVA requires 1 to 3 numerical covariates.'
      if(new Set([...factors,...outcomes,...(anovaType==='ancova'?anovaCovariates:[])]).size!==factors.length+outcomes.length+(anovaType==='ancova'?anovaCovariates.length:0))return 'Use different columns for factors, outcomes and covariates.'
      return ''
    }
    if(method==='pca'||method==='kmeans')return predictors.length<2?'Select at least two numerical variables.':''
    if(!x)return 'Choose the primary variable or outcome before running.'
    if(dual.has(method)&&(!y||x===y))return 'Choose two different variables.'
    if(grouped.has(method)&&!group)return 'Choose a categorical group variable.'
    if(method==='trend'&&!time)return 'Select a year or time column.'
    if(['linear','logistic'].includes(method)&&!predictors.length)return 'Select at least one predictor.'
    return ''
  }
  async function analyze(acknowledgeWarnings=false){
    const bad=validate();if(bad){setReadiness(null);setError(bad);return}
    req.current?.abort();const controller=new AbortController();req.current=controller
    setBusy(true);setError('');setPairKey('');setResult(null);setPredictionOpen(false)
    const opts={method,x,y,group,time,variables,outcomes,predictors,variant,clusters,anova_type:anovaType,factors:anovaFactors,covariates:anovaCovariates,
      alpha:alphaNumber,reference_levels:referenceLevels,context:datasetTitle.trim(),row_unit:rowUnit,description:description.trim()}
    try{
      // Readiness is calculated on the actual selected dataset, before the test runs.
      const preflight=method==='categorical_describe'?{status:'ready' as const,label:'Ready',issues:[],checked:[],observations:rowCount||0}:await callReadiness(file,sheet,opts,controller.signal)
      if(controller.signal.aborted)return
      setReadiness(preflight)
      if(preflight.status==='cannot_run'||(preflight.status==='review_required'&&!acknowledgeWarnings))return
      const v=await callStats(file,sheet,opts,controller.signal)
      if(!controller.signal.aborted){
        setResult(v)
        if(v.readiness)setReadiness(v.readiness)
        if(v.method==='correlation_matrix'){
          const first=(v.stats.pair_results as Pair[]|undefined)?.[0]
          if(first)setPairKey(`${first.a}|${first.b}`)
        }
      }
    }catch(e){if(!controller.signal.aborted)setError(e instanceof Error?e.message:String(e))}
    finally{if(req.current===controller){req.current=null;setBusy(false)}}
  }
  function exportResult(){if(!result)return;const narrative=(result.method==='pca'||result.method==='kmeans')?buildExploratoryNarratives(result.method,result.stats):null;const lines=[['Stat Studio — Statistical analysis',result.title],['Method',method],...(method==='anova'?[['ANOVA design',anovaType]]:[]),['Significance threshold (alpha)',alpha],['Dataset title',datasetTitle||'Not specified'],['Unit of observation',rowUnit],['Simple interpretation',narrative?.simple.join(' ')||result.interpretations?.simple||''],['Detailed interpretation',narrative?.detailed.join(' ')||result.interpretations?.detailed||''],['Warnings',normalizeWarnings(result.warnings).join(' | ')],['Statistical readiness',result.readiness?.label||readiness?.label||'Not checked'],['Readiness issues',(result.readiness?.issues||readiness?.issues||[]).map(i=>`${i.severity}: ${i.title}; ${i.detail}; ${i.action}`).join(' | ')]]
    if(result.method==='linear'||result.method==='logistic'){
      const equation=result.stats.model_equation
      if(typeof equation==='string')lines.push(['Fitted model equation',equation])
      const refs=result.stats.reference_levels
      if(refs&&typeof refs==='object')for(const [name,value] of Object.entries(refs))lines.push([`Reference category: ${name}`,String(value)])
      const terms=result.stats.model_terms
      const items=Array.isArray(terms)?terms:terms&&typeof terms==='object'?[terms]:[]
      for(const item of items)if(item&&typeof item==='object'){
        const term=item as ModelTerm
        lines.push([`Coefficient interpretation: ${term.label||term.term}`,term.interpretation||''])
      }
    }
    for(const table of result.tables||[]){lines.push([],['TABLE: '+table.name],table.columns);for(const r of table.rows)lines.push(r.map(v=>v==null?'':String(v)))}
    if(result.posthoc){lines.push([],['FOLLOW-UP COMPARISONS',result.posthoc.method],['Notes',result.posthoc.summary],['Interpretation',result.posthoc.interpretation||'']);for(const table of result.posthoc.tables){lines.push([],['TABLE: '+table.name],table.columns);for(const r of table.rows)lines.push(r.map(v=>v==null?'':String(v)))}}
    download(lines.map(row=>row.map(csv).join(',')).join('\r\n'),`stat_studio_${method}_results.csv`)}
  const pval=(result?.method==='anova'&&Array.isArray(result.stats.outcomes)&&result.stats.outcomes.length>1)?null:typeof result?.stats?.p==='number'?result.stats.p:null
  const decision=pval===null?null:pval<alphaNumber
  const resultTitle=datasetTitle.trim()?`${result?.title} — ${datasetTitle.trim()}`:result?.title
  const rawTerms=result?.stats?.model_terms
  const modelTerms:ModelTerm[]=Array.isArray(rawTerms)?rawTerms as ModelTerm[]:(rawTerms&&typeof rawTerms==='object'?[rawTerms as ModelTerm]:[])
  const resultRefs=result?.stats?.reference_levels&&typeof result.stats.reference_levels==='object'?result.stats.reference_levels as Record<string,string>:{ }
  const exploratoryNarrative=result&&(result.method==='pca'||result.method==='kmeans')?buildExploratoryNarratives(result.method,result.stats):null

  const referenceControls = predictors.some(n=>cats.includes(n)) ? (
    <section className="sr9-reference-picker">
         <strong className="sr6-subhead">Reference categories for categorical predictors <IsInfo name="Reference category" onClick={setInfo}/></strong>
         <p className="sr6-muted">Choose which group each coefficient compares against. You do not need to code Female or Male as 0 and 1. Changing the reference changes comparisons, not fitted predictions.</p>
         <div className="sr6-form-grid">{predictors.filter(n=>cats.includes(n)).map(n=><label key={n}>{n} — reference category
           <select value={referenceLevels[n]||''} disabled={!categoryLevels[n]?.length} onChange={e=>setReferenceLevels(old=>({...old,[n]:e.target.value}))}>
             {!categoryLevels[n]?.length?<option value="">Default category (loading/unavailable)</option>:categoryLevels[n].map(level=><option key={level} value={level}>{level}</option>)}
           </select>
         </label>)}</div>
       </section>
  ) : null
  const analysisContent = (
    <>
      {method==='logistic'&&referenceControls}
    <section className="sr6-panel sr6-step"><div className="sr6-heading"><span className="sr6-step-number">{method==='logistic'?'GLM':'3'}</span><div><h3>{method==='logistic'?'Optional GLM inference settings':'Analysis settings and readiness'}</h3><p>A recommendation is not an automatic guarantee that a statistical test is valid.</p></div></div><div className="sr6-settings">{method!=='pca'&&method!=='kmeans'&&method!=='categorical_describe'&&<label>Significance threshold (α) <IsInfo name="α (alpha)" onClick={setInfo}/><select value={alpha} onChange={e=>setAlpha(e.target.value)}><option value="0.05">0.05 — 5% (usual default)</option><option value="0.01">0.01 — 1%</option><option value="0.10">0.10 — 10%</option></select></label>}{method==='correlation_matrix'&&<label className="sr6-toggle"><input type="checkbox" checked={adjust} onChange={e=>setAdjust(e.target.checked)}/>Use Holm-adjusted p-values for matrix decisions</label>}</div><div className="sr6-readiness"><span>Check before running</span><p>{current.watch} Missing values, adequate sample size, sampling design and assumptions can affect the validity of results.</p></div>{readiness&&<ReadinessPanel report={readiness}/>}
      <div className="sr6-actions"><button type="button" className="sr6-primary" onClick={()=>analyze(false)} disabled={busy}>{busy?'Checking / calculating…':'Check suitability & run'}</button>{readiness?.status==='review_required'&&!result&&!busy&&<button type="button" className="sr7-continue" onClick={()=>analyze(true)}>Run despite warnings</button>}{busy&&<button type="button" className="sr6-light-btn" onClick={()=>{req.current?.abort();req.current=null;setBusy(false);setError('Calculation cancelled.')}}>Cancel</button>}</div>{error&&<div role="alert" className="sr6-error">{error}</div>}</section>
    {result&&<section className="sr6-panel sr6-results"><div className="sr6-result-header"><div><span className="sr6-overline">{method==='logistic'?'GLM · STATISTICAL INFERENCE':'4 · RESULTS'}</span><h3>{resultTitle}</h3></div><button type="button" className="sr6-light-btn" onClick={exportResult}>Download results (CSV)</button></div>
      {result.readiness&&<div className="sr7-result-readiness"><ReadinessPanel report={result.readiness} heading="Assumptions & data suitability"/></div>}
      {result.method==='anova'&&result.posthoc&&<section className="sr8-posthoc">
        <div className="sr8-posthoc-head"><div><h4>Compare groups / Follow-up tests</h4><p><strong>{result.posthoc.method}</strong> · {result.posthoc.available?'Pairwise or follow-up results available':'No automatic comparisons available'}</p></div>
          <button type="button" className="sr6-light-btn" onClick={()=>setPosthocOpen(v=>!v)} aria-expanded={posthocOpen}>{posthocOpen?'Hide comparisons −':'Compare groups +'}</button></div>
        {posthocOpen&&<div className="sr8-posthoc-content"><p className="sr6-muted">{result.posthoc.summary||'Review the following comparisons in context.'}</p>{result.posthoc.interpretation&&<p className="sr8-posthoc-interpretation">{result.posthoc.interpretation}</p>}
          {result.posthoc.tables.length?result.posthoc.tables.map((t,i)=><ResearchTable key={`posthoc-${t.name}-${i}`} table={t} alpha={alphaNumber} onTerm={setInfo}/>):<p>No valid automatic pairwise comparisons were calculated. Review the assumptions and model structure before selecting follow-up tests.</p>}
          <p className="sr6-footnote">A post-hoc result reports estimated differences or follow-up evidence. Statistical significance alone does not establish causation or practical importance.</p></div>}
      </section>}

      {['linear','logistic'].includes(result.method)&&<div className="sr6-model-result">
        <h4>Final fitted model</h4>
        <p><strong>Overall model:</strong> {String(result.stats.overall_significance||'Review the overall model test below.')}. This is different from whether an individual coefficient is significant.</p>
        {typeof result.stats.model_equation==='string'&&<p className="sr6-equation">{result.stats.model_equation}</p>}
        {Object.keys(resultRefs).length>0&&<p className="sr9-reference-summary"><strong>Reference categories:</strong> {Object.entries(resultRefs).map(([k,v])=>`${k}: ${v}`).join(' · ')}</p>}
        <details className="sr9-model-details"><summary>Explain this model</summary><div className="sr9-model-explanations">
          {modelTerms.length?modelTerms.map((term,i)=><article key={`${term.term}-${i}`}>
            <div className="sr9-explanation-head"><strong>{term.label||term.term}</strong><span className="sr9-term-status">{term.estimate==null?'Not estimable':term.p==null?'Not testable':term.p<alphaNumber?'Significant':'Not significant'} · p {pText(term.p)}</span></div>
            <p>{term.interpretation||'The coefficient interpretation is unavailable.'}</p>
          </article>):<p>No individual coefficient explanations are available. Review the coefficient table.</p>}
          <p className="sr6-footnote">Comparisons hold other predictors constant. The fitted model describes associations, not automatically causal effects.</p>
        </div></details>
        <details className="sr9-model-details"><summary>Model performance &amp; assumptions</summary><div className="sr9-model-explanations">
          {result.method==='linear'?<p><strong>R²:</strong> {displayed(result.stats.r_squared)} · <strong>Adjusted R²:</strong> {displayed(result.stats.adjusted_r_squared)} · <strong>Training RMSE:</strong> {displayed(result.stats.rmse_training)}. These describe in-sample fit, not confirmed predictive accuracy.</p>:<p><strong>AIC:</strong> {displayed(result.stats.aic)} · <strong>McFadden pseudo-R²:</strong> {displayed(result.stats.mcfadden_pseudo_r_squared)}. Pseudo-R² is not the same as linear R². Check class balance, convergence, and calibration.</p>}
          <p><button type="button" className="sr6-light-btn" onClick={()=>setInfo('R²')}>What is R²?</button> <button type="button" className="sr6-light-btn" onClick={()=>setInfo('Adjusted R²')}>Adjusted R²?</button> <button type="button" className="sr6-light-btn" onClick={()=>setInfo('RMSE')}>RMSE?</button></p>
          <p>Higher R² or Adjusted R² can describe better fit to the same outcome and observations, but neither guarantees accuracy on new data. Lower out-of-sample RMSE is generally better when comparable. Logistic pseudo-R² is NOT interchangeable with linear R².</p>
          <p>Review readiness, residuals or probability diagnostics, influential observations, and how samples were collected. Statistical significance does not prove causality.</p>
        </div></details>
        <details className="sr9-model-details"><summary>Review model variables &amp; non-estimable coefficients</summary><p>Significant coefficients describe supported associations, but nonsignificant variables can still be useful for prediction or adjusting for confounding. Do not remove predictors solely because p is above alpha.</p><div className="sr9-model-explanations">{modelTerms.filter(t=>t.kind!=='intercept').map((term,i)=><article key={`review-${i}`}><strong>{term.label||term.term}</strong><p>{term.estimate==null?'Not estimable: the model could not identify a unique coefficient. Inspect overlapping predictors and sparse category combinations. This is NOT a nonsignificant result.':term.p==null?'Statistical evidence is unavailable for this coefficient.':term.p<alphaNumber?`Significant association (p ${pText(term.p)}); practical importance still requires review.`:`Not statistically significant (p ${pText(term.p)}). Consider whether the variable is substantively necessary, but avoid automatic p-value deletion.`}</p></article>)}</div></details>
        <button type="button" className="sr10-predict-toggle" onClick={()=>setPredictionOpen(value=>!value)} aria-expanded={predictionOpen}>
          <span>Try Prediction</span><span aria-hidden="true">{predictionOpen?'−':'+'}</span>
        </button>
        {predictionOpen&&<PredictionCalculator file={file} sheet={sheet} method={result.method as 'linear'|'logistic'} outcome={x} predictors={predictors}
          schema={(result.stats.predictor_schema&&typeof result.stats.predictor_schema==='object'?result.stats.predictor_schema:{}) as Record<string,PredictorSpec>} referenceLevels={resultRefs}/>}
      </div>}
      {['linear','logistic'].includes(result.method)&&<div className="sr6-kpis">{Object.entries(result.stats).filter(([k,v])=>['r_squared','aic','p','n'].includes(k)&&(typeof v==='number'||typeof v==='string')).map(([k,v])=><div key={k}><small>{readable(k)}{['n','mean','median','sd','skewness'].includes(k)&&<IsInfo name={k==='n'?'n':k==='sd'?'SD':k==='skewness'?'Skewness':k==='mean'?'Mean':'Median'} onClick={setInfo}/>}</small><strong>{k==='p'?pText(v):k==='n'?whole(v):displayed(v)}</strong></div>)}</div>}
      {result.method==='correlation_matrix'&&pairs.length>0?<div className="sr6-correlation"><div className="sr6-results-top"><strong>All selected variable pairs</strong><div className="sr6-switch sr6-small-switch"><button type="button" className={showMatrix?'active':''} onClick={()=>setShowMatrix(true)}>Correlation matrix</button><button type="button" className={!showMatrix?'active':''} onClick={()=>setShowMatrix(false)}>Research table</button></div></div>
       {showMatrix?<div className="sr6-table-scroll"><table className="sr6-matrix"><thead><tr><th>Variable</th>{matrixVariables.map(v=><th key={v}>{v}</th>)}</tr></thead><tbody>{matrixVariables.map(a=><tr key={a}><th>{a}</th>{matrixVariables.map(b=>{const pair=pairs.find(p=>(p.a===a&&p.b===b)||(p.a===b&&p.b===a));const active=activePair&&pair&&((activePair.a===pair.a&&activePair.b===pair.b));return <td key={b}>{a===b?<span>1.000</span>:<button type="button" className={`sr6-matrix-cell ${active?'selected':''}`} onClick={()=>pair&&setPairKey(`${pair.a}|${pair.b}`)} style={{color:pair?.r!=null?(pair.r>=0?'#0b766c':'#be4358'):undefined}} title={`${a} vs ${b}`}>{pair?.r==null?'—':displayed(pair.r)}</button>}</td>})}</tr>)}</tbody></table></div>
       :<div className="sr6-table-scroll"><table><thead><tr><th>Variable 1</th><th>Variable 2</th><th>r / ρ / τ <IsInfo name="Correlation (r)" onClick={setInfo}/></th><th>Relationship</th><th>Raw p <IsInfo name="p-value" onClick={setInfo}/></th><th>Holm p <IsInfo name="Adjusted p-value" onClick={setInfo}/></th><th>n</th><th>Significance</th></tr></thead><tbody>{pairs.map(p=><tr key={`${p.a}|${p.b}`}><td><button className="sr6-row-link" onClick={()=>setPairKey(`${p.a}|${p.b}`)}>{p.a}</button></td><td>{p.b}</td><td>{displayed(p.r)}</td><td>{p.r==null?'Unavailable':`${classify(p.r)} ${p.r>=0?'positive':'negative'}`}</td><td>{pText(p.p)}</td><td>{pText(p.p_adjusted)}</td><td>{p.n}</td><td>{(adjust?p.p_adjusted:p.p)==null?'—':(adjust?p.p_adjusted!:p.p!)<alphaNumber?'Significant':'Not significant'}</td></tr>)}</tbody></table></div>}
       <details className="sr6-pair-summary"><summary>Read an explanation for every selected variable pair</summary><div className="sr6-pair-summary-text"><p>{result.interpretations?.[language]||'The full correlation table lists all pairs.'}</p></div></details>
       {activePair&&<div className="sr6-pair-detail"><div className="sr13-pair-controls"><label>Choose variable pair for scatterplot<select value={`${activePair.a}|${activePair.b}`} onChange={e=>setPairKey(e.target.value)}>{pairs.map(p=><option key={`${p.a}|${p.b}`} value={`${p.a}|${p.b}`}>{p.a} × {p.b}</option>)}</select></label><label className="sr6-toggle"><input type="checkbox" checked={showCurve} onChange={e=>setShowCurve(e.target.checked)}/> Show smooth trend curve</label></div><div className="sr6-pair-header"><h4>{activePair.a} × {activePair.b}</h4><span className={(adjust?activePair.p_adjusted:activePair.p)!=null&&(adjust?activePair.p_adjusted!:activePair.p!)<alphaNumber?'sr6-positive':'sr6-muted'}>{(adjust?activePair.p_adjusted:activePair.p)==null?'Not testable':(adjust?activePair.p_adjusted!:activePair.p!)<alphaNumber?'Significant':'Not significant'}</span></div><div className="sr6-kpis"><div><small>Correlation</small><strong>{displayed(activePair.r)}</strong></div><div><small>{adjust?'Holm-adjusted p':'Raw p-value'}</small><strong>{pText(adjust?activePair.p_adjusted:activePair.p)}</strong></div><div><small>Complete pairs <IsInfo name="n" onClick={setInfo}/></small><strong>{whole(activePair.n)}</strong></div></div>
          {activePair.points?.length?<CorrelationScatter points={activePair.points} xLabel={activePair.a} yLabel={activePair.b} showCurve={showCurve}/>:<p className="sr6-muted">No pairwise scatterplot available.</p>}
          <div className="sr6-explanation"><div className="sr6-switch sr6-small-switch"><button type="button" className={language==='simple'?'active':''} onClick={()=>setLanguage('simple')}>Simple</button><button type="button" className={language==='detailed'?'active':''} onClick={()=>setLanguage('detailed')}>Detailed</button></div>{activePair.r==null?<p>{activePair.warning||'Not enough variation or complete observations to calculate this pair.'}</p>:<p>{language==='simple'?`${readable(activePair.a)} and ${readable(activePair.b)} have a ${classify(activePair.r)} ${activePair.r>=0?'positive':'negative'} relationship (coefficient ${displayed(activePair.r)}). ${((adjust?activePair.p_adjusted:activePair.p)??1)<alphaNumber?'There is statistical evidence of an association at the selected threshold.':'The test does not provide enough evidence of an association at this threshold.'}`:`H₀: The population ${variant} association is zero. Coefficient = ${displayed(activePair.r)}, n = ${activePair.n}, raw p = ${pText(activePair.p)}, Holm-adjusted p = ${pText(activePair.p_adjusted)}, α = ${displayed(alphaNumber)}. ${((adjust?activePair.p_adjusted:activePair.p)??1)<alphaNumber?'Reject H₀ under the chosen multiple-testing rule.':'Fail to reject H₀ under the chosen multiple-testing rule.'} This finding depends on assumptions about the sample and does not imply causality.`}</p>}</div></div>}
      </div>:<>
       {pval!==null&&<div className="sr6-decision"><span className={decision?'sr6-positive':'sr6-neutral'}>{method==='normality'?(decision?'Evidence against normality':'Normality not rejected'):(decision?'Statistically significant':'Not statistically significant')}</span><p><strong>{method==='normality'?(decision?'Reject H₀':'Fail to reject H₀'):(decision?'Reject H₀':'Fail to reject H₀')}</strong> because p {pval<0.001?'< 0.001':`= ${pText(pval)}`} {decision?'is below':'is not below'} α = {displayed(alphaNumber)}. <IsInfo name="p-value" onClick={setInfo}/></p></div>}
       {result.method==='trend'&&<div className="sr6-kpis sr11-trend-kpis">
         <div><small>{result.stats.time_unit==='year'?'Estimated annual change':'Estimated change per period'}</small><strong>{displayed(result.stats.estimate)}</strong></div>
         <div><small>Distinct periods</small><strong>{whole(result.stats.period_count)}</strong></div>
         <div><small>p-value <IsInfo name="p-value" onClick={setInfo}/></small><strong>{pText(result.stats.p)}</strong></div>
         <div><small>Row-level R² <IsInfo name="R²" onClick={setInfo}/></small><strong>{displayed(result.stats.r_squared)}</strong></div>
       </div>}
       {(Array.isArray(result.tables)?result.tables:[]).map((t,i)=>result.method==='trend'?<details key={`${t.name}-${i}`} className="sr11-trend-table"><summary>View period summary table: counts, averages and fitted trend</summary><ResearchTable table={t} alpha={alphaNumber} onTerm={setInfo}/></details>:<ResearchTable key={`${t.name}-${i}`} table={t} alpha={alphaNumber} onTerm={setInfo}/>)}
       {(!result.tables||result.tables.length===0)&&result.method!=='describe'&&<div className="sr6-kpis">{Object.entries(result.stats||{}).filter(([_,v])=>typeof v==='number'||typeof v==='string').slice(0,8).map(([k,v])=><div key={k}><small>{readable(k)}{['n','mean','median','sd','skewness'].includes(k)&&<IsInfo name={k==='n'?'n':k==='sd'?'SD':k==='skewness'?'Skewness':k==='mean'?'Mean':'Median'} onClick={setInfo}/>}</small><strong>{/\bp\b|p_value/i.test(k)?pText(v):k==='n'?whole(v):displayed(v)}</strong></div>)}</div>}
       {result.method==='categorical_describe'&&<div className="sr6-kpis"><div><small>Valid records</small><strong>{whole(result.stats.n)}</strong></div><div><small>Missing</small><strong>{whole(result.stats.missing)}</strong></div><div><small>Categories</small><strong>{whole(result.stats.category_count)}</strong></div><div><small>Most frequent category</small><strong>{String(result.stats.mode||'—')}</strong></div></div>}
       {result.method==='describe'&&<div className="sr6-kpis sr6-descriptive-glossary">{(['n','estimate','median','sd','skewness'] as const).map(k=>{const name=k==='estimate'?'Mean':k==='n'?'n':k==='sd'?'SD':k==='skewness'?'Skewness':'Median';return <div key={k}><small>{name}<IsInfo name={name} onClick={setInfo}/></small><strong>{k==='n'?whole(result.stats[k]):displayed(result.stats[k])}</strong></div>})}</div>}
       {result.method==='pca'&&Array.isArray(result.stats.explained_variance)&&<section className="sr6-table"><h4>What do PC1 and PC2 mean?</h4><p>PC1 captures the greatest variation among the standardized variables. PC2 captures the greatest remaining variation in a direction perpendicular to PC1. The loadings show which variables contribute to each component. Positive and negative signs indicate directions, not good or bad performance.</p><p><strong>PC1 explains {(100*Number(result.stats.explained_variance[0])).toFixed(1)}%</strong> of the standardized variation; <strong>PC2 explains {(100*Number(result.stats.explained_variance[1])).toFixed(1)}%</strong>. Each dot's PC1/PC2 coordinates are component scores for an observation, not percentages.</p><h4>Explained variance by component</h4>{(result.stats.explained_variance as number[]).map((v,i)=><div key={i} style={{marginBottom:8}}><span>PC{i+1} — {(100*v).toFixed(1)}% (cumulative {(100*(result.stats.explained_variance as number[]).slice(0,i+1).reduce((a,b)=>a+b,0)).toFixed(1)}%)</span><div style={{height:12,background:'#e2e8f0',borderRadius:6}}><div style={{height:'100%',width:`${Math.max(0,Math.min(100,v*100))}%`,background:'#0d9488',borderRadius:6}}/></div></div>)}</section>}

       {result.method==='kmeans'&&<p className="sr6-note"><strong>How to read your clusters:</strong> Each cluster contains records with similar standardized predictor patterns. Compare the “Cluster profiles” table to see their original-unit averages. Cluster numbers are arbitrary, not rankings. The scatterplot uses different colors for different clusters, and only displays two of the variables used in clustering.</p>}
       {result.plot?.points&&result.plot.points.length>0&&<div className="sr6-chart"><h4>{result.method==='trend'?'Averages and fitted time trend':'Visualization'}</h4>{result.method==='kmeans'&&Array.isArray(result.stats.selected_variables)&&Array.isArray(result.stats.cluster_profile)&&result.plot.points.some(p=>p.values)?<ClusterExplorer key={result.title} points={result.plot.points} variables={result.stats.selected_variables as string[]} profiles={result.stats.cluster_profile as Array<{cluster:string;n:number;means:Record<string,number>}>} />:result.plot.type==='trend_summary'?<TrendChart key={`${result.title}-${result.stats.n}`} points={result.plot.points} rawPoints={result.plot.raw_points||[]} xLabel={result.plot.x_label||'Time'} yLabel={result.plot.y_label||'Measurement'} annual={!!result.plot.annual}/>:<Plot points={result.plot.points} type={result.method==='kmeans'?'clusters':result.plot.type} xLabel={result.plot.x_label||''} yLabel={result.plot.y_label||''} mean={result.plot.mean} sd={result.plot.sd} normal={normal}/>}{result.method==='kmeans'&&!result.plot.points.some(p=>p.values)&&<p className="sr6-muted">Cluster colors: {Array.from({length:Number((result.stats.cluster_sizes as number[]|undefined)?.length||0)},(_,i)=><span key={i} style={{display:'inline-flex',alignItems:'center',marginRight:14}}><span style={{display:'inline-block',width:11,height:11,borderRadius:'50%',background:['#0d9488','#d97706','#7c3aed','#be185d','#2563eb','#65a30d','#db2777','#64748b'][i%8],marginRight:5}}/>Cluster {i+1}</span>)}</p>}{result.plot.type==='histogram'&&<label className="sr6-toggle"><input type="checkbox" checked={normal} onChange={e=>setNormal(e.target.checked)}/>Overlay a theoretical normal reference curve</label>}</div>}
      </>}
      <div className="sr6-explanation"><div className="sr6-interpret-header"><h4>Automatic explanation</h4><div className="sr6-switch sr6-small-switch"><button type="button" className={language==='simple'?'active':''} onClick={()=>setLanguage('simple')}>Simple</button><button type="button" className={language==='detailed'?'active':''} onClick={()=>setLanguage('detailed')}>Detailed</button></div></div>{exploratoryNarrative?<div className="sr-vis-explanation-sections">{exploratoryNarrative[language].map((paragraph,i)=>{
        const delimiter=paragraph.indexOf(': ')
        const heading=delimiter>=0?paragraph.slice(0,delimiter):'Explanation'
        const body=delimiter>=0?paragraph.slice(delimiter+2):paragraph
        return <section key={`${language}-${i}`} style={{padding:'12px 0',borderBottom:i===exploratoryNarrative[language].length-1?'none':'1px solid rgba(100,116,139,.18)'}}>
          <strong style={{display:'block',marginBottom:5,fontSize:'0.95em'}}>{heading}</strong>
          <p style={{margin:'0',lineHeight:1.65}}>{body}</p>
        </section>
      })}</div>:<p>{result.interpretations?.[language]||'An explanation is unavailable. Review the statistical table and assumptions.'}</p>}{result.hypothesis&&result.method!=='categorical_describe'&&result.method!=='correlation_matrix'&&result.method!=='describe'&&result.method!=='pca'&&result.method!=='kmeans'&&<details><summary>What hypotheses are being tested?</summary><p><strong>H₀:</strong> {result.hypothesis.null}</p><p><strong>H₁:</strong> {result.hypothesis.alternative}</p></details>}</div>
      {normalizeWarnings(result.warnings).map((w,i)=><div key={i} className="sr6-note">{w}</div>)}
      <p className="sr6-footnote">Results are calculated from the working worksheet. Statistical significance does not establish causation or practical importance. Consider study design, assumptions and multiple comparisons.</p>
    </section>}
    </>
  )
  return <section className="sr6-root">
    <header className="sr6-header"><div><h2>Statistical Analysis</h2><p>Choose a method, select your variables, and understand the results. Analyses never modify your worksheet.</p></div><span className="sr6-dataset">{rowCount===undefined?'Working dataset':`${rowCount.toLocaleString('en-MY')} records`}</span></header>
    <div className="sr6-toolbar"><span className="sr6-muted">All analysis methods are available in one place.</span><button type="button" className="sr6-light-btn" onClick={()=>setContextOpen(!contextOpen)}>Dataset information {contextOpen?'−':'+'}</button></div>
    {contextOpen&&<section className="sr6-panel"><h3>Optional dataset context</h3><p className="sr6-muted">The system cannot reliably identify a household survey from a column named “income”. Add context if you want topic-specific reporting.</p><div className="sr6-form-grid"><label>Dataset title<input value={datasetTitle} maxLength={160} onChange={e=>setDatasetTitle(e.target.value)} placeholder="e.g. Household Income Survey"/></label><label>What does one record represent?<select value={rowUnit} onChange={e=>setRowUnit(e.target.value)}>{['Unknown','Person','Household','District','State','Business','Other'].map(v=><option key={v}>{v}</option>)}</select></label><label className="sr6-span">Description (optional)<textarea rows={2} value={description} maxLength={600} onChange={e=>setDescription(e.target.value)} placeholder="Study period, units, sampling design, or other useful information."/></label></div></section>}
    <section className="sr6-panel sr6-step"><div className="sr6-heading"><span className="sr6-step-number">1</span><div><h3>Select your analysis</h3><p>Suggested methods use column types and observed category counts. You can also choose manually.</p></div></div><div className="sr6-switch sr6-small-switch"><button type="button" className={goalMode==='suggested'?'active':''} onClick={()=>{setGoalMode('suggested');if(!suggested.includes(method)&&suggested.length)switchMethod(suggested[0])}}>Suggested</button><button type="button" className={goalMode==='all'?'active':''} onClick={()=>setGoalMode('all')}>All methods</button></div><label className="sr6-field">Statistical method<select value={method} onChange={e=>switchMethod(e.target.value as Method)}>{methodGroups.map(g=>{const choices=(visible.length?visible:allItems).filter(m=>(g.keys as readonly string[]).includes(m.key));return choices.length?<optgroup key={g.name} label={g.name}>{choices.map(m=><option key={m.key} value={m.key}>{m.name}</option>)}</optgroup>:null})}</select></label><div className="sr6-method-detail"><div><strong>{current.name}</strong><p>{current.summary}</p>{initialColumn&&initialMetric&&method==='describe'&&<p><strong>Opened from Statistics:</strong> {initialColumn} · {readable(initialMetric)}</p>}</div><button type="button" className="sr6-light-btn" onClick={()=>setGuide(!guide)}>{guide?'Hide guide −':'Learn about this method +'}</button></div>
      {guide&&<div className="sr6-guide">{method==='anova'?<><h4>{anovaHelp[anovaType].name}</h4><p><strong>What is it for?</strong> {anovaHelp[anovaType].purpose}</p><p><strong>Which variables can I use?</strong> {anovaHelp[anovaType].variables}</p><p><strong>Example research question:</strong> {anovaHelp[anovaType].question}</p><p><strong>Assumptions:</strong> {anovaHelp[anovaType].assumptions}</p><p><strong>After the test:</strong> {anovaHelp[anovaType].followup}</p></>:<><p><strong>What is it for?</strong> {method==='correlation_matrix'?correlationHelp[variant]:current.summary}</p><p><strong>Which variables can I use?</strong> {current.needs}</p><p><strong>Example research question:</strong> {current.example}</p><p><strong>Important:</strong> {current.watch}</p></>}
        {method==='linear'&&<p><strong>Model information:</strong> Ordinary least squares (OLS) regression, R stats::lm. Estimates a numerical outcome from selected numerical and categorical predictors. Coefficients describe changes in the fitted outcome holding other predictors constant. R² and training RMSE do not measure accuracy on new data.</p>}
        {method==='logistic'&&<p><strong>Model information:</strong> Binary Logistic Regression, generalized linear model (GLM) using R stats::glm with binomial logit, fitted using maximum likelihood. The model estimates event (Y = 1) probabilities; odds ratios describe associations, while train/test validation is required to estimate prediction performance. Use the algorithm selector below for predictive validation; open Optional GLM interpretation for coefficient tests when using Logistic Regression.</p>}

        {method==='trend'&&<p><strong>How to use:</strong> Choose a year/date as the independent time variable (X) and a numeric indicator as the dependent variable (Y). For example, view annual income trends. If each year contains multiple states or respondents, aggregate appropriately or consider panel-data methods. This plots a trend, not a forecast.</p>}
        {method==='pca'&&<p><strong>How to use:</strong> Select several related numerical measurements (e.g. income, expenditure and education years). Stat Studio standardizes them and finds combinations called principal components. Inspect explained variance and loadings to understand which measurements contribute to each component. PCA does not test which variables are statistically significant.</p>}
        {method==='kmeans'&&<p><strong>How to use:</strong> Select at least two numerical measurements and choose 2–8 clusters. Stat Studio standardizes the selected variables and groups similar records. Compare cluster sizes and centers, then assess whether clusters are useful and stable. Cluster labels are not confirmed real-world categories, and K-Means does not have a usual p-value significance test.</p>}
      </div>}
    </section>
    <section className="sr6-panel sr6-step"><div className="sr6-heading"><span className="sr6-step-number">2</span><div><h3>Choose variables</h3><p>Only choose columns that match the meaning of your research question.</p></div></div>
      {method==='correlation_matrix'?<><label className="sr6-field">Correlation method<select value={variant} onChange={e=>setVariant(e.target.value)}><option value="pearson">Pearson — linear correlation</option><option value="spearman">Spearman — rank correlation</option><option value="kendall">Kendall — rank correlation</option></select></label><p className="sr13-method-tip"><strong>{variant.toUpperCase()}:</strong> {correlationHelp[variant]}</p><strong className="sr6-subhead">Select 2–12 numerical variables</strong>{checkList(measures,variables,setVariables)}<p className="sr6-muted">You'll receive a full matrix and a target-variable research table. Pairwise p-values are Holm-adjusted by default.</p></>
       :method==='anova'?<div className="sr8-anova-config">
        <label className="sr6-field">Choose ANOVA design
          <select value={anovaType} onChange={e=>{const next=e.target.value as AnovaType;setAnovaType(next);if((next==='two_way'||next==='factorial'||next==='ancova'||next==='manova')&&anovaFactors.length===0)setAnovaFactors(cats.slice(0,2));if(next==='manova'&&outcomes.length<2)setOutcomes(measures.slice(0,2));if(!['one_way','welch','manova'].includes(next)&&outcomes.length>1)setOutcomes(outcomes.slice(0,1))}}>
            <option value="one_way">One-Way ANOVA — Equal variances assumed</option><option value="welch">Welch ANOVA — Unequal variances</option><option value="two_way">Two-Way ANOVA — Two categorical factors</option><option value="factorial">Factorial ANOVA — Two or three factors</option><option value="ancova">ANCOVA — Adjust for numeric covariates</option><option value="manova">MANOVA — Several dependent variables together</option>
          </select>
        </label>
        <p className="sr6-category-hint">Categorical values such as Female and Male work directly. No need to convert them into 1 and 2.</p>
        {anovaType==='one_way'||anovaType==='welch'?<label className="sr6-field">Independent grouping factor (X){select(cats,group,setGroup)}</label>:<><strong className="sr6-subhead">Categorical independent factors (X) — select {anovaType==='two_way'?'exactly 2':anovaType==='factorial'?'2–3':'1–2'}</strong>{checkList(cats,anovaFactors,setAnovaFactors)}</>}
        <strong className="sr6-subhead">Dependent numerical {anovaType==='manova'?'outcomes (Y) — select 2–6':anovaType==='one_way'||anovaType==='welch'?'outcomes (Y) — select 1–8':'outcome (Y) — select 1'}</strong>
        {checkList(measures,outcomes,setOutcomes)}
        {anovaType==='ancova'&&<><strong className="sr6-subhead">Numeric covariates — select 1–3</strong>{checkList(measures.filter(n=>!outcomes.includes(n)),anovaCovariates,setAnovaCovariates)}</>}
        {anovaType==='two_way'||anovaType==='factorial'?<p className="sr6-muted">Tests main effects and interactions. A significant interaction means the effect of one factor may differ across levels of another. Sequential sums of squares can depend on factor order in unbalanced designs.</p>:anovaType==='manova'?<p className="sr6-muted">MANOVA jointly evaluates several numerical outcomes (Pillai's trace). Follow-up univariate analyses are exploratory; they are not multivariate pairwise tests.</p>:anovaType==='ancova'?<p className="sr6-muted">Compares group means after adjusting for selected numerical covariates. Check the equal-slopes assumption.</p>:<p className="sr6-muted">{anovaType==='welch'?'Games–Howell':'Tukey HSD'} pairwise post-hoc comparisons are available after the overall result. Multiple outcomes here are separate tests, not MANOVA.</p>}
      </div>
:method==='logistic'?null:<>{grouped.has(method)&&<p className="sr6-category-hint">Text categories such as Female and Male are accepted by R. There is no need to convert them to 1 and 2.</p>}<div className="sr6-form-grid">{method!=='pca'&&method!=='kmeans'&&<label>{method==='chisquare'||method==='fisher'?'First categorical variable':method==='categorical_describe'?'Categorical variable':method==='linear'?'Dependent variable (Y) — numeric outcome':method==='trend'?'Dependent variable (Y) — measurement':grouped.has(method)?'Dependent variable (Y) — numeric outcome':'Numerical measurement'}{select(method==='chisquare'||method==='fisher'||method==='categorical_describe'?cats:measures,x,v=>{setX(v);if(method==='linear')setPredictors(old=>old.filter(p=>p!==v))})}</label>}{dual.has(method)&&<label>{method==='chisquare'||method==='fisher'?'Second categorical variable':'Second numeric measurement'}{select(method==='chisquare'||method==='fisher'?cats:measures.filter(v=>v!==x),y,setY)}</label>}{grouped.has(method)&&<label>Independent grouping factor (X){select(cats,group,setGroup)}</label>}{method==='trend'&&<label>Independent variable (X) — year / time{select(times,time,setTime)}</label>}{method==='kmeans'&&<label>Number of clusters<input type="number" value={clusters} onChange={e=>setClusters(Number(e.target.value))} min={2} max={8}/></label>}</div></>}
      {method==='logistic'&&<div className="sr20-variable-grid">
        <label className="sr20-outcome">Outcome (Y) — binary 0 / 1{select(measures,x,v=>{setX(v);setPredictors(old=>old.filter(p=>p!==v))})}</label>
        <div className="sr20-predictor-picker"><div className="sr20-picker-head"><strong>Predictors (X)</strong><small>{predictors.filter(v=>v!==x).length} selected</small></div>
          <details className="sr20-check-dropdown"><summary>{predictors.filter(v=>v!==x).length?`${predictors.filter(v=>v!==x).length} predictors selected`:'Tick predictors to include'} ▾</summary>
            <input className="sr20-search" aria-label="Search predictors" placeholder="Search variables..." value={predictorSearch} onChange={e=>setPredictorSearch(e.target.value)}/>
            <div className="sr20-picker-controls"><button type="button" onClick={()=>setPredictors([...measures.filter(v=>v!==x),...cats.filter(v=>v!==x)].slice(0,12))}>Select up to 12</button><button type="button" onClick={()=>setPredictors([])}>Clear all</button></div>
            <div className="sr20-scroll-variables">{[...measures.filter(v=>v!==x),...cats.filter(v=>v!==x)].filter(v=>v.toLowerCase().includes(predictorSearch.trim().toLowerCase())).map(v=><label key={v}><input type="checkbox" checked={predictors.includes(v)} onChange={e=>setPredictors(old=>e.target.checked?[...old.filter(p=>p!==x),v]:old.filter(p=>p!==v))}/><span>{v}</span></label>)}</div>
          </details><small>Scroll and tick one or more predictors (maximum 12).</small>
        </div>
      </div>}
      {multiple.has(method)&&method!=='logistic'&&<><strong className="sr6-subhead">{method==='pca'||method==='kmeans'?'Numerical variables for exploration':'Independent variables (X) — predictors'} (select multiple)</strong>{checkList(method==='pca'||method==='kmeans'?measures:[...measures.filter(v=>v!==x),...cats.filter(v=>v!==x)],predictors,setPredictors,method==='pca'||method==='kmeans'?undefined:x)}</>}
       {method==='linear'&&referenceControls}

    </section>
    {method==='logistic'?<ClassificationStudio embedded file={file} sheet={sheet} outcome={x} predictors={predictors} columns={columns}>{analysisContent}</ClassificationStudio>:analysisContent}
    {info&&<div className="sr6-glossary" role="dialog" aria-modal="false" aria-label={`Definition: ${info}`}><div><h3>{info}</h3><button type="button" className="sr6-close" onClick={()=>setInfo('')} aria-label="Close definition">×</button></div><p>{glossary[info]||'This statistic helps summarize a test or estimated model. Its interpretation depends on the statistical method and assumptions.'}</p><button type="button" className="sr6-light-btn" onClick={()=>setInfo('')}>Close</button></div>}
  </section>
}


type BoundaryProps={children:ReactNode}
type BoundaryState={message:string|null;attempt:number}
class StatisticalErrorBoundary extends Component<BoundaryProps,BoundaryState>{
  state:BoundaryState={message:null,attempt:0}
  static getDerivedStateFromError(error:Error){return {message:error?.message||'The analysis view encountered an unexpected rendering error.'}}
  componentDidCatch(error:Error,details:ErrorInfo){console.error('Stat Studio analysis rendering error',error,details.componentStack)}
  render(){
    if(this.state.message)return <section className="sr6-recovery" role="alert"><h2>Analysis view needs attention</h2><p>The analysis screen could not render this result. Your original and working data have not been changed.</p><pre>{this.state.message}</pre><button type="button" onClick={()=>this.setState(s=>({message:null,attempt:s.attempt+1}))}>Try again</button><p className="sr6-muted">If the error returns, copy the message above and check the browser console (F12). This is safer than a blank page.</p></section>
    return <div key={this.state.attempt}>{this.props.children}</div>
  }
}
export default function StatisticalStudio(props:Prop){
  return <StatisticalErrorBoundary><StatisticalStudioInner {...props}/></StatisticalErrorBoundary>
}
