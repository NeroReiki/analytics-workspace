# Stat Studio Classification & Validation, read-only, with training-only preprocessing.
# Optional packages: rpart (recommended R package), ranger, xgboost.
# Uses the same workbook contract as /excel/statistics-v2.
.clf_scalar <- function(x, default) {
  v <- suppressWarnings(as.numeric(unlist(x, use.names=FALSE)))
  if(length(v)!=1L || !is.finite(v)) default else v
}
.clf_num <- function(x) {
  if(length(x)!=1L || !is.finite(x)) NULL else as.numeric(x)
}
.clf_names <- function(x) unique(as.character(unlist(x %||% character(), use.names=FALSE)))
.clf_metric <- function(y, p, threshold=0.5) {
  y<-as.integer(y);p<-as.numeric(p)
  ok<-is.finite(p)&!is.na(y);y<-y[ok];p<-p[ok]
  if(!length(y)) stop('No valid predictions were available for evaluation.')
  p<-pmin(pmax(p,1e-12),1-1e-12)
  predicted<-as.integer(p>=threshold)
  tp<-sum(predicted==1L&y==1L);tn<-sum(predicted==0L&y==0L)
  fp<-sum(predicted==1L&y==0L);fn<-sum(predicted==0L&y==1L)
  ratio<-function(a,b) if(b>0)as.numeric(a/b) else NULL
  auc<-NULL
  if(length(unique(y))==2L){
    # Rank-based AUC with midranks for ties; no external package needed.
    n1<-sum(y==1L);n0<-sum(y==0L)
    auc<-.clf_num((sum(rank(p,ties.method='average')[y==1L])-n1*(n1+1)/2)/(n1*n0))
  }
  list(n=length(y),event_n=sum(y==1L),non_event_n=sum(y==0L),
       accuracy=mean(predicted==y),precision=ratio(tp,tp+fp),
       recall=ratio(tp,tp+fn),sensitivity=ratio(tp,tp+fn),specificity=ratio(tn,tn+fp),
       auc=auc,brier=mean((p-y)^2),
       log_loss=-mean(y*log(p)+(1-y)*log(1-p)),
       confusion=list(tp=as.integer(tp),tn=as.integer(tn),fp=as.integer(fp),fn=as.integer(fn)))
}
.clf_curves <- function(y,p) {
  thresholds<-seq(0,1,length.out=101L)
  roc<-lapply(thresholds,function(t){pred<-p>=t;list(threshold=t,
    tpr=if(sum(y==1L)>0)sum(pred&y==1L)/sum(y==1L) else NULL,
    fpr=if(sum(y==0L)>0)sum(pred&y==0L)/sum(y==0L) else NULL)})
  bins<-cut(p,breaks=seq(0,1,length.out=11L),include.lowest=TRUE,labels=FALSE)
  calibration<-lapply(seq_len(10),function(i){idx<-which(bins==i);if(!length(idx))return(NULL)
    list(n=length(idx),predicted=mean(p[idx]),observed=mean(y[idx]),bin=i)})
  list(roc=roc,calibration=Filter(Negate(is.null),calibration))
}
.clf_fit <- function(train, outcome, predictors, algorithm) {
  form<-stats::reformulate(vapply(predictors,.v4_quote,character(1)),response=.v4_quote(outcome))
  if(algorithm=='logistic') {
    model<-suppressWarnings(stats::glm(form,data=train,family=stats::binomial()))
    if(!isTRUE(model$converged)) stop('Logistic regression did not converge. Review separation, rare categories and predictors.')
    return(list(kind=algorithm,model=model,cols=predictors,train=train,outcome=outcome))
  }
  if(algorithm=='tree') {
    if(!requireNamespace('rpart',quietly=TRUE))stop('Decision Tree requires R package rpart. Install it with install.packages("rpart").')
    train[[outcome]]<-factor(train[[outcome]],levels=c(0,1))
    model<-rpart::rpart(form,data=train,method='class',control=rpart::rpart.control(cp=.005,minsplit=max(10L,min(30L,floor(nrow(train)*.03))),xval=0))
    return(list(kind=algorithm,model=model,cols=predictors,train=train,outcome=outcome))
  }
  if(algorithm=='forest') {
    if(!requireNamespace('ranger',quietly=TRUE))stop('Random Forest requires the optional R package ranger. Install it with install.packages("ranger").')
    train[[outcome]]<-factor(train[[outcome]],levels=c(0,1))
    model<-ranger::ranger(form,data=train,probability=TRUE,num.trees=200,
                          min.node.size=5,importance='permutation',seed=42)
    return(list(kind=algorithm,model=model,cols=predictors,train=train,outcome=outcome))
  }
  if(algorithm=='xgboost') {
    if(!requireNamespace('xgboost',quietly=TRUE))stop('XGBoost requires the optional R package xgboost. Install it with install.packages("xgboost").')
    # Generate predictors from the training design; use the same contrasts/levels on test.
    design<-stats::terms(stats::reformulate(vapply(predictors,.v4_quote,character(1))))
    mat<-stats::model.matrix(design,train)
    # Use xgb.train + DMatrix for compatibility with XGBoost R 3.x.
    # The high-level xgboost() arguments changed in recent versions.
    dtrain<-xgboost::xgb.DMatrix(data=mat,label=as.numeric(train[[outcome]]))
    fit<-xgboost::xgb.train(
      params=list(objective='binary:logistic',eval_metric='logloss',eta=0.08,
                  max_depth=3L,subsample=0.8,colsample_bytree=0.85,nthread=2L),
      data=dtrain,nrounds=100L,verbose=0
    )
    return(list(kind=algorithm,model=fit,cols=predictors,train=train,outcome=outcome,design=design))
  }
  stop('Unknown classification algorithm.')
}
.clf_predict <- function(fit, newdata) {
  if(fit$kind=='logistic')return(as.numeric(stats::predict(fit$model,newdata=newdata,type='response')))
  if(fit$kind=='tree') {
    pr<-stats::predict(fit$model,newdata=newdata,type='prob')
    if('1' %in% colnames(pr))return(as.numeric(pr[,'1']))
    return(rep(0,nrow(newdata)))
  }
  if(fit$kind=='forest'){
    pr<-predict(fit$model,data=newdata)$predictions
    if('1' %in% colnames(pr))return(as.numeric(pr[,'1']))
    return(rep(0,nrow(newdata)))
  }
  if(fit$kind=='xgboost'){
    mm<-stats::model.matrix(fit$design,newdata)
    return(as.numeric(stats::predict(fit$model,newdata=mm)))
  }
  stop('Unsupported model prediction.')
}
.clf_prepare <- function(d,outcome,predictors,extra=NULL){
  cols<-unique(c(outcome,predictors,extra))
  for(nm in cols)if(!nm %in% names(d))stop('Column not found: ',nm)
  if(!is.numeric(d[[outcome]])||!all(unique(d[[outcome]][!is.na(d[[outcome]])]) %in% c(0,1)))
    stop('Classification target must contain numeric 0/1 values only.')
  fr<-d[cols]
  for(nm in predictors){
    v<-fr[[nm]]
    if(is.character(v)||is.factor(v)){
      v<-trimws(as.character(v));v[v=='']<-NA_character_
      if(length(unique(v[!is.na(v)]))>30L)stop('Predictor ',nm,' contains over 30 categories; recode or reduce levels first.')
      fr[[nm]]<-v
    } else if(!is.numeric(v))stop('Predictor ',nm,' must be numerical or categorical text.')
  }
  for(nm in cols)if(is.numeric(fr[[nm]]))fr[[nm]][!is.finite(fr[[nm]])]<-NA_real_
  before<-nrow(fr);fr<-fr[stats::complete.cases(fr),,drop=FALSE]
  if(nrow(fr)<40L)stop('At least 40 complete observations are needed for the training and test demonstration.')
  if(nrow(fr)>250000L)stop('Classification evaluation currently supports at most 250,000 complete observations. Choose a smaller analysis dataset; the original file is unchanged.')
  if(length(unique(fr[[outcome]]))!=2L)stop('Both binary outcome classes must be represented in complete records.')
  for(nm in predictors){
    if(length(unique(fr[[nm]]))<2L)stop('Predictor ',nm,' does not vary in complete records.')
    if(is.character(fr[[nm]]))fr[[nm]]<-factor(fr[[nm]])
  }
  list(data=fr,excluded=before-nrow(fr))
}
.clf_stratified_split<-function(y, fraction=.8) {
  train<-integer();test<-integer()
  for(level in c(0,1)){
    ix<-which(y==level)
    if(length(ix)<6L)stop('Each outcome class needs at least six complete observations for train/test evaluation.')
    n_train<-max(3L,min(length(ix)-3L,floor(length(ix)*fraction)))
    train<-c(train,sample(ix,n_train));test<-c(test,setdiff(ix,train))
  }
  list(train=sort(train),test=sort(test))
}
.clf_align <- function(train,test,predictors){
  # All levels arise from TRAIN only. Unseen test categories are not coerced to a known level.
  for(nm in predictors)if(is.factor(train[[nm]])){
    lv<-levels(droplevels(train[[nm]]))
    train[[nm]]<-factor(as.character(train[[nm]]),levels=lv)
    test[[nm]]<-factor(as.character(test[[nm]]),levels=lv)
  }
  keep<-stats::complete.cases(test[predictors])
  list(train=train,test=test[keep,,drop=FALSE],unseen=sum(!keep))
}
# Recommend an exploratory reduced predictor set using TRAINING ROWS ONLY.
# The untouched holdout is never consulted to rank or select variables.
.clf_reduction_proposal <- function(fit,train,outcome,predictors,algorithm,seed,alpha=.05){
  n <- length(predictors)
  out <- list(available=FALSE,method='',alpha=if(algorithm=='logistic')alpha else NULL,
              predictors=character(),excluded=character(),scores=list(),reason='',
              caution='This is an exploratory training-data-only proposal, not proof that excluded variables are irrelevant. Evaluate the refitted model; repeated selection against the holdout biases reported test performance.')
  if(n<2L){
    out$reason <- 'At least two original predictors are needed to create a smaller model.'
    return(out)
  }
  if(algorithm=='logistic'){
    out$method <- 'Predictor-level likelihood-ratio (drop-one) tests on training observations, alpha = 0.05.'
    # Grouped tests keep categorical predictors intact rather than cherry-picking dummy levels.
    tab <- tryCatch(suppressWarnings(stats::drop1(fit$model,test='Chisq')),error=function(e)NULL)
    if(is.null(tab) || !'Pr(>Chi)' %in% colnames(tab)){
      out$reason <- 'Predictor-level significance tests were unavailable for this fitted GLM; use the original model.'
      return(out)
    }
    rn <- gsub('^`|`$','',rownames(tab))
    pv <- vapply(predictors,function(nm){
      i <- match(nm,rn)
      if(is.na(i))return(NA_real_)
      suppressWarnings(as.numeric(tab[i,'Pr(>Chi)']))
    },numeric(1))
    out$scores <- lapply(seq_along(predictors),function(i) list(predictor=predictors[i],p_value=.clf_num(pv[i])))
    keep <- predictors[is.finite(pv)&pv<=alpha]
    if(!length(keep)){
      out$reason <- 'No predictor passed the training-data predictor-level significance threshold (alpha = 0.05). The original model remains available.'
      return(out)
    }
    if(length(keep)==n){
      out$reason <- 'All predictors passed alpha = 0.05, so no smaller significance-based model is available.'
      return(out)
    }
    out$predictors <- keep
    out$excluded <- setdiff(predictors,keep)
    out$available <- TRUE
    out$reason <- 'Proposed from whole-predictor tests on training data; categorical factors are retained in full if significant.'
    return(out)
  }
  out$method <- 'Training-only permutation importance: increase in Brier score after shuffling each predictor; keep up to the top half with positive importance.'
  truth <- as.integer(train[[outcome]])
  base <- tryCatch(.clf_predict(fit,train),error=function(e)rep(NA_real_,nrow(train)))
  if(length(base)!=nrow(train) || any(!is.finite(base))){
    out$reason <- 'Unable to calculate training-only feature importance for this model.'
    return(out)
  }
  baseline <- mean((base-truth)^2)
  importance <- rep(NA_real_,n);names(importance) <- predictors
  set.seed(as.integer(seed)+104729L)
  for(nm in predictors){
    shuffled <- train
    shuffled[[nm]] <- sample(train[[nm]],size=nrow(train),replace=FALSE)
    pr <- tryCatch(.clf_predict(fit,shuffled),error=function(e)rep(NA_real_,nrow(train)))
    if(length(pr)==nrow(train) && all(is.finite(pr)))
      importance[nm] <- mean((pr-truth)^2)-baseline
  }
  out$scores <- lapply(seq_along(predictors),function(i) list(predictor=predictors[i],importance=.clf_num(importance[i])))
  ranked <- names(sort(importance[is.finite(importance)&importance>0],decreasing=TRUE))
  if(!length(ranked)){
    out$reason <- 'No predictor had positive training-only permutation importance. The original model remains available.'
    return(out)
  }
  keep <- ranked[seq_len(min(length(ranked),max(1L,ceiling(n/2)),n-1L))]
  # Preserve user-visible original order in the training/prediction fields.
  out$predictors <- predictors[predictors %in% keep]
  out$excluded <- setdiff(predictors,out$predictors)
  out$available <- TRUE
  out$reason <- 'Suggested important predictors are ranked on training data only; this is not a statistical significance test.'
  out
}

.clf_eval <- function(d, opt, include_internal=FALSE) {
  outcome<-as.character(opt$outcome %||% '')
  predictors<-.clf_names(opt$predictors)
  if(length(outcome)!=1L||!nzchar(outcome)||!length(predictors)||length(predictors)>12L)
    stop('Choose one binary outcome and 1–12 independent variables.')
  if(outcome %in% predictors)stop('Outcome cannot also be an independent variable.')
  algorithm<-as.character(opt$algorithm %||% 'logistic')
  if(!algorithm %in% c('logistic','tree','forest','xgboost'))stop('Choose a supported classification algorithm.')
  validation<-as.character(opt$validation %||% 'holdout')
  if(!validation %in% c('holdout','cv','time','grouped'))stop('Choose holdout, cross-validation, chronological or grouped split.')
  fraction<-.clf_scalar(opt$train_fraction,.8)
  folds<-as.integer(.clf_scalar(opt$folds,5))
  threshold<-.clf_scalar(opt$threshold,.5)
  seed<-as.integer(.clf_scalar(opt$seed,42))
  if(fraction<.6||fraction>.9)stop('Training fraction must be 0.60–0.90.')
  if(folds<3||folds>5)stop('Choose 3 to 5 folds.')
  if(threshold<=0||threshold>=1)stop('Classification threshold must be between 0 and 1.')
  if(!is.finite(seed)||seed<0||seed>999999)stop('Choose a valid random seed.')
  partition_column<-if(validation=='time')as.character(opt$time_column %||% '') else if(validation=='grouped')as.character(opt$group_column %||% '') else ''
  if(validation %in% c('time','grouped')&&(!nzchar(partition_column)||!partition_column %in% names(d)))stop('Select an existing time or group column for the validation design.')
  if(validation=='grouped'&&partition_column %in% c(outcome,predictors))stop('Group identifier used for validation must not also be a model predictor or outcome.')
  prep<-.clf_prepare(d,outcome,predictors,if(nzchar(partition_column))partition_column else NULL)
  fr<-prep$data;y<-as.integer(fr[[outcome]])
  set.seed(seed)
  if(validation=='time'){
    tm<-fr[[partition_column]]
    tvalue<-if(inherits(tm,c('Date','POSIXt')))as.numeric(tm) else suppressWarnings(as.numeric(as.character(tm)))
    if(any(!is.finite(tvalue)))tvalue<-as.numeric(suppressWarnings(as.Date(as.character(tm),format='%Y-%m-%d')))
    if(any(!is.finite(tvalue)))stop('Time-based validation needs valid years, ordered numerical periods or YYYY-MM-DD dates.')
    periods<-sort(unique(tvalue))
    if(length(periods)<4L)stop('Time-based validation needs at least four distinct time periods.')
    cut<-periods[max(1L,min(length(periods)-1L,floor(length(periods)*fraction)))]
    split<-list(train=which(tvalue<=cut),test=which(tvalue>cut))
    if(!length(split$test)||!length(split$train)||length(unique(y[split$train]))<2L||length(unique(y[split$test]))<2L)stop('Chronological split lacks both outcome classes in training or testing. Choose more periods.')
  }else if(validation=='grouped'){
    groups<-as.character(fr[[partition_column]])
    available<-unique(groups)
    if(length(available)<5L)stop('Grouped validation needs at least five distinct groups.')
    groups_train<-sample(available,max(2L,min(length(available)-2L,floor(length(available)*fraction))))
    split<-list(train=which(groups %in% groups_train),test=which(!groups %in% groups_train))
    if(length(unique(y[split$train]))<2L||length(unique(y[split$test]))<2L)stop('Grouped split lacks one outcome class; try a different random seed or provide more balanced groups.')
  }else split<-.clf_stratified_split(y,fraction)
  train<-fr[split$train,,drop=FALSE];test<-fr[split$test,,drop=FALSE]
  align<-.clf_align(train,test,predictors);train<-align$train;test<-align$test
  if(nrow(test)<6L||length(unique(test[[outcome]]))<2L)stop('The test set is too small or lacks a class after excluding unseen categorical levels. Use more observations.')
  model<-.clf_fit(train,outcome,predictors,algorithm)
  ptr<-pmin(pmax(.clf_predict(model,train),0),1)
  pte<-pmin(pmax(.clf_predict(model,test),0),1)
  if(any(!is.finite(ptr))||any(!is.finite(pte)))stop('Model returned invalid probabilities; review the predictors and class balance.')
  training<-.clf_metric(train[[outcome]],ptr,threshold)
  testing<-.clf_metric(test[[outcome]],pte,threshold)
  curves<-.clf_curves(as.integer(test[[outcome]]),pte)
  warnings<-character()
  if(validation=='time')warnings<-c(warnings,paste('Chronological validation: trained on earlier',partition_column,'values and tested on later values; future records were not used for model fitting.'))
  if(validation=='grouped')warnings<-c(warnings,paste('Grouped validation:',partition_column,'groups are disjoint between training and test sets.'))
  if(prep$excluded>0)warnings<-c(warnings,sprintf('%d rows with missing predictor or target values were excluded from modeling.',prep$excluded))
  if(align$unseen>0)warnings<-c(warnings,sprintf('%d test observations had categories absent from the training split and were not scored.',align$unseen))
  if(min(table(train[[outcome]]))<20L)warnings<-c(warnings,'One outcome class has fewer than 20 training records; validation statistics may be unstable.')
  if(any(vapply(train[predictors],function(z)is.factor(z)&&any(table(z)<5),logical(1))))
    warnings<-c(warnings,'Rare training predictor categories are present; consider merging categories using subject-matter knowledge.')
  gap<-training$accuracy-testing$accuracy
  if(is.finite(gap)&&gap>.12)warnings<-c(warnings,'Training accuracy substantially exceeds holdout accuracy: possible overfitting. Review ROC AUC, calibration and uncertainty.')
  if(testing$accuracy<max(mean(test[[outcome]]==0),mean(test[[outcome]]==1)))warnings<-c(warnings,'Test accuracy is below the majority-class baseline; the model may not be useful as a classifier at this threshold.')
  cv<-NULL
  if(validation=='cv'){
    # Evaluate folds on TRAINING ONLY. Holdout test is kept independent of model selection.
    if(min(table(train[[outcome]]))<folds)stop('Too few training observations in one outcome class for the chosen number of folds.')
    set.seed(seed+7L)
    index<-integer(nrow(train))
    for(level in c(0,1)){
      ix<-sample(which(train[[outcome]]==level));index[ix]<-rep(seq_len(folds),length.out=length(ix))
    }
    fold_results<-list()
    for(k in seq_len(folds)){
      fold_train<-train[index!=k,,drop=FALSE];fold_test<-train[index==k,,drop=FALSE]
      linked<-.clf_align(fold_train,fold_test,predictors)
      if(nrow(linked$test)<2L||length(unique(linked$test[[outcome]]))<2L)next
      fm<-.clf_fit(linked$train,outcome,predictors,algorithm)
      proba<-.clf_predict(fm,linked$test)
      if(any(!is.finite(proba)))next
      fold_results[[length(fold_results)+1L]]<-.clf_metric(linked$test[[outcome]],proba,threshold)
    }
    if(length(fold_results)<2L)warnings<-c(warnings,'Too few valid cross-validation folds; use more complete observations.')
    else {
      mean_metric<-function(name){a<-vapply(fold_results,function(z)if(is.null(z[[name]]))NA_real_ else z[[name]],numeric(1));if(!any(is.finite(a)))return(NULL);mean(a[is.finite(a)])}
      cv<-list(folds=length(fold_results),accuracy=mean_metric('accuracy'),auc=mean_metric('auc'),
        brier=mean_metric('brier'),log_loss=mean_metric('log_loss'))
    }
  }
  fmt<-function(v)if(is.null(v))'unavailable' else sprintf('%.3f',v)
  diagnosis<-if(is.finite(gap)&&gap>.12)'Possible overfitting' else if(testing$accuracy<.6 && training$accuracy<.65)'Possible poor fit / underfitting' else 'No large training-test accuracy gap detected'
  simple<-paste0('On the held-out test observations, ',algorithm,' correctly classified ',
    fmt(testing$accuracy*100),'% of records. ROC AUC = ',fmt(testing$auc),
    ', recall for outcome 1 = ',fmt(testing$recall*100),'%, and specificity for outcome 0 = ',
    fmt(testing$specificity*100),'%. ',diagnosis,'. These are estimates from one data split, not guaranteed future performance.')
  public <- list(status='ok',algorithm=algorithm,validation=validation,partition_column=partition_column,outcome=outcome,predictors=predictors,
    n_total=nrow(fr),n_training=nrow(train),n_test=nrow(test),threshold=threshold,
    training=training,testing=testing,cross_validation=cv,roc=curves$roc,calibration=curves$calibration,
    diagnosis=diagnosis,warnings=warnings,interpretations=list(simple=simple,
    detailed=paste0(simple,' Holdout Brier score = ',fmt(testing$brier),
       ' (lower is better), log loss = ',fmt(testing$log_loss),
       ' (lower is better), precision = ',fmt(testing$precision*100),
       '%. Compare model performance with a majority-class baseline and inspect probability calibration.')),
    model_information=switch(algorithm,logistic='R stats::glm, binomial logit, maximum likelihood.',
      tree='R rpart classification tree.',forest='R ranger, 200-tree probability forest.',
      xgboost='R xgboost binary logistic objective, 100 boosting rounds.'))
  public$predictor_schema <- lapply(predictors, function(nm) {
    v <- train[[nm]]
    list(name=nm, type=if(is.factor(v))'categorical' else 'numeric',
         levels=if(is.factor(v))as.character(levels(v)) else NULL,
         min=if(is.numeric(v))min(v,na.rm=TRUE) else NULL,
         max=if(is.numeric(v))max(v,na.rm=TRUE) else NULL)
  })
  # Model-specific interpretation from the actual training-partition fit.
  public$coefficients <- NULL
  public$feature_importance <- NULL
  if(algorithm=='logistic'){
    sm <- tryCatch(summary(model$model)$coefficients,error=function(e)NULL)
    if(!is.null(sm))public$coefficients <- lapply(seq_len(nrow(sm)),function(i){
      beta <- as.numeric(sm[i,1]);se <- as.numeric(sm[i,2])
      list(term=rownames(sm)[i],estimate=.clf_num(beta),
           odds_ratio=.clf_num(exp(beta)),
           p_value=.clf_num(as.numeric(sm[i,4])),
           confidence_lower=.clf_num(exp(beta-1.96*se)),
           confidence_upper=.clf_num(exp(beta+1.96*se)))
    })
  } else {
    importance <- tryCatch({
      if(algorithm=='tree')model$model$variable.importance
      else if(algorithm=='forest')model$model$variable.importance
      else {
        imp <- xgboost::xgb.importance(model=model$model)
        stats::setNames(imp$Gain,imp$Feature)
      }
    },error=function(e)NULL)
    if(!is.null(importance)&&length(importance)){
      importance <- sort(importance,decreasing=TRUE)
      public$feature_importance <- lapply(seq_len(min(20L,length(importance))),function(i)
        list(feature=names(importance)[i],value=.clf_num(importance[i])))
    }
  }
  public$reduction_proposal <- .clf_reduction_proposal(model,train,outcome,predictors,algorithm,seed)
  if(include_internal)return(list(public=public,train=train,test=test,model=model))
  public
}
api <- plumber::pr_post(api, '/excel/classification-v1', function(req,res){
  tryCatch({
    body<-req$body
    if(is.character(body)&&length(body)==1L)body<-charToRaw(body)
    if(!is.raw(body)||!length(body))stop('Expected raw JSON request.')
    if(length(body)>40*1024^2)stop('Request exceeds 40 MB; large files need a future streaming upload workflow.')
    payload<-jsonlite::fromJSON(rawToChar(body),simplifyVector=FALSE)
    bytes<-jsonlite::base64_dec(.st6_require(payload$workbook,'Missing workbook.'))
    if(length(bytes)>MAX_UPLOAD_SIZE)stop('Dataset exceeds the 20 MB upload limit. This build does not yet support streaming or database-backed processing.')
    frame<-.analytics_read_workbook(list(body=bytes),.st6_require(payload$sheet,'Choose a worksheet.'))
    .clf_eval(frame,payload$options)
  },error=function(e){res$status<-422L;list(status='error',message=substr(conditionMessage(e),1,800))})
},parsers='octet',serializer=plumber::serializer_json(auto_unbox=TRUE,na='null',digits=12))


# Workflow endpoint. Each request reconstructs its trained model from the original
# workbook and fixed training split. No global model cache, stale state, or GLM
# substitution is possible. The held-out test set is never used for model fitting.
.clf_workflow <- function(d,opt,action,new_rows=NULL){
  internal <- .clf_eval(d,opt,include_internal=TRUE)
  report <- internal$public
  originals <- .clf_names(opt$predictors)
  selected <- as.character(opt$model_version %||% 'original')
  if(!selected %in% c('original','reduced'))stop('Choose original or reduced model.')
  automatic <- identical(as.character(opt$reduction_mode %||% 'manual'),'automatic')
  proposal <- report$reduction_proposal
  reduced <- if(automatic) .clf_names(proposal$predictors) else .clf_names(opt$reduced_predictors)
  if(length(reduced)>0L && (!all(reduced %in% originals) || length(reduced)>=length(originals)))
    stop('Reduced predictors must be a nonempty proper subset of original predictors.')
  if(selected=='reduced' && automatic && !isTRUE(proposal$available))stop(proposal$reason)
  if(selected=='reduced' && !length(reduced))stop('No reduced predictor set is available. Train the original model first.')
  chosen <- if(selected=='reduced')reduced else originals
  train <- internal$train
  test <- internal$test
  fit <- if(selected=='original')internal$model else .clf_fit(train,report$outcome,chosen,report$algorithm)
  if(selected=='reduced'){
    ptrain <- .clf_predict(fit,train)
    ptest <- .clf_predict(fit,test)
    if(any(!is.finite(c(ptrain,ptest))))stop('Reduced model returned invalid probabilities. Select alternative predictors.')
    reduced_info <- list(
      predictors=reduced,
      training=.clf_metric(train[[report$outcome]],ptrain,report$threshold),
      testing=.clf_metric(test[[report$outcome]],ptest,report$threshold),
      n_training=nrow(train),n_test=nrow(test)
    )
  } else reduced_info <- NULL
  if(action=='compare'){
    if(!length(reduced))stop('Select a smaller predictor set before fitting a reduced model.')
    if(selected!='reduced')stop('Reduced comparison must use model_version = reduced.')
    return(list(status='ok',algorithm=report$algorithm,original=list(
      predictors=originals,training=report$training,testing=report$testing),
      reduced=reduced_info,selection=if(automatic)proposal else NULL,
      note='Proposed predictors were selected from the training data only. Both models use the same held-out test records. Avoid repeated model selection using the held-out test; use an untouched final test set if you tune based on these results.'))
  }
  if(action!='predict')stop('Unknown classification workflow action.')
  if(is.null(new_rows)||!is.data.frame(new_rows)||!nrow(new_rows))stop('Provide at least one observation to predict.')
  if(nrow(new_rows)>5000L)stop('Batch prediction is limited to 5,000 rows per request.')
  missing <- setdiff(chosen,names(new_rows))
  if(length(missing))stop('Prediction data is missing columns: ',paste(missing,collapse=', '))
  incoming <- new_rows[chosen]
  bad <- rep(FALSE,nrow(incoming))
  warnings <- character()
  for(nm in chosen){
    if(is.factor(train[[nm]])){
      values <- trimws(as.character(incoming[[nm]]))
      values[is.na(values)|values==''] <- NA_character_
      unseen <- !is.na(values)&!values %in% levels(train[[nm]])
      bad <- bad|unseen|is.na(values)
      incoming[[nm]] <- factor(values,levels=levels(train[[nm]]))
      if(any(unseen))warnings <- c(warnings,paste0('Unknown category in ',nm,': ',sum(unseen),' row(s) were not predicted.'))
    } else {
      values <- suppressWarnings(as.numeric(as.character(incoming[[nm]])))
      bad <- bad|!is.finite(values)
      incoming[[nm]] <- values
    }
  }
  good <- which(!bad)
  probabilities <- rep(NA_real_,nrow(incoming))
  if(length(good)){
    p <- .clf_predict(fit,incoming[good,,drop=FALSE])
    if(length(p)!=length(good)||any(!is.finite(p)))stop('The selected model could not score some observations.')
    probabilities[good] <- pmin(pmax(p,0),1)
  }
  classes <- ifelse(is.na(probabilities),NA_integer_,as.integer(probabilities>=report$threshold))
  results <- lapply(seq_len(nrow(incoming)),function(i) list(
    row=i,probability_1=if(is.finite(probabilities[i]))as.numeric(probabilities[i]) else NULL,
    probability_0=if(is.finite(probabilities[i]))as.numeric(1-probabilities[i]) else NULL,
    predicted_class=if(!is.na(classes[i]))as.integer(classes[i]) else NULL,
    status=if(bad[i])'Invalid or unknown predictor value' else 'ok'
  ))
  if(any(bad))warnings <- c(warnings,paste(sum(bad),'rows could not be predicted due to missing, invalid, or unseen values.'))
  list(status='ok',algorithm=report$algorithm,model_version=selected,
       predictors=chosen,threshold=report$threshold,
       n_training=report$n_training,n_test=report$n_test,
       validation=report$validation,
       selection=if(selected=='reduced' && automatic)proposal else NULL,
       evaluation=if(selected=='original')report$testing else reduced_info$testing,
       predictions=results,
       input_columns=names(new_rows),
       input_rows=lapply(seq_len(nrow(new_rows)),function(i) lapply(new_rows[i,,drop=FALSE],function(v)if(is.na(v[1]))NULL else as.character(v[1]))),
       warnings=warnings,
       note='Predictions use the selected fitted algorithm and the training partition only. Validate on genuinely new data before deployment.')
}

api <- plumber::pr_post(api,'/excel/classification-workflow-v1',function(req,res){
  tryCatch({
    body <- req$body
    if(is.character(body)&&length(body)==1L)body<-charToRaw(body)
    if(!is.raw(body)||!length(body))stop('Expected raw JSON request.')
    if(length(body)>40*1024^2)stop('Request exceeds 40 MB.')
    payload <- jsonlite::fromJSON(rawToChar(body),simplifyVector=FALSE)
    bytes <- jsonlite::base64_dec(.st6_require(payload$workbook,'Missing workbook.'))
    if(length(bytes)>MAX_UPLOAD_SIZE)stop('Original dataset exceeds the upload limit.')
    fr <- .analytics_read_workbook(list(body=bytes),.st6_require(payload$sheet,'Choose original worksheet.'))
    action <- as.character(payload$action %||% '')
    newrows <- NULL
    if(action=='predict'){
      if(!is.null(payload$prediction_rows)){
        records <- payload$prediction_rows
        if(!length(records))stop('Enter at least one prediction row.')
        if(length(records)>5000L)stop('At most 5000 prediction rows.')
        cols <- unique(unlist(lapply(records,names),use.names=FALSE))
        newrows <- as.data.frame(setNames(lapply(cols,function(nm)vapply(records,function(rec){
          v<-rec[[nm]];if(is.null(v)||length(v)==0L)return(NA_character_)
          as.character(unlist(v,use.names=FALSE)[1])
        },character(1))),cols),stringsAsFactors=FALSE,check.names=FALSE)
      } else if(!is.null(payload$prediction_csv)){
        csvtext <- as.character(payload$prediction_csv)
        if(nchar(csvtext,type='bytes')>5*1024^2)stop('Prediction CSV exceeds 5 MB.')
        newrows <- utils::read.csv(text=csvtext,check.names=FALSE,stringsAsFactors=FALSE,
                                   na.strings=c('','NA'))
      } else stop('Provide manual values or a CSV batch file.')
    }
    .clf_workflow(fr,payload$options,action,newrows)
  },error=function(e){res$status<-422L;list(status='error',message=substr(conditionMessage(e),1,800))})
},parsers='octet',serializer=plumber::serializer_json(auto_unbox=TRUE,na='null',digits=12))
