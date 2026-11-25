# Stat Studio Phase 6: inference and visuals on the selected working worksheet.
# No user-supplied R expression is evaluated. Analyses are read-only.
.st6_require <- function(x, msg) if (is.null(x) || length(x)!=1L || !is.character(x) || !nzchar(x)) stop(msg) else x
.st6_col <- function(d,n, numeric=FALSE) {
  n <- .st6_require(n, 'Please select a column.')
  if (!n %in% names(d)) stop('Column not found: ',n)
  if(numeric && (!is.numeric(d[[n]]) || inherits(d[[n]], c('Date','POSIXt')))) stop(n,' must be a numeric column.')
  n
}
.st6_n <- function(x) { x <- as.numeric(x); if(length(x)!=1 || !is.finite(x)) NULL else unname(x) }
.st6_clean <- function(x) { if(is.numeric(x)) x[!is.finite(x)] <- NA_real_; x }
.st6_grid <- function(x,kind='hist') {
  x <- .st6_clean(x); x <- x[!is.na(x)]; if (!length(x)) return(list())
  if(kind=='qq') { if(length(x)<3) return(list()); q<-stats::qqnorm(x,plot.it=FALSE);take<-unique(round(seq(1,length(q$x),length.out=min(250,length(q$x)))));return(lapply(take,function(i)list(x=.st6_n(q$x[i]),y=.st6_n(q$y[i])))) }
  if(length(unique(x))==1) return(list(list(x=.st6_n(x[1]),y=length(x))))
  breaks <- pretty(range(x),n=20); breaks <- breaks[is.finite(breaks)]
  if(length(breaks)<2 || length(breaks)>300) return(list())
  h<-hist(x,breaks=breaks,plot=FALSE,include.lowest=TRUE)
  lapply(seq_along(h$counts),function(i) list(x=.st6_n(h$mids[i]),y=as.integer(h$counts[i]),lower=.st6_n(h$breaks[i]),upper=.st6_n(h$breaks[i+1])))
}
.st6_scatter <- function(x,y,group=NULL,limit=350L){i<-which(is.finite(x)&is.finite(y));if(!length(i))return(list());if(length(i)>limit)i<-i[unique(round(seq(1,length(i),length.out=limit)))];lapply(i,function(j) list(x=.st6_n(x[j]),y=.st6_n(y[j]),group=if(is.null(group))NULL else as.character(group[j]))) }
.st6_groups <- function(g,y){ groups<-unique(as.character(g[!is.na(g)]));if(length(groups)>35)groups<-groups[1:35]; lapply(groups,function(a){v<-y[as.character(g)==a];v<-v[is.finite(v)];list(name=a,n=length(v),mean=if(length(v)) .st6_n(mean(v)) else NULL,median=if(length(v)) .st6_n(median(v)) else NULL,sd=if(length(v)>1) .st6_n(sd(v)) else NULL)}) }
.st6_fmt <- function(x){if(is.null(x)||!length(x)||!is.finite(x))'not available' else format(round(x,3),nsmall=3,trim=TRUE)}
.st6_interpret <- function(method,p=NULL,estimate=NULL,n=NULL,details=''){
  evidence <- if(is.null(p)) 'This analysis is descriptive; no statistical significance test was performed.' else if(p<0.05) 'The p-value is below 0.05; this is evidence against the specified null hypothesis under the model assumptions.' else 'The p-value is 0.05 or greater; the data do not provide strong evidence against the specified null hypothesis.'
  prefix<-paste0(method,' analyzed ',n %||% 'the available',' complete observations. ')
  list(simple=paste0(prefix,if(!is.null(estimate))paste0('The main estimate is ',.st6_fmt(estimate),'. ') else '',evidence,' ',details),
       detailed=paste0('Method: ',method,'. Valid observations: ',n %||% 'not available','. Estimate: ',.st6_fmt(estimate),'. p-value: ',.st6_fmt(p),'. ',evidence,' ',details,' Check design assumptions and missing data before drawing conclusions.'),
       academic=paste0('A ',method,' analysis was conducted using ',n %||% 'available',' complete observations (estimate = ',.st6_fmt(estimate),if(!is.null(p))paste0(', p = ',.st6_fmt(p)) else '','). ',evidence,' ',details,' Association is not evidence of causation; statistical significance alone does not establish practical importance.'))
}
`%||%` <- function(x,y) if(is.null(x)||length(x)==0|| (length(x)==1 && is.na(x))) y else x
.st6_analyze <- function(d,opts) {
  method<-as.character(opts$method %||% ''); a<-as.character(opts$x %||% ''); b<-as.character(opts$y %||% ''); group<-as.character(opts$group %||% ''); time<-as.character(opts$time %||% ''); predictors<-as.character(unlist(opts$predictors %||% character(),use.names=FALSE))
  supported<-c('describe','normality','correlation','ttest','paired_ttest','wilcoxon','paired_wilcoxon','anova','kruskal','chisquare','fisher','linear','logistic','trend','pca','kmeans')
  if(!method %in% supported)stop('Please select a supported statistical method.')
  result<-list(status='ok',method=method,stats=list(),plot=list(type='none',points=list()),warnings=character(),details=list())
  set <- function(title,n,estimate=NULL,p=NULL,more=list(),plot=list(type='none',points=list()),caution=''){
    result$title<<-title;result$stats<<-c(list(n=as.integer(n),estimate=.st6_n(estimate),p=.st6_n(p)),more);result$plot<<-plot;result$interpretations<<-.st6_interpret(title,.st6_n(p),.st6_n(estimate),n,caution)
  }
  numeric_x <- function(n){.st6_col(d,n,TRUE);.st6_clean(d[[n]])}
  raw_x <- function(n){.st6_col(d,n,FALSE);d[[n]]}
  if(method=='describe'){
    x<-numeric_x(a);v<-x[is.finite(x)];n<-length(v);if(!n)stop('No valid numeric values.')
    s<-if(n>1)sd(v) else NA_real_; set(paste('Distribution of',a),n,mean(v),more=list(median=.st6_n(median(v)),sd=.st6_n(s),q1=.st6_n(unname(quantile(v,.25))),q3=.st6_n(unname(quantile(v,.75))),min=min(v),max=max(v),missing=sum(!is.finite(x))),plot=list(type='histogram',points=.st6_grid(v),mean=.st6_n(mean(v)),sd=.st6_n(s),median=.st6_n(median(v))),caution='Distribution shape must be checked before assuming normality.')
  }else if(method=='normality'){
    x<-numeric_x(a);v<-x[is.finite(x)];n<-length(v);if(n<3||n>5000)stop('Shapiro-Wilk requires 3 to 5,000 observations.');if(length(unique(v))<2)stop('Values must vary.');test<-shapiro.test(v)
    set(paste('Shapiro-Wilk normality test:',a),n,unname(test$statistic),test$p.value,more=list(statistic=.st6_n(unname(test$statistic))),plot=list(type='scatter',points=.st6_grid(v,'qq'),x_label='Theoretical normal quantiles',y_label=a),caution='A small p-value suggests deviation from normality; a large p-value does not prove normality. Inspect the Q-Q plot.')
  }else if(method=='correlation'){
    x<-numeric_x(a);y<-numeric_x(b);ok<-is.finite(x)&is.finite(y);x<-x[ok];y<-y[ok];n<-length(x);if(n<4)stop('At least 4 complete pairs are needed.');if(sd(x)==0||sd(y)==0)stop('Both variables must vary.');kind<-as.character(opts$variant %||% 'pearson');if(!kind %in% c('pearson','spearman','kendall'))stop('Invalid correlation method.')
    test<-suppressWarnings(cor.test(x,y,method=kind,exact=FALSE));coef<-unname(test$estimate);set(paste(tools::toTitleCase(kind),'correlation:',a,'and',b),n,coef,test$p.value,more=list(coefficient=.st6_n(coef)),plot=list(type='scatter',points=.st6_scatter(x,y),x_label=a,y_label=b),caution='Correlation measures association, not causation. Independent pairs and suitable measurement scales must be assessed.')
  }else if(method %in% c('ttest','wilcoxon','anova','kruskal')){
    y<-numeric_x(a);g<-raw_x(group);ok<-is.finite(y)&!is.na(g)&nzchar(trimws(as.character(g)));y<-y[ok];g<-factor(as.character(g[ok]));n<-length(y);k<-nlevels(g)
    if(n<4||k<2||k>35)stop('Need 2 to 35 non-empty groups and at least 4 valid observations.')
    if(method %in% c('ttest','wilcoxon')&&k!=2)stop('This test requires exactly two groups.')
    if(method=='ttest') {test<-t.test(y~g);estimate<-unname(diff(test$estimate));pv<-test$p.value;extra<-list(statistic=.st6_n(unname(test$statistic)),confidence_interval=as.numeric(test$conf.int),estimate_note='Difference in group means: second minus first')} 
    else if(method=='wilcoxon'){test<-suppressWarnings(wilcox.test(y~g,exact=FALSE));estimate<-unname(test$statistic);pv<-test$p.value;extra<-list(statistic=.st6_n(estimate),estimate_note='Wilcoxon rank-sum statistic, not difference in means')}
    else if(method=='anova'){fit<-aov(y~g);tab<-summary(fit)[[1]];estimate<-tab[1,'F value'];pv<-tab[1,'Pr(>F)'];extra<-list(statistic=.st6_n(estimate),estimate_note='F statistic')}
    else {test<-kruskal.test(y~g);estimate<-unname(test$statistic);pv<-test$p.value;extra<-list(statistic=.st6_n(estimate),estimate_note='Kruskal-Wallis chi-squared statistic')}
    set(paste(switch(method,ttest='Welch t-test',wilcoxon='Wilcoxon rank-sum',anova='One-way ANOVA',kruskal='Kruskal-Wallis'),':',a,'by',group),n,estimate,pv,more=c(extra,list(groups=.st6_groups(g,y))),plot=list(type='groups',points=.st6_groups(g,y)),caution='Group independence must be confirmed from the study design; group distributions and sample sizes require inspection.')
  }else if(method %in% c('paired_ttest','paired_wilcoxon')){
    x<-numeric_x(a);y<-numeric_x(b);ok<-is.finite(x)&is.finite(y);x<-x[ok];y<-y[ok];n<-length(x);if(n<3)stop('At least 3 paired observations are needed.');if(method=='paired_ttest'){test<-t.test(x,y,paired=TRUE);est<-mean(x-y)}else{test<-suppressWarnings(wilcox.test(x,y,paired=TRUE,exact=FALSE));est<-unname(test$statistic)}
    set(if(method=='paired_ttest')'Paired t-test' else 'Paired Wilcoxon signed-rank test',n,est,test$p.value,plot=list(type='scatter',points=.st6_scatter(x,y),x_label=a,y_label=b),caution='Rows must represent correctly matched pairs; this cannot be inferred from column types.')
  }else if(method %in% c('chisquare','fisher')){
    x<-raw_x(a);y<-raw_x(b);ok<-!is.na(x)&!is.na(y)&nzchar(trimws(as.character(x)))&nzchar(trimws(as.character(y)));t<-table(as.character(x[ok]),as.character(y[ok]));n<-sum(t)
    if(n<4||nrow(t)<2||ncol(t)<2)stop('Both categories must have at least two levels and enough complete records.');if(nrow(t)*ncol(t)>100)stop('Too many category combinations (maximum 100).')
    if(method=='chisquare'){test<-suppressWarnings(chisq.test(t,correct=FALSE));if(any(test$expected<5))result$warnings<-c(result$warnings,'Some expected cell frequencies are under 5; the chi-square approximation may be unreliable. Consider Fisher for small tables.');estimate<-unname(test$statistic)} else {if(nrow(t)*ncol(t)>16)stop('Fisher exact test is limited to tables with 16 cells or fewer.');test<-fisher.test(t,workspace=2e6);estimate<-NULL}
    counts<-lapply(seq_len(nrow(t)),function(i)list(name=rownames(t)[i],n=as.integer(sum(t[i,]))))
    set(if(method=='chisquare')'Chi-square test of independence' else 'Fisher exact test',n,estimate,test$p.value,more=list(contingency=list(rows=rownames(t),columns=colnames(t),counts=unname(as.matrix(t)))),plot=list(type='groups',points=counts),caution='These tests assess association between categories, not causality. Observations must be independent.')
  }else if(method %in% c('linear','logistic')){
    dep<-numeric_x(a);if(method=='logistic'){if(!all(na.omit(dep) %in% c(0,1)))stop('Logistic outcome must be numeric 0 or 1.');}
    predictors<-unique(predictors[nzchar(predictors)]);if(!length(predictors)||length(predictors)>8)stop('Choose 1 to 8 predictors.');if(a %in% predictors)stop('Outcome cannot also be a predictor.');for(p in predictors).st6_col(d,p)
    frame<-d[c(a,predictors)];for(nm in names(frame))if(is.numeric(frame[[nm]]))frame[[nm]]<-.st6_clean(frame[[nm]])
    frame<-frame[stats::complete.cases(frame),,drop=FALSE];n<-nrow(frame);if(n<max(12,3*length(predictors)+3))stop('Not enough complete observations for this model.');if(method=='logistic'&&length(unique(frame[[a]]))!=2)stop('Logistic outcome must contain both 0 and 1.')
    for(p in predictors){if(is.character(frame[[p]]))frame[[p]]<-factor(frame[[p]]);if(length(unique(frame[[p]]))<2)stop('Predictor ',p,' must vary.');if(is.factor(frame[[p]])&&nlevels(frame[[p]])>30)stop('Too many levels in predictor ',p,'.')}
    f<-reformulate(predictors,response=a);fit<-if(method=='linear')lm(f,data=frame) else suppressWarnings(glm(f,data=frame,family=binomial()));co<-summary(fit)$coefficients
    if(anyNA(co[,1]))result$warnings<-c(result$warnings,'Some coefficients were not estimable (possible collinearity).')
    rows<-lapply(seq_len(nrow(co)),function(i)list(term=rownames(co)[i],estimate=.st6_n(co[i,1]),std_error=.st6_n(co[i,2]),p=.st6_n(co[i,ncol(co)])))
    if(method=='linear'){fstat<-summary(fit)$fstatistic;pv<-if(is.null(fstat))NULL else pf(fstat[1],fstat[2],fstat[3],lower.tail=FALSE);r2<-summary(fit)$r.squared;plot<-list(type='scatter',points=.st6_scatter(fitted(fit),residuals(fit)),x_label='Fitted values',y_label='Residuals');set('Multiple linear regression',n,r2,pv,more=list(r_squared=.st6_n(r2),coefficients=rows),plot=plot,caution='Residual patterns, influence, linearity, heteroscedasticity, independence and collinearity require review. R-squared is not predictive validation.')}
    else{if(any(abs(co[,1])>20,na.rm=TRUE))result$warnings<-c(result$warnings,'Large coefficients suggest possible separation or instability.');set('Binary logistic regression',n,NULL,NULL,more=list(aic=.st6_n(AIC(fit)),coefficients=rows),plot=list(type='scatter',points=.st6_scatter(seq_len(n),fitted(fit)),x_label='Observation number',y_label='Predicted probability'),caution='Coefficients represent log-odds. Inspect calibration, class balance, separation and independent observations. AIC is not out-of-sample performance.')}
  }else if(method=='trend'){
    y<-numeric_x(a);tt<-raw_x(time);if(inherits(tt,c('Date','POSIXt')))tx<-as.numeric(tt) else if(is.numeric(tt))tx<-as.numeric(tt) else {tx<-suppressWarnings(as.numeric(tt));if(any(!is.na(tt)&!is.finite(tx)))stop('Choose a numeric year/date index or actual date column.')}
    ok<-is.finite(y)&is.finite(tx);tx<-tx[ok];y<-y[ok];n<-length(y);if(n<4||length(unique(tx))<3)stop('At least four complete observations with three unique time points are needed.');ord<-order(tx);tx<-tx[ord];y<-y[ord];fit<-lm(y~tx);coef<-unname(coef(fit)[2]);pv<-summary(fit)$coefficients[2,4];if(anyDuplicated(tx))result$warnings<-c(result$warnings,'Repeated time points detected. The trend treats all rows as independent; confirm your time-series or panel design.')
    set('Exploratory linear trend',n,coef,pv,more=list(r_squared=.st6_n(summary(fit)$r.squared)),plot=list(type='scatter',points=.st6_scatter(tx,y),x_label=time,y_label=a),caution='This is an exploratory linear trend, not forecasting. Serial dependence, seasonality and panel structure are not corrected for.')
  }else if(method=='pca'){
    predictors<-unique(predictors);if(length(predictors)<2||length(predictors)>15)stop('PCA requires 2 to 15 numeric columns.');for(p in predictors)numeric_x(p);frame<-as.data.frame(lapply(d[predictors],.st6_clean));complete_rows<-which(complete.cases(frame));frame<-frame[complete_rows,,drop=FALSE];n<-nrow(frame);if(n<max(5,length(predictors)+1))stop('Not enough complete observations.');if(any(vapply(frame,sd,numeric(1))==0))stop('All selected variables must vary.');fit<-prcomp(frame,center=TRUE,scale.=TRUE);variance<-fit$sdev^2/sum(fit$sdev^2);pts<-lapply(seq_len(min(n,1000)),function(i)list(x=.st6_n(fit$x[i,1]),y=.st6_n(fit$x[i,2]),row=as.integer(complete_rows[i]),values=as.list(vapply(frame[i,,drop=FALSE],as.numeric,numeric(1)))));set('Principal component analysis',n,variance[1],more=list(selected_variables=predictors,explained_variance=as.numeric(round(variance,6)),loadings=lapply(seq_len(nrow(fit$rotation)),function(i)list(variable=rownames(fit$rotation)[i],pc1=.st6_n(fit$rotation[i,1]),pc2=.st6_n(fit$rotation[i,2])))),plot=list(type='scatter',points=pts,x_label='PC1',y_label='PC2'),caution='Variables were standardized. PCA is descriptive and does not establish causal factors.')
  }else if(method=='kmeans'){
    predictors<-unique(predictors);if(length(predictors)<2||length(predictors)>12)stop('Clustering requires 2 to 12 numeric columns.');for(p in predictors)numeric_x(p);frame<-as.data.frame(lapply(d[predictors],.st6_clean));complete_rows<-which(complete.cases(frame));frame<-frame[complete_rows,,drop=FALSE];n<-nrow(frame);k<-suppressWarnings(as.integer(opts$clusters %||% 3));if(!is.finite(k)||k<2||k>8||n<k*3)stop('Choose 2 to 8 clusters with at least 3 observations per cluster.');if(any(vapply(frame,sd,numeric(1))==0))stop('All selected variables must vary.');scaled<-scale(frame);if(nrow(unique(scaled))<k)stop('Not enough distinct points for the requested clusters.');set.seed(23);fit<-kmeans(scaled,centers=k,nstart=10,iter.max=100);point<-lapply(seq_len(min(n,1000)),function(i)list(x=.st6_n(scaled[i,1]),y=.st6_n(scaled[i,2]),group=paste('Cluster',fit$cluster[i]),row=as.integer(complete_rows[i]),values=as.list(vapply(frame[i,,drop=FALSE],as.numeric,numeric(1)))));set('K-means clustering (exploratory)',n,fit$betweenss/fit$totss,more=list(cluster_sizes=as.integer(fit$size),selected_variables=predictors,cluster_profile=lapply(seq_len(k),function(i)list(cluster=paste('Cluster',i),n=as.integer(fit$size[i]),means=as.list(vapply(frame[fit$cluster==i,,drop=FALSE],mean,numeric(1))))),between_total_ratio=as.numeric(fit$betweenss/fit$totss)),plot=list(type='scatter',points=point,x_label=predictors[1],y_label=predictors[2]),caution='Variables are standardized. Cluster count is user-selected; cluster validity and stability are not established.')
  }
  result$warnings<-as.character(result$warnings);result
}
# Accept both Plumber's parsed application/json body and raw JSON.
# Depending on parser configuration, req$body can be a list, raw bytes, or text.
.st6_payload <- function(req) {
  body <- req$body
  if(is.list(body) && !is.null(body$workbook)) return(body)
  if(is.raw(body)) return(jsonlite::fromJSON(rawToChar(body), simplifyVector=FALSE))
  if(is.character(body) && length(body)==1L && nzchar(body)) return(jsonlite::fromJSON(body, simplifyVector=FALSE))
  post <- req$postBody
  if(is.raw(post)) return(jsonlite::fromJSON(rawToChar(post), simplifyVector=FALSE))
  if(is.character(post) && length(post)==1L && nzchar(post)) return(jsonlite::fromJSON(post, simplifyVector=FALSE))
  stop('Could not decode the statistics request. Check the server JSON parser.')
}
api <- plumber::pr_post(api, '/excel/statistics', function(req,res) {
  tryCatch({
    body_size <- if(is.raw(req$postBody)) length(req$postBody) else if(is.character(req$postBody)) nchar(req$postBody, type='bytes') else 0
    if(length(body_size)==1L && is.finite(body_size) && body_size>40*1024^2) stop('Statistical analysis request too large.')
    payload <- .st6_payload(req)
    if(!is.list(payload$options)) stop('Missing analysis options.')
    bytes <- jsonlite::base64_dec(.st6_require(payload$workbook,'Missing workbook.'))
    if(length(bytes)>MAX_UPLOAD_SIZE) stop('Workbook exceeds upload limit.')
    sheet <- .st6_require(payload$sheet,'Please choose a worksheet.')
    df <- .analytics_read_workbook(list(body=bytes),sheet)
    .st6_analyze(df,payload$options)
  },error=function(e){res$status<-422L;list(status='error',message=conditionMessage(e))})
},serializer=plumber::serializer_json(auto_unbox=TRUE,na='null',digits=12))
