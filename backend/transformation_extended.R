# Additional controlled transformations: preview/apply stay within the existing history workflow.
# No arbitrary user expressions or R eval are used.
.ref_transform_original <- .tr_transform
.ref_finite <- function(x,label){.tr_num(x,label)}
.ref_new_transform <- function(df,opt,other=NULL){
  op<-as.character(opt$operation %||% '')
  special<-c('auto_number','group_number','unit_conversion','numeric_function','text_function','date_extract','custom_bins')
  if(!op %in% special)return(.ref_transform_original(df,opt,other))
  if(ncol(df)<1L||nrow(df)<1L)stop('Dataset must contain rows and columns.')
  target<-.tr_new(df,as.character(opt$target %||% ''))
  col<-as.character(opt$column %||% '');operator<-as.character(opt$operator %||% '')
  value<-as.character(opt$value %||% '')
  before<-nrow(df);cb<-ncol(df)
  if(op=='auto_number'){
    df[[target]]<-as.integer(seq_len(nrow(df)))
    label<-paste('Auto number',target,'in current row order')
  } else if(op=='group_number') {
    .tr_col(df,col)
    keys<-as.character(df[[col]]);keys[is.na(keys)]<-'<Missing>'
    # Sequential numbering within each group, without sorting or changing row order.
    df[[target]]<-as.integer(ave(seq_along(keys),keys,FUN=seq_along))
    label<-paste('Number rows within',col)
  } else if(op=='unit_conversion') {
    .tr_col(df,col);x<-.ref_finite(df[[col]],col)
    factors<-c('km_to_m'=1000,'m_to_km'=.001,'cm_to_m'=.01,'m_to_cm'=100,
      'kg_to_g'=1000,'g_to_kg'=.001,'lb_to_kg'=.45359237,'kg_to_lb'=1/.45359237,
      'litre_to_ml'=1000,'ml_to_litre'=.001,'mile_to_km'=1.609344,'km_to_mile'=1/1.609344)
    if(!value %in% names(factors))stop('Choose a supported measurement conversion.')
    df[[target]]<-x*unname(factors[[value]]);label<-paste('Convert',col,value)
  } else if(op=='numeric_function') {
    .tr_col(df,col);x<-.ref_finite(df[[col]],col)
    operations<-c('ln','log10','square','sqrt','abs','zscore','minmax','rank','lag','lead','cumulative_sum','rolling_mean','pct_change','round')
    if(!operator %in% operations)stop('Unknown numeric function.')
    v<-x
    if(operator %in% c('ln','log10')&&any(!is.na(x)&x<=0))stop('Logarithms require strictly positive values. Review zero and negative rows before applying.')
    if(operator=='sqrt'&&any(!is.na(x)&x<0))stop('Square root requires nonnegative values.')
    if(operator %in% c('zscore','minmax')&&length(unique(x[is.finite(x)]))<2L)stop('Cannot standardize a constant column.')
    if(operator=='ln')v<-log(x)
    if(operator=='log10')v<-log10(x)
    if(operator=='square')v<-x^2
    if(operator=='sqrt')v<-sqrt(x)
    if(operator=='abs')v<-abs(x)
    if(operator=='zscore')v<-(x-mean(x,na.rm=TRUE))/stats::sd(x,na.rm=TRUE)
    if(operator=='minmax'){rx<-range(x,na.rm=TRUE);v<-(x-rx[1L])/diff(rx)}
    if(operator=='rank')v<-rank(x,ties.method='average',na.last='keep')
    if(operator=='cumulative_sum')v<-cumsum(replace(x,is.na(x),0));
    if(operator %in% c('lag','lead','rolling_mean','pct_change')){
      k<-suppressWarnings(as.integer(value));if(!length(k)||is.na(k)||k<1L||k>1000L)stop('Enter a valid positive period or window (1–1000).')
      n<-length(x)
      if(operator=='lag')v<-if(k>=n)rep(NA_real_,n) else c(rep(NA_real_,k),x[seq_len(n-k)])
      if(operator=='lead')v<-if(k>=n)rep(NA_real_,n) else c(x[(k+1L):n],rep(NA_real_,k))
      if(operator=='rolling_mean'){
        # O(n) rolling sum/count rather than looping over every window (O(n * k)).
        v<-rep(NA_real_,n)
        if(k<=n){
          good<-is.finite(x);clean<-x;clean[!good]<-0
          running<-c(0,cumsum(clean));missing<-c(0,cumsum(as.integer(!good)))
          end<-seq.int(k,n)
          total<-running[end+1L]-running[end-k+1L]
          missing_count<-missing[end+1L]-missing[end-k+1L]
          v[end]<-ifelse(missing_count==0L,total/k,NA_real_)
        }
      }
      if(operator=='pct_change'){
        prior<-if(k>=n)rep(NA_real_,n) else c(rep(NA_real_,k),x[seq_len(n-k)])
        if(any(!is.na(prior)&prior==0))stop('Percentage change cannot divide by zero in the lagged column.')
        v<-100*(x-prior)/abs(prior)
      }
    }
    if(operator=='round'){
      digits<-suppressWarnings(as.integer(value))
      if(!length(digits)||is.na(digits)||digits<0||digits>8)stop('Enter 0–8 decimal places.')
      v<-round(x,digits)
    }
    if(any(!is.na(v)&!is.finite(v)))stop('The numerical transformation produced non-finite values. Check extremes or missing values.')
    df[[target]]<-as.numeric(v);label<-paste('Calculate',operator,'for',col)
  } else if(op=='text_function') {
    .tr_col(df,col)
    if(!operator %in% c('upper','lower','title','trim','replace','prefix','suffix'))stop('Unsupported text operation.')
    x<-as.character(df[[col]]);x[is.na(df[[col]])]<-NA_character_
    if(operator=='upper')v<-toupper(x)
    if(operator=='lower')v<-tolower(x)
    if(operator=='title')v<-tools::toTitleCase(tolower(x))
    if(operator=='trim')v<-trimws(gsub('[[:space:]]+',' ',x))
    if(operator=='replace'){
      segments<-strsplit(value,'|||',fixed=TRUE)[[1]]
      if(length(segments)!=2L||!nzchar(segments[1]))stop('Replacement requires OLD|||NEW, with a nonempty search string.')
      v<-gsub(segments[1],segments[2],x,fixed=TRUE)
    }
    if(operator=='prefix')v<-paste0(value,x)
    if(operator=='suffix')v<-paste0(x,value)
    v[is.na(x)]<-NA_character_;df[[target]]<-v
    label<-paste('Text',operator,'for',col)
  } else if(op=='date_extract'){
    .tr_col(df,col)
    if(!operator %in% c('year','month','day','weekday'))stop('Choose year, month, day or weekday.')
    x<-df[[col]]
    if(inherits(x,'Date'))v<-x else {
      raw<-as.character(x)
      v<-suppressWarnings(as.Date(raw,format='%Y-%m-%d'))
      if(any(!is.na(raw)&nzchar(raw)&is.na(v)))stop('Date extraction expects YYYY-MM-DD strings or an actual Date column.')
    }
    df[[target]]<-if(operator=='year')as.integer(format(v,'%Y')) else if(operator=='month')as.integer(format(v,'%m')) else if(operator=='day')as.integer(format(v,'%d')) else weekdays(v)
    label<-paste('Extract',operator,'from',col)
  } else if(op=='custom_bins'){
    .tr_col(df,col);x<-.ref_finite(df[[col]],col)
    edges<-suppressWarnings(as.numeric(trimws(strsplit(value,',',fixed=TRUE)[[1]])))
    if(length(edges)<1L||length(edges)>20L||any(!is.finite(edges))||anyDuplicated(edges)||is.unsorted(edges,strictly=TRUE))
      stop('Enter strictly increasing numeric cut points separated by commas, e.g. 15,65.')
    edges<-c(-Inf,edges,Inf)
    groups<-cut(x,breaks=edges,include.lowest=TRUE,right=FALSE,ordered_result=TRUE)
    df[[target]]<-as.character(groups);label<-paste('Create bins from',col)
  }
  if(ncol(df)>500L)stop('Maximum 500 columns after transformation.')
  rownames(df)<-NULL
  list(data=df,report=list(status='ok',label=label,affected=nrow(df),unit='rows',
    rows_before=before,rows_after=nrow(df),columns_before=cb,columns_after=ncol(df),
    changes=list(list(row=0L,before=paste(before,'rows x',cb,'columns'),
      after=paste(nrow(df),'rows x',ncol(df),'columns'))),
    sample=lapply(head(seq_len(nrow(df)),8),function(i)as.list(df[i,,drop=FALSE]))))
}
.tr_transform <- .ref_new_transform
