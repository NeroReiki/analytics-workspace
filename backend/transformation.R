# Stat Studio Phase 5 — controlled transformations, no arbitrary formula evaluation.
.tr_required <- function(x, label) {
  if (!is.character(x) || length(x)!=1L || is.na(x) || !nzchar(trimws(x))) stop('Enter ',label,'.')
  x
}
.tr_col <- function(df, nm) {if (!is.character(nm) || length(nm)!=1L || !nm %in% names(df)) stop('Column not found: ',nm); nm}
.tr_new <- function(df, nm) {nm <- .tr_required(nm,'new column name'); if(nm %in% names(df)) stop('Column already exists: ',nm); if(nchar(nm)>80L) stop('Column name too long.'); nm}
.tr_text <- function(x) {v <- trimws(as.character(x)); v[is.na(x)] <- NA_character_; v}
.tr_num <- function(x,nm) {if(!is.numeric(x)||inherits(x,c('Date','POSIXt'))) stop('Choose numeric column for ',nm);if(any(!is.na(x)&!is.finite(x))) stop('Non-finite values in ',nm);x}
.tr_comparison <- function(x, operator, value) {
  if (!operator %in% c('eq','ne','gt','ge','lt','le','contains','missing','not_missing')) stop('Invalid comparison operator.')
  if(operator=='missing') return(is.na(x)|(is.character(x)&!is.na(x)&!nzchar(trimws(x))))
  if(operator=='not_missing')return(!(is.na(x)|(is.character(x)&!is.na(x)&!nzchar(trimws(x)))))
  if(operator=='contains') {if(!is.character(x)) stop('Contains requires a text column.');return(!is.na(x)&grepl(value,x,fixed=TRUE))}
  if(inherits(x,c('Date','POSIXt')))stop('Date filtering is not supported by this comparison. Convert to text if needed.')
  if(is.numeric(x)) {v<-suppressWarnings(as.numeric(value));if(!is.finite(v))stop('Enter a valid numeric comparison value.')}
  else if(is.logical(x)) {if(!tolower(value) %in% c('true','false'))stop('Use true or false.'); v<-tolower(value)=='true'}
  else v<-value
  result<-switch(operator,eq=x==v,ne=x!=v,gt=x>v,ge=x>=v,lt=x<v,le=x<=v)
  result[is.na(result)]<-FALSE;result
}
.tr_transform <- function(df, opt, other=NULL) {
  op<-as.character(opt$operation %||% ''); col<-as.character(opt$column %||% ''); target<-as.character(opt$target %||% '')
  second<-as.character(opt$otherColumn %||% ''); operator<-as.character(opt$operator %||% 'eq'); value<-as.character(opt$value %||% '')
  key<-as.character(opt$key %||% ''); aggregation<-as.character(opt$aggregation %||% 'sum')
  before<-nrow(df); cb<-ncol(df); label<-op
  if(!nrow(df) || !ncol(df))stop('Input worksheet must have records and columns.')
  if(op=='rename') { .tr_col(df,col); target<-.tr_new(df,target);names(df)[names(df)==col]<-target;label<-paste('Rename',col,'to',target) }
  else if(op=='remove_column') { .tr_col(df,col);if(ncol(df)==1)stop('Cannot remove the last column.');df[[col]]<-NULL;label<-paste('Remove',col) }
  else if(op=='duplicate_column') { .tr_col(df,col);target<-.tr_new(df,target);df[[target]]<-df[[col]];label<-paste('Duplicate',col,'as',target) }
  else if(op=='convert') {
    .tr_col(df,col); if(!value %in% c('numeric','text','categorical','date','logical'))stop('Select a supported type.')
    x<-df[[col]];empty<-is.na(x)|(is.character(x)&!nzchar(trimws(x))); raw<-as.character(x)
    if(value=='numeric') {if(inherits(x,c('Date','POSIXt')))stop('Convert dates to text first.'); z<-suppressWarnings(as.numeric(raw)); if(any(!empty & !is.finite(z)))stop('Some values are not valid numbers.')}
    else if(value=='text') z<-raw
    else if(value=='categorical') {
      # Explicit labels distinguish year categories from automatic year detection.
      z<-raw
      observed<-raw[!empty]
      if(grepl('^(year|tahun|fiscal[ _-]?year|reporting[ _-]?year)([ _-].*)?$',col,ignore.case=TRUE)&&length(observed)&&all(grepl('^[0-9]{4}$',observed))&&all(as.numeric(observed)>=1800&as.numeric(observed)<=2200)) z[!empty]<-paste('Year',observed)
      # Keep actual dates as text category labels, not numeric Excel serials.
      if(inherits(x,'POSIXt')) z<-format(x,'%Y-%m-%d %H:%M:%S',tz='UTC')
    }
    else if(value=='logical') {txt<-tolower(trimws(raw));if(any(!empty & !txt %in% c('true','false','1','0')))stop('Values must be TRUE/FALSE or 1/0.'); z<-txt %in% c('true','1')}
    else {if(inherits(x,'POSIXt'))stop('Convert timestamps to text first.');z<-suppressWarnings(as.Date(raw,'%Y-%m-%d'));if(any(!empty & (is.na(z)|format(z,'%Y-%m-%d')!=raw)))stop('Use valid YYYY-MM-DD dates.')}
    z[empty]<-NA;df[[col]]<-z;label<-paste('Convert',col,'to',value)
  }
  else if(op=='calculate') {
    .tr_col(df,col);target<-.tr_new(df,target);a<-.tr_num(df[[col]],col)
    if(operator %in% c('add','subtract','multiply','divide')) {
      if(nzchar(second)){.tr_col(df,second);b<-.tr_num(df[[second]],second)}else {v<-suppressWarnings(as.numeric(value));if(!is.finite(v))stop('Enter a numeric constant or second column.');b<-v}
      if(operator=='divide' && any(!is.na(b)&b==0))stop('Division by zero detected.')
      z<-switch(operator,add=a+b,subtract=a-b,multiply=a*b,divide=a/b)
    } else if(operator %in% c('log','sqrt','abs','round')) {
      if(operator=='log'&&any(!is.na(a)&a<=0))stop('Log requires positive numbers.')
      if(operator=='sqrt'&&any(!is.na(a)&a<0))stop('Square root requires non-negative numbers.')
      z<-switch(operator,log=log(a),sqrt=sqrt(a),abs=abs(a),round=round(a,3))
    }else stop('Unsupported calculation.')
    if(any(!is.na(z)&!is.finite(z)))stop('Calculation generated invalid values.');df[[target]]<-z;label<-paste('Calculate',target)
  }
  else if(op=='conditional') {
    .tr_col(df,col);target<-.tr_new(df,target);parts<-strsplit(value,'|||',fixed=TRUE)[[1]]
    if(length(parts)!=3L)stop('Enter comparison and two output labels.')
    yes<-parts[2];no<-parts[3]; if(!nzchar(yes)||!nzchar(no))stop('Output labels cannot be blank.')
    cond<-.tr_comparison(df[[col]],operator,parts[1]);df[[target]]<-ifelse(cond,yes,no);label<-paste('Conditional column',target)
  }
  else if(op=='filter') { .tr_col(df,col);match<-.tr_comparison(df[[col]],operator,value);if(!any(match))stop('Filter would remove every row.');df<-df[match,,drop=FALSE];label<-paste('Filter',col,operator,value) }
  else if(op=='sort') { .tr_col(df,col);if(!operator %in% c('asc','desc'))stop('Select ascending or descending.');df<-df[order(df[[col]],decreasing=operator=='desc',na.last=TRUE),,drop=FALSE];label<-paste('Sort',col,operator) }
  else if(op=='aggregate') {
    .tr_col(df,col);if(!aggregation %in% c('count','sum','mean','median','min','max'))stop('Invalid summary measure.')
    if(aggregation!='count'){.tr_col(df,second); .tr_num(df[[second]],second)}
    grp<-as.character(df[[col]]);grp[is.na(grp)]<-'<Missing>';levels<-unique(grp)
    if(length(levels)>20000L)stop('Too many groups (maximum 20,000).')
    vals<-lapply(levels,function(g){idx<-which(grp==g);if(aggregation=='count')return(length(idx)); x<-df[[second]][idx];x<-x[!is.na(x)];if(!length(x))return(NA_real_);switch(aggregation,sum=sum(x),mean=mean(x),median=median(x),min=min(x),max=max(x))})
    df<-data.frame(group=levels, value=as.numeric(unlist(vals)),check.names=FALSE);names(df)<-c(col,if(aggregation=='count')'count' else paste(aggregation,second,sep='_'));label<-paste('Aggregate by',col,aggregation)
  }
  else if(op=='pivot_longer') {
    .tr_col(df,col); others<-setdiff(names(df),col);if(!length(others))stop('At least two columns are required.');
    # Excel stores one column type. Reject mixed value types rather than silently coercing.
    types<-vapply(df[others],function(x) if(is.numeric(x))'numeric' else if(is.character(x))'character' else if(is.logical(x))'logical' else if(inherits(x,'Date'))'date' else 'other',character(1))
    if(length(unique(types))!=1L || any(!types %in% c('numeric','character','logical')))stop('Unpivot requires value columns with the same numeric, text or logical type. Select another identifier.')
    if(nrow(df)*length(others)>250000L)stop('Long format exceeds 250,000 rows.')
    df<-data.frame(rep(df[[col]],times=length(others)),rep(others,each=before),unlist(df[others],use.names=FALSE),check.names=FALSE);names(df)<-c(col,'variable','value');label<-paste('Unpivot all except',col)
  }
  else if(op=='pivot_wider') {
    .tr_col(df,col);.tr_col(df,second);.tr_col(df,key)
    if(length(unique(c(col,second,key)))!=3L)stop('Identifier, category, and value columns must differ.')
    categories<-unique(as.character(df[[second]]));if(any(is.na(categories)|!nzchar(categories)))stop('Category names cannot be blank.')
    if(length(categories)>100L)stop('Maximum 100 wide categories.'); if(anyDuplicated(paste(as.character(df[[col]]),as.character(df[[second]]),sep='\r')))stop('Multiple values for the same identifier/category. Aggregate first.')
    identifiers<-unique(df[[col]]);result<-data.frame(identifiers,check.names=FALSE);names(result)<-col
    for(cat in categories){nm<-make.names(cat,unique=FALSE);if(nm %in% names(result))stop('Category columns collide after sanitization.');vec<-df[[key]][rep(NA_integer_,length(identifiers))];pos<-match(df[[col]][as.character(df[[second]])==cat],identifiers);vec[pos]<-df[[key]][as.character(df[[second]])==cat];result[[nm]]<-vec}
    df<-result;label<-paste('Pivot wider by',second)
  }
  else if(op %in% c('append','join')) {
    if(is.null(other)||!nrow(other))stop('Upload a second dataset with at least one row.')
    if(op=='append') {
      if(!setequal(names(df),names(other)))stop('Append requires matching column names. Rename columns first.')
      other<-other[names(df)];for(nm in names(df)){if(!identical(class(df[[nm]]),class(other[[nm]])))stop('Column types must match for append: ',nm)}
      df<-rbind(df,other);label<-'Append second dataset'
    }else{
      .tr_col(df,col);if(!key %in% names(other))stop('Join key missing in second dataset.');
      if(!identical(class(df[[col]]),class(other[[key]])))stop('Join keys must have the same data type.');if(anyNA(df[[col]])||anyNA(other[[key]]))stop('Join keys cannot be missing.')
      if(anyDuplicated(df[[col]])||anyDuplicated(other[[key]]))stop('Join requires unique keys in both datasets. Aggregate or deduplicate first.')
      otherColumns<-setdiff(names(other),key);if(length(intersect(otherColumns,names(df))))stop('Overlapping non-key columns: rename before joining.')
      tmp<-match(df[[col]],other[[key]]);joined<-other[tmp,otherColumns,drop=FALSE];row.names(joined)<-NULL
      df<-cbind(df,joined);label<-paste('Left join by',col,'=',key)
    }
  }
  else stop('Unknown transformation.')
  if(ncol(df)<1L||nrow(df)<1L)stop('Transformation produced an empty dataset.')
  if(anyDuplicated(names(df)))stop('Duplicate column names are not supported.')
  if(nrow(df)>250000L||ncol(df)>500L)stop('Transformed dataset exceeds safety limits (250,000 rows or 500 columns).')
  row.names(df)<-NULL
  list(data=df,report=list(status='ok',label=label,affected=if(op %in% c('rename','remove_column','duplicate_column','convert','calculate','conditional','pivot_wider','pivot_longer')) max(1L,abs(ncol(df)-cb)) else max(1L,abs(nrow(df)-before)),unit=if(op %in% c('rename','remove_column','duplicate_column','convert','calculate','conditional'))'columns' else 'rows',rows_before=before,rows_after=nrow(df),columns_before=cb,columns_after=ncol(df),changes=list(list(row=0L,before=paste(before,'rows x',cb,'columns'),after=paste(nrow(df),'rows x',ncol(df),'columns'))),sample=lapply(head(seq_len(nrow(df)),8),function(i) as.list(df[i,,drop=FALSE]))))
}
`%||%` <- function(x,y) if(is.null(x)||!length(x))y else x
api <- plumber::pr_post(api,'/excel/transform',function(req,res){
  tryCatch({
    if(length(req$body)>40*1024^2)stop('Transformation request too large.')
    payload<-jsonlite::fromJSON(rawToChar(req$body),simplifyVector=FALSE)
    if(!identical(payload$stage,'preview')&&!identical(payload$stage,'apply'))stop('Invalid stage.')
    if(!is.list(payload$options))stop('Invalid options.')
    bytes<-jsonlite::base64_dec(.tr_required(payload$workbook,'dataset'))
    if(length(bytes)>MAX_UPLOAD_SIZE)stop('Workbook exceeds upload limit.')
    df<-.analytics_read_workbook(list(body=bytes),as.character(payload$sheet %||% ''))
    other<-NULL
    if(!is.null(payload$otherWorkbook)) {
      secondary<-jsonlite::base64_dec(payload$otherWorkbook)
      if(length(secondary)>8*1024^2)stop('Second file exceeds 8 MB upload limit.')
      other<-.analytics_read_workbook(list(body=secondary),as.character(payload$otherSheet %||% ''))
    }
    result<-.tr_transform(df,payload$options,other)
    if(payload$stage=='preview')return(result$report)
    path<-tempfile(fileext='.xlsx');on.exit(unlink(path),add=TRUE)
    writexl::write_xlsx(setNames(list(result$data),as.character(payload$sheet)),path)
    size<-file.info(path)$size;if(is.na(size)||size>MAX_UPLOAD_SIZE)stop('Output exceeds upload limit.')
    check<-as.data.frame(.studio_read(path,sheet=as.character(payload$sheet),.name_repair='unique'),check.names=FALSE)
    .clean_verify(result$data,check)
    result$report$workbook<-jsonlite::base64_enc(readBin(path,'raw',n=as.integer(size)))
    result$report
  },error=function(e){res$status<-422L;list(status='error',error=conditionMessage(e))})
},parsers='octet',serializer=plumber::serializer_json(auto_unbox=TRUE,na='null',digits=15))
