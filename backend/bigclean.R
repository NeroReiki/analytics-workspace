# Phase 2: bounded SQL operations on the imported working copy.
.bd_clean_plan <- function(con,s,action,column,value) {
  if(length(action)!=1L || !(action %in% c('missing','fill','trim','duplicates','outliers','uppercase','lowercase'))) stop('Unknown cleaning action.')
  rid <- .bd_ident(con,s$internal)
  if(action=='duplicates') {
    keys <- paste(vapply(s$columns$name,function(n) .bd_ident(con,n),character(1)),collapse=',')
    pred <- paste0(rid,' IN (SELECT ',rid,' FROM (SELECT ',rid,', row_number() OVER (PARTITION BY ',keys,' ORDER BY ',rid,') AS ss_rank FROM dataset) AS ranked WHERE ss_rank>1)')
    return(list(pred=pred,sql=paste0('DELETE FROM dataset WHERE ',pred),note='Exact duplicate rows beyond the first imported record. All source columns are compared.'))
  }
  if(length(column)!=1L || !(column %in% s$columns$name)) stop('Select an existing column.')
  q <- .bd_ident(con,column); type <- s$columns$type[match(column,s$columns$name)]
  if(action=='outliers') {
    if(!grepl('^(U?(TINY|SMALL|BIG|HUGE)?INT(EGER)?|FLOAT|DOUBLE|REAL|DECIMAL|NUMERIC|BIGNUM)($|\\()',type,ignore.case=TRUE)) stop('IQR requires a numeric column.')
    x <- paste0('TRY_CAST(',q,' AS DOUBLE)')
    # Approximate quartiles use bounded aggregate state; count is exact for these fences.
    a <- DBI::dbGetQuery(con,paste0('SELECT approx_quantile(',x,',0.25) AS q1, approx_quantile(',x,',0.75) AS q3 FROM dataset WHERE isfinite(',x,')'))
    if(!is.finite(a$q1)||!is.finite(a$q3)) stop('No finite numeric values.')
    iqr <- a$q3-a$q1; low <- a$q1-1.5*iqr; high <- a$q3+1.5*iqr
    if(!is.finite(low)||!is.finite(high)) stop('Fences exceed numeric range.')
    pred <- paste0('isfinite(',x,') AND (',x,' < ',sprintf('%.17g',low),' OR ',x,' > ',sprintf('%.17g',high),')')
    return(list(pred=pred,sql=NULL,note='Review only. Quartiles are approximate; count is exact relative to these fences. Outliers are not necessarily errors.',q1=a$q1,q3=a$q3,iqr=iqr,lower=low,upper=high))
  }
  if(action=='missing') return(list(pred=paste0(q,' IS NULL'),sql=paste0('DELETE FROM dataset WHERE ',q,' IS NULL'),note='Remove records with SQL NULL in the selected column.'))
  if(action %in% c('trim','uppercase','lowercase')) {
    if(type!='VARCHAR') stop('This transformation requires a text column.')
    fn <- switch(action,trim='trim',uppercase='upper',lowercase='lower')
    expr <- paste0(fn,'(',q,')')
    pred <- paste0(q,' IS NOT NULL AND ',q,' <> ',expr)
    return(list(pred=pred,sql=paste0('UPDATE dataset SET ',q,'=',expr,' WHERE ',pred),note=switch(action,trim='Remove leading and trailing spaces.',uppercase='Convert text to uppercase.',lowercase='Convert text to lowercase.')))
  }
  if(length(value)!=1L || nchar(value)>500L) stop('Replacement must be at most 500 characters.')
  if(action=='fill') {
    # Obtain type from trusted database schema; reject invalid or NULL casts before writing.
    literal <- .bd_quote(con,value)
    valid <- DBI::dbGetQuery(con,paste0('SELECT TRY_CAST(',literal,' AS ',type,') IS NOT NULL AS valid'))$valid
    if(!isTRUE(valid)) stop('Replacement cannot be converted to the detected column type.')
    pred <- paste0(q,' IS NULL')
    return(list(pred=pred,sql=paste0('UPDATE dataset SET ',q,'=CAST(',literal,' AS ',type,') WHERE ',pred),note='Fill SQL NULL with the supplied constant. Other records are unchanged.'))
  }
  stop('Unknown cleaning action.')
}
.bd_clean_preview <- function(con,s,plan) {
  count <- .bd_num(DBI::dbGetQuery(con,paste0('SELECT count(*)::DOUBLE FROM dataset WHERE ',plan$pred)))
  fields <- vapply(s$columns$name,function(n){q <- .bd_ident(con,n);paste0('left(CAST(',q,' AS VARCHAR),500) AS ',q)},character(1))
  examples <- DBI::dbGetQuery(con,paste0('SELECT ',paste(fields,collapse=','),' FROM dataset WHERE ',plan$pred,' ORDER BY ',.bd_ident(con,s$internal),' LIMIT 10'))
  list(status='ok',affected=count,examples=examples,note=plan$note,can_apply=!is.null(plan$sql),q1=plan$q1,q3=plan$q3,iqr=plan$iqr,lower=plan$lower,upper=plan$upper)
}
api <- plumber::pr_post(api,'/big/clean/preview',function(res,id='',action='',column='',value='') .bd_wrap(res,function(){
  s <- .bd_get(id,TRUE); con <- .bd_connect(s); on.exit(.bd_disconnect(con),add=TRUE)
  plan <- .bd_clean_plan(con,s,action,column,value)
  result <- .bd_clean_preview(con,s,plan)
  token <- basename(tempfile('preview_'))
  s$pending <- list(token=token,action=action,column=column,value=value,affected=result$affected)
  .bd_save(s); result$token <- token; result
}),serializer=.bd_serializer)
api <- plumber::pr_post(api,'/big/clean/apply',function(res,id='',token='') .bd_wrap(res,function(){
  s <- .bd_get(id,TRUE); p <- s$pending
  if(is.null(p)||!identical(p$token,token)) stop('Preview this treatment again before applying.')
  con <- .bd_connect(s); on.exit(.bd_disconnect(con),add=TRUE)
  plan <- .bd_clean_plan(con,s,p$action,p$column,p$value)
  if(is.null(plan$sql)) stop('This issue is review-only.')
  if(p$affected<1) stop('No records affected.')
  newrows <- DBI::dbWithTransaction(con,{
    DBI::dbExecute(con,plan$sql)
    .bd_num(DBI::dbGetQuery(con,'SELECT count(*)::DOUBLE FROM dataset'))
  })
  s$history <- c(s$history,list(list(action=p$action,column=p$column,affected=p$affected,rows_before=s$rows,rows_after=newrows,at=format(Sys.time(),'%Y-%m-%d %H:%M:%S'))))
  s$rows <- newrows; s$revision <- .bd_revision(s)+1; s$profile <- NULL; s$descriptive <- NULL; s$r_gate <- NULL; s$pending <- NULL; .bd_save(s)
  result <- .bd_schema(s); result$affected <- p$affected; result
}),serializer=.bd_serializer)
api <- plumber::pr_post(api,'/big/export',function(res,id='',format='csv') .bd_wrap(res,function(){
  s <- .bd_get(id,TRUE)
  if(!format %in% c('csv','parquet')) stop('Choose CSV or Parquet.')
  outdir <- file.path(dirname(backend_dir),'Output','bigdata'); dir.create(outdir,recursive=TRUE,showWarnings=FALSE)
  if(!dir.exists(outdir)) stop('Cannot create output directory.')
  path <- tempfile('cleaned_',tmpdir=normalizePath(outdir,winslash='/'),fileext=paste0('.',format))
  con <- .bd_connect(s); on.exit(.bd_disconnect(con),add=TRUE)
  fields <- paste(vapply(s$columns$name,function(n).bd_ident(con,n),character(1)),collapse=',')
  sql <- paste0('COPY (SELECT ',fields,' FROM dataset ORDER BY ',.bd_ident(con,s$internal),') TO ',.bd_quote(con,path),if(format=='csv') ' (FORMAT CSV, HEADER true)' else ' (FORMAT PARQUET, COMPRESSION ZSTD)')
  tryCatch(DBI::dbExecute(con,sql),error=function(e){unlink(path);stop(e)})
  list(status='ok',path=normalizePath(path,winslash='/'),bytes=file.info(path)$size,rows=s$rows)
}),serializer=.bd_serializer)
