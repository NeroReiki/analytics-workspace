# Unified workspace: full-data SQL summaries and a guarded reference bridge to existing R methods.
.bd_revision <- function(s) if(is.null(s$revision)) 0 else s$revision
.bd_numeric <- function(type) grepl('^(U?(TINY|SMALL|BIG|HUGE)?INT(EGER)?|FLOAT|DOUBLE|REAL|DECIMAL|NUMERIC|BIGNUM)($|\\()',type,ignore.case=TRUE)
.bd_r_type <- function(type) if(.bd_numeric(type)) 'numeric' else if(type=='BOOLEAN') 'logical' else if(type=='DATE') 'date' else if(grepl('^TIMESTAMP',type)) 'datetime' else 'character'
.bd_ref <- function(s) paste0('STATSTUDIO_DB_V1:',s$id,':',.bd_revision(s))
.bd_ref_pattern <- '^STATSTUDIO_DB_V1:bd_[a-zA-Z0-9_]+:[0-9]+$'
.bd_ref_session <- function(ref) {
  if(length(ref)!=1L||!grepl(.bd_ref_pattern,ref)) stop('Invalid dataset reference.')
  parts <- strsplit(ref,':',fixed=TRUE)[[1L]]
  s <- .bd_get(parts[2L],TRUE)
  if(!identical(ref,.bd_ref(s))) stop('The dataset has changed. Reopen the analysis.')
  s
}
# These are conservative application safeguards, not guarantees of RAM usage.
.bd_r_gate <- function(s,con) {
  if(s$rows<1) return(list(eligible=FALSE,reason='No records remain.'))
  if(s$rows>100000 || s$rows*nrow(s$columns)>2000000) return(list(eligible=FALSE,reason='Advanced R methods currently require at most 100,000 records and 2 million cells. No rows have been sampled. Use the full-data SQL analysis below.'))
  fields <- vapply(seq_len(nrow(s$columns)),function(i){
    q <- .bd_ident(con,s$columns$name[i]); type <- s$columns$type[i]
    if(.bd_r_type(type)=='character') paste0('coalesce(sum(octet_length(encode(CAST(',q,' AS VARCHAR))))::DOUBLE,0)') else '0'
  },character(1))
  fields <- fields[fields!='0']
  nbytes <- if(length(fields)) .bd_num(DBI::dbGetQuery(con,paste0('SELECT ',paste(fields,collapse='+'),' FROM dataset'))) else 0
  if(!is.finite(nbytes)||nbytes>16*1024^2) return(list(eligible=FALSE,reason='Text payload exceeds the 16 MiB R-bridge budget. Full-data SQL remains available.'))
  # Avoid silently rounding very large integer identifiers in R double precision.
  for(i in which(grepl('INT|BIGNUM',s$columns$type,ignore.case=TRUE)&vapply(s$columns$type,.bd_numeric,logical(1)))) {
    q <- .bd_ident(con,s$columns$name[i]); too_large <- DBI::dbGetQuery(con,paste0('SELECT EXISTS(SELECT 1 FROM dataset WHERE TRY_CAST(',q,' AS DOUBLE) >= 9007199254740992 OR TRY_CAST(',q,' AS DOUBLE) <= -9007199254740992) AS bad'))$bad
    if(isTRUE(too_large)) return(list(eligible=FALSE,reason='An integer exceeds the safe R double precision range. Keep this dataset in SQL or import identifier columns as text.'))
  }
  list(eligible=TRUE,reason='All records are used; no sampling. Numeric measures use R double precision.')
}
.bd_read_ref <- function(ref,sheet) {
  s <- .bd_ref_session(ref)
  if(!identical(as.character(sheet),'Data')) stop('Worksheet not found.')
  if(!isTRUE(s$r_gate$eligible)) stop('Check R analysis eligibility in the workspace first.')
  con <- .bd_connect(s); on.exit(.bd_disconnect(con),add=TRUE)
  fields <- vapply(seq_len(nrow(s$columns)),function(i){
    q <- .bd_ident(con,s$columns$name[i]); type <- .bd_r_type(s$columns$type[i])
    cast <- switch(type,numeric='DOUBLE',logical='BOOLEAN',date='DATE',datetime=if(grepl('WITH TIME ZONE|TIMESTAMPTZ',s$columns$type[i])) 'TIMESTAMPTZ' else 'TIMESTAMP',character='VARCHAR')
    paste0('CAST(',q,' AS ',cast,') AS ',q)
  },character(1))
  DBI::dbGetQuery(con,paste0('SELECT ',paste(fields,collapse=','),' FROM dataset ORDER BY ',.bd_ident(con,s$internal)))
}
api <- plumber::pr_get(api,'/big/r-access',function(res,id='') .bd_wrap(res,function(){
  s <- .bd_get(id,TRUE)
  if(is.null(s$r_gate)) {
    con <- .bd_connect(s); on.exit(.bd_disconnect(con),add=TRUE)
    s$r_gate <- .bd_r_gate(s,con); .bd_save(s)
  }
  list(status='ok',eligible=s$r_gate$eligible,reason=s$r_gate$reason,reference=if(isTRUE(s$r_gate$eligible)) .bd_ref(s) else NULL,
       columns=data.frame(name=s$columns$name,type=vapply(s$columns$type,.bd_r_type,character(1))))
}),serializer=.bd_serializer)
api <- plumber::pr_get(api,'/big/descriptive',function(res,id='') .bd_wrap(res,function(){
  s <- .bd_get(id,TRUE); con <- .bd_connect(s); on.exit(.bd_disconnect(con),add=TRUE)
  if(!is.null(s$descriptive)) return(s$descriptive)
  vals <- lapply(which(vapply(s$columns$type,.bd_numeric,logical(1))),function(i){
    q <- .bd_ident(con,s$columns$name[i]); x <- paste0('CASE WHEN isfinite(TRY_CAST(',q,' AS DOUBLE)) THEN TRY_CAST(',q,' AS DOUBLE) END')
    r <- DBI::dbGetQuery(con,paste0('SELECT count(x)::DOUBLE AS valid, (count(*)-count(x))::DOUBLE AS excluded, (count(*) FILTER (WHERE x=0))::DOUBLE AS zeros, avg(x) AS mean, stddev_samp(x) AS sd, min(x) AS minimum, max(x) AS maximum, approx_quantile(x,0.25) AS q1, approx_quantile(x,0.5) AS median, approx_quantile(x,0.75) AS q3 FROM (SELECT ',x,' AS x FROM dataset)'))
    r$column <- s$columns$name[i]; r
  })
  result <- list(status='ok',values=if(length(vals)) do.call(rbind,vals) else list());s$descriptive <- result;.bd_save(s);result
}),serializer=.bd_serializer)
api <- plumber::pr_get(api,'/big/pearson',function(res,id='',x='',y='') .bd_wrap(res,function(){
  s <- .bd_get(id,TRUE); numeric <- s$columns$name[vapply(s$columns$type,.bd_numeric,logical(1))]
  if(!x %in% numeric || !y %in% numeric || identical(x,y)) stop('Select two different numeric columns.')
  con <- .bd_connect(s);on.exit(.bd_disconnect(con),add=TRUE)
  v <- DBI::dbGetQuery(con,paste0('SELECT count(*)::DOUBLE AS n, CASE WHEN count(*)>=3 AND stddev_samp(a)>0 AND stddev_samp(b)>0 THEN corr(a,b) END AS r FROM (SELECT TRY_CAST(', .bd_ident(con,x),' AS DOUBLE) AS a, TRY_CAST(', .bd_ident(con,y),' AS DOUBLE) AS b FROM dataset) WHERE isfinite(a) AND isfinite(b)'))
  list(status='ok',n=v$n,r=if(is.finite(v$r)) v$r else NULL)
}),serializer=.bd_serializer)
