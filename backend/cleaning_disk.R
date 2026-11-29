# V4: immutable DuckDB worksheets, R quality rules, exact column-wise scans.
# No sampling of findings; chart points are the existing visual-only sample.
.v4_num <- function(x) paste(format(x,scientific=FALSE,trim=TRUE),collapse=',')
.v4_col <- function(s,nm) {
  i <- match(nm,s$names); if(is.na(i)) stop('Select an existing variable.')
  .studio_guard(s,i)
  .studio_collect(s,i)
}
.v4_shape <- function(s) .studio_collect(s,limit=0L)
.v4_pair <- function(s,i,j) {
  # Compare R representations in bounded batches, retaining the original identical() rule.
  cols <- .studio_names(length(s$names))[c(i,j)]
  shape <- .v4_shape(s)
  if(!identical(shape[[i]],shape[[j]])) return(FALSE)
  n <- .studio_count(s); at <- 0
  while(at<n){
    end <- min(at+(if(at==0)128 else 50000),n)
    z <- DBI::dbGetQuery(s$con,paste0('SELECT ',paste(cols,collapse=','),' FROM ',s$table,' WHERE rowid >= ',.v4_num(at),' AND rowid < ',.v4_num(end),' ORDER BY rowid'))
    if(!identical(z[[1]],z[[2]])) return(FALSE)
    at <- end
  }
  TRUE
}
.v4_dup_index <- function(s) {
  # Group exact row values (including NULL); order groups by first source record.
  tbl <- paste0(s$table,'_dup_v4')
  if(!DBI::dbExistsTable(s$con,tbl)) {
    cols <- paste(.studio_names(length(s$names)),collapse=',')
    DBI::dbExecute(s$con,paste0('CREATE TABLE ',tbl,' AS SELECT row_number() OVER (ORDER BY first_row) AS gid, q.* FROM (SELECT ',cols,',count(*) AS n,min(rowid)+1 AS first_row,max(rowid)+1 AS last_row FROM ',s$table,' GROUP BY ',cols,' HAVING count(*) > 1) q ORDER BY first_row'))
  }
  tbl
}
.v4_dup_counts <- function(s) {
  tbl <- .v4_dup_index(s); total <- 0; extra <- 0
  .studio_scan(s,paste0('SELECT n FROM ',tbl),function(b){total <<- total+nrow(b);extra <<- extra+sum(b$n-1)})
  list(total=total,extra=extra)
}
.v4_dup_ids <- function(s,group) {
  g <- suppressWarnings(as.numeric(group));if(length(g)!=1L||!is.finite(g)||g<1||g!=floor(g))stop('Select a duplicate group.')
  tbl <- .v4_dup_index(s); cols <- .studio_names(length(s$names))
  join <- paste(paste0('a.',cols,' IS NOT DISTINCT FROM b.',cols),collapse=' AND ')
  z <- DBI::dbGetQuery(s$con,paste0('SELECT a.rowid+1 AS rid FROM ',s$table,' a JOIN ',tbl,' b ON ',join,' WHERE b.gid=',.v4_num(g),' ORDER BY a.rowid'))$rid
  if(!length(z))stop('Select a duplicate group.')
  as.integer(z)
}
.v4_scan <- function(s,id) {
  # Dataset references are immutable. Cache only small derived metadata, not rows.
  cache <- file.path(.studio_dir(id),paste0(s$table,'-clean-v5.rds'))
  cached <- .v5_read_cache(cache);if(!is.null(cached))return(cached)
  types <- c('missing','duplicates','outliers','redundancy','inconsistency','invalid','smart')
  counts <- setNames(numeric(length(types)),types); vars <- list(missing=list(),outliers=list(),inconsistency=list())
  rules <- list(); candidates <- list(); columns <- list(); rule_no <- 0L
  # A bounded prefix can disprove equality, never establish it. Check every
  # surviving pair over all rows using the original exact R comparator.
  prefix <- .studio_collect(s,limit=128L)
  for(i in seq_along(s$names)){
    nm <- s$names[i]; d <- .v4_col(s,nm); x <- d[[1]]
    q <- .studio_quality(d,collect_details=FALSE,check_duplicate_rows=FALSE)
    counts <- counts+unlist(q$counts)[types]
    for(k in names(vars))if(q$counts[[k]]>0)vars[[k]][[length(vars[[k]])+1L]] <- list(column=nm,count=q$counts[[k]],groups=if(k=='inconsistency')length(.ssv_text_groups(x)) else 0L)
    for(r in q$smart_rules){
      rule_no <- rule_no+1L
      if(r$flagged>0L)rules[[length(rules)+1L]] <- list(id=paste0('rule_',rule_no),column=nm,label=r$label,detail=paste(r$label,'—',r$reason),count=r$flagged)
    }
    cnd <- .clean_numeric_candidate(nm,x)
    if(!is.null(cnd)&&cnd$invalid>0L&&!any(vapply(rules,function(r)identical(r$column,nm)&&grepl('mixed number and text',r$label,fixed=TRUE),logical(1)))){
      candidates[[length(candidates)+1L]] <- list(id=paste0('numeric_text:',nm),column=nm,label='Invalid numeric text',detail='Non-numeric text in a predominantly numeric column',count=cnd$invalid)
      # Include the additional reviewable rule in the overview as well.
      counts[['smart']] <- counts[['smart']]+cnd$invalid
    }
    issue <- .ssv_columns(d); peer <- ''
    if(i>1L)for(j in seq_len(i-1L))if(identical(prefix[[i]],prefix[[j]]) && .v4_pair(s,i,j)){peer <- s$names[j];break}
    if(nzchar(peer)){
      counts[['redundancy']] <- counts[['redundancy']]+1
      if(length(issue)){issue[[1]]$kind <- paste(issue[[1]]$kind,'Duplicate column',sep=' / ');issue[[1]]$peer <- peer}
      else issue <- list(list(column=nm,kind='Duplicate column',peer=peer,nonmissing=sum(!.clean_missing(x))))
    }
    columns <- c(columns,issue)
    rm(d,x,q)
  }
  # The existing exact profile already has the extra-copy count. Build the
  # grouped index only if no profile exists or when a group is actually reviewed.
  dc <- .v5_duplicate_overview(s,id); counts[['duplicates']] <- dc$extra
  vars <- lapply(vars,function(z)z[order(vapply(z,function(r)-r$count,numeric(1)))])
  out <- list(counts=as.list(counts),variables=vars,rules=c(rules,candidates),columns=columns,duplicates=dc)
  .v5_save_cache(out,cache);out
}
# V5 progressive overview. Dataset revisions are immutable; caches are scoped
# by reference and worksheet, never shared across changed data.
.v5_save_cache <- function(value,path){
  tmp <- tempfile(pattern='clean-cache-',tmpdir=dirname(path))
  on.exit(unlink(tmp),add=TRUE)
  saveRDS(value,tmp)
  if(file.exists(path))unlink(path)
  if(!file.rename(tmp,path))stop('Unable to save cleaning cache.')
  invisible(value)
}
.v5_read_cache <- function(path){
  if(!file.exists(path))return(NULL)
  tryCatch(readRDS(path),error=function(e)NULL)
}
.v5_duplicate_counts <- function(s,id){
  path <- file.path(.studio_dir(id),paste0(s$table,'-dup-count-v5.rds'))
  x <- .v5_read_cache(path);if(!is.null(x))return(x)
  x <- .v4_dup_counts(s);.v5_save_cache(x,path);x
}
 .v5_duplicate_overview <- function(s,id){
  profile <- .v5_read_cache(file.path(.studio_dir(id),paste0(s$table,'-profile-v2.rds')))
  if(!is.null(profile) && length(profile$overview$duplicate_rows)==1L && is.finite(profile$overview$duplicate_rows))
    return(list(extra=profile$overview$duplicate_rows,total=NULL))
  .v5_duplicate_counts(s,id)
}
.v5_missing_count <- function(s,id){
  path <- file.path(.studio_dir(id),paste0(s$table,'-missing-v5.rds'))
  x <- .v5_read_cache(path);if(!is.null(x))return(x)
  profile <- .v5_read_cache(file.path(.studio_dir(id),paste0(s$table,'-profile-v2.rds')))
  total <- 0
  if(!is.null(profile) && identical(unname(vapply(profile$column_quality,function(q)q$column,character(1))),unname(s$names))){
    # Profiling counts NA, whereas cleaning also counts whitespace-only text.
    # Reuse NA counts; retrieve potential whitespace-only categories and check
    # using the original R trimws definition (space, tab, CR, LF).
    total <- sum(vapply(profile$column_quality,function(q)q$missing,numeric(1)))
    for(i in seq_along(s$names))if(profile$column_quality[[i]]$type=='categorical'){
      tbl <- .studio_frequency_table(s,i)
      z <- DBI::dbGetQuery(s$con,paste0("SELECT v,n FROM ",tbl," WHERE regexp_full_match(CAST(v AS VARCHAR), '[ \\t\\r\\n]*')"))
      total <- total+sum(as.numeric(z$n[!is.na(z$v)&!nzchar(trimws(as.character(z$v)))]))
    }
  }else{
    for(i in seq_along(s$names)){
      col <- .studio_names(length(s$names))[i]
      .studio_scan(s,paste0('SELECT ',col,' AS v FROM ',s$table),function(b){total <<- total+sum(is.na(b$v)|(!is.na(b$v)&!nzchar(trimws(as.character(b$v)))))})
    }
  }
  .v5_save_cache(total,path);total
}
.v5_summary <- function(id,sheet,stage='all'){
  if(!stage %in% c('missing','duplicates','all'))stop('Unknown cleaning scan stage.')
  s <- .studio_open(id,sheet);on.exit(.studio_close(s$con))
  # Complete results are returned immediately on repeat visits to this revision.
  path <- file.path(.studio_dir(id),paste0(s$table,'-clean-v5.rds'))
  q <- .v5_read_cache(path)
  if(!is.null(q))return(list(status='ok',rows=.studio_count(s),columns=length(s$names),counts=q$counts,complete=TRUE))
  counts <- switch(stage,missing=list(missing=.v5_missing_count(s,id)),duplicates=list(duplicates=.v5_duplicate_overview(s,id)$extra),all=.v4_scan(s,id)$counts)
  list(status='ok',rows=.studio_count(s),columns=length(s$names),counts=counts,complete=stage=='all')
}
.v4_summary <- function(id,sheet){
  s <- .studio_open(id,sheet);on.exit(.studio_close(s$con))
  q <- .v4_scan(s,id);list(status='ok',rows=.studio_count(s),columns=length(s$names),counts=q$counts)
}
.v4_ids <- function(s,id,kind,column='',group='',op='',value='',method='iqr',threshold=1.5,d=NULL){
  if(kind=='duplicates')return(.v4_dup_ids(s,group))
  if(is.null(d))d <- .v4_col(s,column)
  if(kind!='smart')return(.ssv_issue_ids(d,kind,column,group,op,value,method,threshold))
  rules <- .v4_scan(s,id)$rules
  r <- Filter(function(z)identical(z$id,group)&&identical(z$column,column),rules)
  if(!length(r))stop('Selected Smart Validation rule is no longer available.')
  x <- d[[1]]
  if(startsWith(group,'numeric_text:'))return(which(!.clean_missing(x)&!is.finite(suppressWarnings(as.numeric(trimws(as.character(x)))))))
  .studio_quality(d,target=list(type='smart',column=column,detail=r[[1]]$detail),collect_details=FALSE,check_duplicate_rows=FALSE)$matched_rows
}
.v4_values <- function(s,nm,ids){
  if(nm=='Row')return(ids)
  if(!length(ids))return(.v4_shape(s)[[nm]])
  if(length(ids)<=5000L){
    i <- match(nm,s$names);if(is.na(i))stop('Select an existing variable.')
    z <- DBI::dbGetQuery(s$con,paste0('SELECT rowid+1 AS rid,c',i,' AS v FROM ',s$table,' WHERE rowid IN (',.v4_num(ids-1),')'))
    return(z$v[match(ids,z$rid)])
  }
  .v4_col(s,nm)[[1]][ids]
}
.v4_filter <- function(s,ids,filters){
  for(nm in names(filters))if(length(filters[[nm]])&&length(ids)&&nm %in% c(s$names,'Row'))ids <- ids[.ssv_keys(.v4_values(s,nm,ids)) %in% filters[[nm]]]
  ids
}
.v4_page <- function(s,ids,p){
  n <- length(ids);pages <- max(1,ceiling(n/25));p <- min(p,pages)
  shown <- if(n)ids[seq.int((p-1)*25+1,min(p*25,n))] else integer()
  rows <- list()
  if(length(shown)){
    z <- DBI::dbGetQuery(s$con,paste0('SELECT rowid+1 AS rid,* FROM ',s$table,' WHERE rowid IN (',.v4_num(shown-1),') ORDER BY rowid'))
    z <- z[match(shown,z$rid),,drop=FALSE]
    rows <- lapply(seq_along(shown),function(i)list(row=shown[i],values=unname(lapply(z[-1],function(x).clean_show(x[i])))))
  }
  list(total=n,page=p,pages=pages,columns=as.list(s$names),rows=rows)
}
.v4_ui <- function(id,sheet,view,kind,column,group,page,rule_op,rule_value,method,threshold,focus,filter_value,column_filters,filter_column,filter_search){
  s <- .studio_open(id,sheet);on.exit(.studio_close(s$con))
  p <- suppressWarnings(as.integer(page));t <- suppressWarnings(as.numeric(threshold))
  if(is.na(p)||p<1L||!method %in% c('iqr','zscore')||!is.finite(t)||t<=0||t>20)stop('Invalid review settings.')
  shape <- .v4_shape(s)
  if(view=='variables'){
    if(kind=='custom')return(list(status='ok',columns=lapply(s$names,function(nm)list(column=nm,numeric=is.numeric(shape[[nm]])))))
    if(kind=='duplicates')return(c(list(status='ok'),.v5_duplicate_counts(s,id)))
    q <- .v4_scan(s,id)
    if(kind=='redundancy')return(list(status='ok',columns=q$columns))
    if(kind=='smart')return(list(status='ok',rules=q$rules))
    if(kind=='outliers'&&(method!='iqr'||t!=1.5)){
      items <- lapply(s$names,function(nm)list(column=nm,count=length(.ssv_outlier(.v4_col(s,nm)[[1]],method,t)$ids),groups=0L))
      items <- Filter(function(z)z$count>0,items);items <- items[order(vapply(items,function(z)-z$count,numeric(1)))]
      return(list(status='ok',variables=items))
    }
    return(list(status='ok',variables=q$variables[[kind]]))
  }
  if(view %in% c('groups','group_plans')){
    if(kind=='duplicates'){
      tbl <- .v4_dup_index(s);total <- as.numeric(DBI::dbGetQuery(s$con,paste0('SELECT count(*) AS n FROM ',tbl))$n[1])
      pages <- max(1,ceiling(total/20));p <- min(p,pages)
      if(view=='group_plans'&&total>20000)stop('Too many groups for a single preview. Review groups individually.')
      limit <- if(view=='groups')paste0(' LIMIT 20 OFFSET ',.v4_num((p-1)*20)) else ''
      z <- DBI::dbGetQuery(s$con,paste0('SELECT gid,n,first_row,last_row FROM ',tbl,' ORDER BY gid',limit))
      items <- lapply(seq_len(nrow(z)),function(i)list(id=z$gid[i],count=z$n[i],first_row=z$first_row[i],last_row=z$last_row[i]))
    }else if(kind=='inconsistency'){
      gs <- .ssv_text_groups(.v4_col(s,column)[[1]]);total <- length(gs);pages <- max(1,ceiling(total/20));p <- min(p,pages)
      if(view=='group_plans'&&total>20000)stop('Too many groups for a single preview. Review groups individually.')
      selected <- if(view=='group_plans')seq_along(gs) else if(total)seq.int((p-1)*20+1,min(p*20,total)) else integer()
      items <- lapply(selected,function(i)list(id=i,count=length(gs[[i]]$rows),variations=gs[[i]]$variations,standard=gs[[i]]$standard,first_row=gs[[i]]$rows[1]))
    }else stop('Choose a grouped issue category.')
    return(c(list(status='ok',total=total,groups=items),if(view=='groups')list(page=p,pages=pages) else list()))
  }
  filters <- .ssv_parse_filters(column_filters,shape)
  if(view=='filter_options'){
    if(kind=='redundancy'&&filter_column %in% c('Column','Issue','Matching column')){
      vals <- vapply(.v4_scan(s,id)$columns,function(z)switch(filter_column,Column=z$column,Issue=z$kind,`Matching column`=z$peer),character(1))
    }else{
      if(!filter_column %in% c(s$names,'Row'))stop('Choose a valid filter column.')
      ids <- if(kind=='redundancy')seq_len(.studio_count(s)) else .v4_ids(s,id,kind,column,group,rule_op,rule_value,method,t)
      filters[[filter_column]] <- NULL;ids <- .v4_filter(s,ids,filters);vals <- .v4_values(s,filter_column,ids)
    }
    freq <- sort(table(.ssv_keys(vals)),decreasing=TRUE)
    if(nzchar(filter_search))freq <- freq[grepl(filter_search,ifelse(names(freq)=='__MISSING__','(Missing)',substring(names(freq),3L)),fixed=TRUE,ignore.case=TRUE)]
    total <- length(freq);freq <- head(freq,100L)
    options <- lapply(seq_along(freq),function(i)list(key=names(freq)[i],label=if(names(freq)[i]=='__MISSING__')'(Missing)' else substring(names(freq)[i],3L),count=as.integer(freq[i])))
    return(list(status='ok',options=options,truncated=total>100L))
  }
  if(view=='records'){
    if(kind=='redundancy'){
      i <- match(column,s$names);j <- match(group,s$names)
      if(is.na(i)|| (nzchar(group)&&(is.na(j)||!.v4_pair(s,i,j))))stop('These columns are not identical across the entire worksheet.')
      z <- .v4_page(s,.v4_filter(s,seq_len(.studio_count(s)),filters),p);z$pair <- list(left=column,right=group,exact=nzchar(group));return(c(list(status='ok'),z))
    }
    d <- if(kind=='duplicates')NULL else .v4_col(s,column)
    ids <- .v4_ids(s,id,kind,column,group,rule_op,rule_value,method,t,d)
    if(kind=='smart'){
      keys <- .ssv_keys(d[[1]][ids]);freq <- table(keys)
      # Bound the optional value-selector payload, not the set of reviewable rows.
      option_freq <- head(sort(freq,decreasing=TRUE),100L)
      options <- lapply(names(option_freq),function(k)list(key=k,label=if(k=='__MISSING__')'Missing / NA' else substring(k,3L),count=as.integer(option_freq[[k]])))
      if(!identical(filter_value,'__ALL__'))ids <- ids[keys==filter_value]
    }
    ids <- .v4_filter(s,ids,filters);focusRow <- suppressWarnings(as.integer(focus))
    if(length(focusRow)==1L&&!is.na(focusRow)&&focusRow %in% ids)p <- ceiling(match(focusRow,ids)/25)
    z <- .v4_page(s,ids,p)
    if(kind=='smart')z$value_options <- options
    if(kind=='outliers'){z$plot <- .ssv_outlier(d[[1]],method,t);z$plot$totalFlagged <- length(z$plot$ids);z$plot$ids <- NULL}
    if(kind %in% c('missing','smart','outliers'))z$stats <- .ssv_stats(d,column,kind,group,method,t)
    if(kind=='inconsistency')z$standard <- .ssv_text_groups(d[[1]])[[as.integer(group)]]$standard
    return(c(list(status='ok'),z))
  }
  if(view=='chart'){
    d <- .v4_col(s,column);x <- d[[1]]
    if(!is.numeric(x)||inherits(x,c('Date','POSIXt')))stop('Choose a numeric variable.')
    good <- which(is.finite(x));v <- x[good];k <- suppressWarnings(as.integer(filter_value))
    if(length(k)!=1L||is.na(k)||!k %in% c(6L,8L,12L,16L,20L))stop('Invalid histogram bin count.')
    o <- .ssv_outlier(x,method,t)
    if(!length(good))return(list(status='ok',total_valid=0L,bins=list(),plot=o,record=NULL))
    a <- min(v);b <- max(v);edges <- if(a==b)c(a,b) else unique(seq(a,b,length.out=k+1L));k <- length(edges)-1L
    ix <- if(a==b)rep.int(1L,length(v)) else findInterval(v,edges,rightmost.closed=TRUE,all.inside=TRUE)
    flag <- good %in% o$ids;totals <- tabulate(ix,nbins=k);flagged <- tabulate(ix[flag],nbins=k)
    bins <- lapply(seq_len(k),function(j)list(index=j,lower=edges[j],upper=edges[j+1L],count=totals[j],flagged=flagged[j]))
    regular <- v[!flag];o$whiskerLow <- if(length(regular))min(regular) else a;o$whiskerHigh <- if(length(regular))max(regular) else b
    o$min <- a;o$max <- b;o$totalRows <- length(x);o$totalValid <- length(good);o$totalFlagged <- length(o$ids);o$ids <- NULL
    chosen <- suppressWarnings(as.integer(group));row <- suppressWarnings(as.integer(focus));ids <- integer()
    if(length(chosen)==1L&&!is.na(chosen)&&chosen>=1L&&chosen<=k)ids <- good[ix==chosen]
    if(length(row)==1L&&!is.na(row)&&row %in% good)ids <- row
    details <- .v4_page(s,ids,p);details$rows <- lapply(details$rows,function(r){r$flagged <- r$row %in% good[flag];r})
    return(list(status='ok',total_valid=length(good),bins=bins,plot=o,record=details))
  }
  stop('Unknown review view.')
}

# Persist R's approved column values or selected row deletions as a new immutable
# DuckDB revision, without materialising the other columns in R.
.v4_revision <- function(s,sheet,keep=seq_along(s$names),remove=integer(),column=NULL,values=NULL){
  id <- .studio_new(); success <- FALSE; attached <- FALSE
  on.exit({if(attached)try(DBI::dbExecute(s$con,'DETACH v4revision'),silent=TRUE);if(!success)unlink(.studio_dir(id),recursive=TRUE)},add=TRUE)
  n <- .studio_count(s); orig <- .studio_names(length(s$names));dest <- .studio_names(length(keep))
  if(length(remove)){
    DBI::dbWriteTable(s$con,'v4_removed',data.frame(rid=as.numeric(remove)-1),temporary=TRUE,overwrite=TRUE)
    on.exit(DBI::dbExecute(s$con,'DROP TABLE IF EXISTS v4_removed'),add=TRUE)
  }
  if(!is.null(column)){
    if(length(values)!=n)stop('Replacement column has an invalid length.')
    DBI::dbWriteTable(s$con,'v4_values',data.frame(rid=seq_len(n)-1,value=values),temporary=TRUE,overwrite=TRUE)
    on.exit(DBI::dbExecute(s$con,'DROP TABLE IF EXISTS v4_values'),add=TRUE)
  }
  path <- file.path(.studio_dir(id),'dataset.duckdb')
  DBI::dbExecute(s$con,paste0('ATTACH ',.studio_q(s$con,path),' AS v4revision'));attached <- TRUE
  projection <- paste(vapply(seq_along(keep),function(i){k <- keep[i];src <- if(!is.null(column)&&k==column)'v.value' else paste0('a.',orig[k]);paste0(src,' AS ',dest[i])},character(1)),collapse=',')
  joins <- if(!is.null(column))' JOIN v4_values v ON a.rowid=v.rid' else ''
  if(length(remove))joins <- paste0(joins,' ANTI JOIN v4_removed d ON a.rowid=d.rid')
  DBI::dbExecute(s$con,paste0('CREATE TABLE v4revision.main.sheet_1 AS SELECT ',projection,' FROM ',s$table,' a',joins,' ORDER BY a.rowid'))
  nn <- DBI::dbGetQuery(s$con,'SELECT count(*) AS n FROM v4revision.main.sheet_1')$n[1]
  if(nn!=n-length(remove))stop('Revision row count differs from the approved result.')
  if(!is.null(column)){
    col <- dest[match(column,keep)];at <- 0
    while(at<n){
      end <- min(n,at+50000);b <- DBI::dbGetQuery(s$con,paste0('SELECT ',col,' AS v FROM v4revision.main.sheet_1 WHERE rowid >= ',.v4_num(at),' AND rowid < ',.v4_num(end),' ORDER BY rowid'))$v
      a <- values[seq.int(at+1,end)]
      if(!identical(is.na(a),is.na(b)))stop('Revision changed missing values.')
      good <- !is.na(a)
      if(any(good)){
        a <- a[good];b <- b[good]
        if(inherits(a,c('Date','POSIXt')))ok <- inherits(b,c('Date','POSIXt'))&&isTRUE(all.equal(as.numeric(as.POSIXct(a,tz='UTC')),as.numeric(as.POSIXct(b,tz='UTC')),tolerance=0))
        else if(is.numeric(a))ok <- is.numeric(b)&&isTRUE(all.equal(as.numeric(a),as.numeric(b),tolerance=0))
        else ok <- identical(a,b)
        if(!ok)stop('Revision changed replacement values or their types. No changes applied.')
      }
      at <- end
    }
  }
  DBI::dbExecute(s$con,'DETACH v4revision');attached <- FALSE
  .studio_save_meta(id,list(ready=TRUE,sheets=sheet,tables=setNames(list(list(table='sheet_1',names=s$names[keep])),sheet),ext='.ref'))
  success <- TRUE;jsonlite::base64_enc(.studio_marker(id))
}
.v4_apply <- function(id,sheet,action,column,replacement,stage,row,source_value){
  s <- .studio_open(id,sheet);on.exit(.studio_close(s$con));sheet <- s$sheet
  n <- .studio_count(s);k <- length(s$names);if(!n)stop('The dataset has no records to clean.')
  remove <- integer(); keep <- seq_len(k); idx <- NULL;values <- NULL
  obj <- if(action %in% c('issue_cells','duplicate_group','issue_columns','issue_groups_all'))jsonlite::fromJSON(source_value,simplifyVector=FALSE) else NULL
  # Preserve the original full-frame fallback for legacy global quality-scope operations.
  if(action %in% c('remove_affected','mark_affected_missing'))return(NULL)
  if(action %in% c('drop_column','issue_columns')){
    drop <- if(action=='drop_column')column else unique(unlist(obj$columns,use.names=FALSE))
    if(!length(drop)||any(!drop %in% s$names)||length(drop)>=k)stop('Choose a valid selection; at least one column must remain.')
    keep <- which(!s$names %in% drop)
    report <- list(status='ok',label=if(action=='drop_column')paste('Remove column',column) else 'Remove selected columns',affected=length(drop),unit='columns',rows_before=n,rows_after=n,columns_before=k,columns_after=length(keep),changes=lapply(head(drop,20),function(nm)list(row=0L,before=nm,after='Remove column')),preview_limit=20L)
  } else if(action %in% c('duplicate_first','duplicate_last','duplicate_group','remove_record','remove_rows','missing_remove')||(action=='issue_groups_all'&&identical(obj$kind,'duplicates'))){
    if(action %in% c('duplicate_first','duplicate_last','issue_groups_all')){
      tbl <- .v4_dup_index(s);cols <- .studio_names(k);join <- paste(paste0('a.',cols,' IS NOT DISTINCT FROM b.',cols),collapse=' AND ')
      if(action %in% c('duplicate_first','duplicate_last')){
        retain <- if(action=='duplicate_first')'first_row' else 'last_row'
        remove <- as.integer(DBI::dbGetQuery(s$con,paste0('SELECT a.rowid+1 AS rid FROM ',s$table,' a JOIN ',tbl,' b ON ',join,' WHERE a.rowid+1 <> b.',retain,' ORDER BY a.rowid'))$rid)
        label <- if(action=='duplicate_first')'Remove duplicates; keep first' else 'Remove duplicates; keep last'
      }else{
        choices <- if(is.null(obj$choices))list() else obj$choices
        if(!is.list(choices))stop('Invalid group treatment choices.')
        groups <- DBI::dbGetQuery(s$con,paste0('SELECT gid,n FROM ',tbl,' ORDER BY gid'))
        if(!nrow(groups))stop('No duplicate groups remain.')
        if(length(choices)>nrow(groups)||any(!names(choices)%in%as.character(groups$gid)))stop('Invalid duplicate group selections.')
        method <- vapply(groups$gid,function(g){choice <- choices[[as.character(g)]];if(is.null(choice))'first' else as.character(choice$method)},character(1))
        if(any(!method %in% c('first','last','keep')))stop('Choose Keep First, Keep Last, or Keep All for each group.')
        DBI::dbWriteTable(s$con,'v4_choices',data.frame(gid=groups$gid,method=method),temporary=TRUE,overwrite=TRUE)
        remove <- as.integer(DBI::dbGetQuery(s$con,paste0('SELECT a.rowid+1 AS rid FROM ',s$table,' a JOIN ',tbl,' b ON ',join,' JOIN v4_choices c ON b.gid=c.gid WHERE (c.method=\'first\' AND a.rowid+1<>b.first_row) OR (c.method=\'last\' AND a.rowid+1<>b.last_row) ORDER BY b.gid,a.rowid'))$rid)
        label <- 'Review and resolve all duplicate groups'
      }
    }else if(action=='duplicate_group'){
      ids <- .v4_dup_ids(s,as.character(obj$group));mode <- if(is.null(obj$keep_mode))'manual' else as.character(obj$keep_mode)
      retain <- if(mode=='first')ids[1] else if(mode=='last')tail(ids,1) else suppressWarnings(as.integer(obj$keep))
      if(length(retain)!=1L||is.na(retain)||!retain %in% ids)stop('Choose one record from this duplicate group to keep.')
      remove <- setdiff(ids,retain);label <- paste('Remove extra duplicates in group',obj$group)
    }else if(action=='missing_remove'){
      remove <- which(.clean_missing(.v4_col(s,column)[[1]]));label <- paste('Missing values in',column)
    }else{
      remove <- if(action=='remove_rows').clean_rows(row,n) else .clean_row(row,n);label <- 'Remove selected records'
    }
    if(length(remove)>=n)stop('Cannot remove every record. Choose a smaller selection.')
    shown <- head(remove,20); old <- .v4_page(s,shown,1)$rows
    changes <- lapply(seq_along(shown),function(i){
      before <- if(action=='missing_remove')'Missing' else paste(paste0(head(s$names,3L),': ',unlist(head(old[[i]]$values,3L))),collapse=' | ')
      list(row=shown[i],before=before,after='Remove row')
    })
    report <- list(status='ok',label=label,affected=length(remove),unit='rows',rows_before=n,rows_after=n-length(remove),columns_before=k,columns_after=k,changes=changes,preview_limit=20L)
  }else{
    idx <- match(column,s$names);if(is.na(idx))stop('Select an existing variable.')
    d <- .v4_col(s,column)
    if(action=='issue_cells'){
      kind <- as.character(obj$kind);group <- if(is.null(obj$group))'' else as.character(obj$group)
      op <- if(is.null(obj$rule_op))'' else as.character(obj$rule_op);val <- if(is.null(obj$rule_value))'' else as.character(obj$rule_value)
      ids <- .v4_ids(s,id,kind,column,group,op,val,d=d)
      if(kind=='smart'&&!is.null(obj$value_filter)&&!identical(obj$value_filter,'__ALL__'))ids <- ids[.ssv_keys(d[[1]][ids])==as.character(obj$value_filter)]
      if(!is.null(obj$column_filters))ids <- .v4_filter(s,ids,.ssv_parse_filters(obj$column_filters,.v4_shape(s)))
      plan <- .ssv_issue_plan(d,action,column,replacement,row,source_value,ids_override=ids)
    }else plan <- .clean_plan(d,action,column,replacement,row,source_value)
    if(nrow(plan$data)!=n||ncol(plan$data)!=1L)stop('Invalid column revision. No changes applied.')
    report <- plan$report;report$columns_before <- k;report$columns_after <- k
    values <- plan$data[[1]]
  }
  if(stage=='preview')return(report)
  if(!report$affected)stop('No records need this treatment.')
  report$workbook <- .v4_revision(s,sheet,keep,remove,idx,values);report
}
