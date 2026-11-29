# Persistent local storage. DuckDB is responsible for ingestion, storage,
# indexed retrieval, pagination and export; statistical routines remain in R.
.studio_root <- normalizePath(file.path(backend_dir, '..', 'Data', 'statstudio'), winslash='/', mustWork=FALSE)
dir.create(.studio_root, recursive=TRUE, showWarnings=FALSE)
.studio_prefix <- 'STATSTUDIO_REF_V1:'
.studio_limit <- 50 * 1024^3
.studio_chunk <- 8 * 1024^2
.studio_memory <- suppressWarnings(as.numeric(Sys.getenv('STATSTUDIO_R_MEMORY_MB','512'))) * 1024^2
if (!is.finite(.studio_memory) || .studio_memory < 64*1024^2) stop('STATSTUDIO_R_MEMORY_MB must be at least 64.')
.studio_id <- function() paste0(sample(c(letters[1:6],0:9),32,replace=TRUE),collapse='')
.studio_dir <- function(id) {
  if(length(id)!=1L || is.na(id) || !grepl('^[a-f0-9]{32}$',id)) stop('Invalid dataset reference.')
  file.path(.studio_root,id)
}
.studio_ref <- function(bytes) {
  if(!is.raw(bytes) || length(bytes)!=nchar(.studio_prefix)+32L) return(NULL)
  s <- tryCatch(rawToChar(bytes),error=function(e) '')
  if(!startsWith(s,.studio_prefix)) return(NULL)
  id <- substring(s,nchar(.studio_prefix)+1L)
  .studio_dir(id); id
}
.studio_marker <- function(id) charToRaw(paste0(.studio_prefix,id))
.studio_path_id <- function(path) if(endsWith(path,'.ref')) .studio_ref(readBin(path,'raw',n=100L)) else NULL
.studio_meta <- function(id) {
  path <- file.path(.studio_dir(id),'meta.rds')
  if(!file.exists(path)) stop('Dataset reference is unavailable; reimport the original file.')
  readRDS(path)
}
.studio_save_meta <- function(id,m) {
  p <- file.path(.studio_dir(id),'meta.rds'); tmp <- paste0(p,'.tmp')
  saveRDS(m,tmp); if(file.exists(p)) unlink(p)
  if(!file.rename(tmp,p)) stop('Could not save dataset metadata.')
}
.studio_new <- function() {
  repeat { id <- .studio_id(); p <- .studio_dir(id); if(!file.exists(p) && dir.create(p)) return(id) }
}
.studio_conn <- function(id) {
  p <- .studio_dir(id); dir.create(file.path(p,'spill'),showWarnings=FALSE)
  DBI::dbConnect(duckdb::duckdb(),dbdir=file.path(p,'dataset.duckdb'),bigint='numeric',config=list(memory_limit=Sys.getenv('STATSTUDIO_DUCKDB_MEMORY','512MB'),temp_directory=file.path(p,'spill'),preserve_insertion_order='true'))
}
.studio_close <- function(con) DBI::dbDisconnect(con,shutdown=TRUE)
.studio_q <- function(con,x) as.character(DBI::dbQuoteString(con,x))
.studio_ident <- function(con,x) as.character(DBI::dbQuoteIdentifier(con,x))
.studio_names <- function(n) paste0('c',seq_len(n))
.studio_assert_frame <- function(df) {
  if(!ncol(df)) stop('Dataset has no columns.')
  if(anyDuplicated(names(df))) stop('Dataset column names are not unique.')
  if(any(vapply(df,is.list,logical(1)))) stop('Nested/list columns are not supported; flatten them first.')
}
.studio_write_frame <- function(con,table,df) {
  .studio_assert_frame(df); original <- names(df); names(df) <- .studio_names(ncol(df))
  DBI::dbWriteTable(con,table,df,overwrite=TRUE)
  list(table=table,names=original)
}
.studio_import_sheet <- function(id,sheet) {
  m <- .studio_meta(id)
  if(!isTRUE(m$ready)) stop('Upload is not complete.')
  if(!sheet %in% m$sheets) stop('Worksheet not found.')
  if(!is.null(m$tables[[sheet]])) return(m$tables[[sheet]])
  path <- file.path(.studio_dir(id),paste0('source',m$ext))
  table <- paste0('sheet_',match(sheet,m$sheets)); con <- .studio_conn(id); on.exit(.studio_close(con))
  if(m$ext %in% c('.csv','.tsv','.parquet')) {
    if(m$ext=='.parquet') {
      source <- paste0('read_parquet(', .studio_q(con,path),')')
    } else {
      # Preserve the old readr import for small files. Larger delimited datasets
      # are scanned by DuckDB using the entire file for type inference.
      if(file.info(path)$size <= 20*1024^2) {
        entry <- .studio_write_frame(con,table,as.data.frame(.studio_read_text(path),check.names=FALSE))
        m$tables[[sheet]] <- entry; .studio_save_meta(id,m); return(entry)
      }
      delim <- if(m$ext=='.tsv') '\t' else .studio_delim(path)
      source <- paste0('read_csv(', .studio_q(con,path),', delim=',.studio_q(con,delim),', header=true, sample_size=-1, strict_mode=true, ignore_errors=false, nullstr=\'\', normalize_names=false)')
    }
    desc <- DBI::dbGetQuery(con,paste0('DESCRIBE SELECT * FROM ',source))
    original <- desc$column_name
    if(!length(original)) stop('Dataset has no columns.')
    if(any(grepl('STRUCT|MAP|UNION|\\[|BLOB|INTERVAL|TIME[^S]',desc$column_type))) stop('Nested or binary columns are not supported; flatten the source first.')
    if(m$ext!='.parquet') {
      header <- names(readr::read_delim(path,delim=delim,n_max=0,show_col_types=FALSE,name_repair='unique',trim_ws=FALSE,progress=FALSE))
      if(length(header)==length(original)) original <- header
    }
    projected <- paste(paste0(.studio_ident(con,desc$column_name),' AS ',.studio_names(length(original))),collapse=',')
    DBI::dbExecute(con,paste0('CREATE OR REPLACE TABLE ',table,' AS SELECT ',projected,' FROM ',source))
    for(i in which(grepl('BIGINT|HUGEINT|UBIGINT',desc$column_type))) {
      col <- .studio_names(length(original))[i]
      if(isTRUE(DBI::dbGetQuery(con,paste0('SELECT EXISTS (SELECT 1 FROM ',table,' WHERE ',col,' > 9007199254740991 OR ',col,' < -9007199254740991) AS unsafe'))$unsafe[1])) stop('Column ',original[i],' contains integers beyond the exact R numeric range. Convert this identifier to text before import.')
    }
    entry <- list(table=table,names=original)
  } else {
    # Excel remains constrained by the spreadsheet format and readxl memory use.
    if(file.info(path)$size > .studio_memory/8) stop('Excel import may exceed the R memory budget. Convert the workbook to CSV or Parquet for large-data import.')
    df <- as.data.frame(readxl::read_excel(path,sheet=sheet,.name_repair='unique',trim_ws=FALSE),check.names=FALSE)
    entry <- .studio_write_frame(con,table,df)
  }
  m$tables[[sheet]] <- entry; .studio_save_meta(id,m); entry
}
.studio_open <- function(id,sheet) {
  if(is.null(sheet)||!length(sheet)||!nzchar(sheet[1])) sheet <- .studio_meta(id)$sheets[1]
  t <- .studio_import_sheet(id,sheet); list(con=.studio_conn(id),table=t$table,names=t$names,sheet=sheet)
}
.studio_restore <- function(df,names) {names(df)<-names; df}
.studio_count <- function(s) as.numeric(DBI::dbGetQuery(s$con,paste0('SELECT count(*) AS n FROM ',s$table))$n[1])
.studio_collect <- function(s,cols=seq_along(s$names),limit=NULL) {
  projection <- paste(.studio_names(length(s$names))[cols],collapse=',')
  query <- paste0('SELECT ',projection,' FROM ',s$table,' ORDER BY rowid')
  if(!is.null(limit)) query <- paste0(query,' LIMIT ',as.integer(limit))
  .studio_restore(DBI::dbGetQuery(s$con,query),s$names[cols])
}
.studio_guard <- function(s,cols=seq_along(s$names)) {
  n <- .studio_count(s); sample <- .studio_collect(s,cols,limit=1024L)
  # Conservative estimate, NOT a sample used for analysis. Actual RAM use is method dependent.
  estimate <- max(8*length(cols),as.numeric(object.size(sample))/max(1,nrow(sample))) * n * 4
  if(estimate > .studio_memory) stop('This R operation may exceed the configured memory budget. No data was sampled for analysis. Use fewer columns/rows in a separate dataset or increase STATSTUDIO_R_MEMORY_MB if sufficient RAM is available.')
}
.studio_load <- function(id,sheet) {
  s <- .studio_open(id,sheet); on.exit(.studio_close(s$con)); .studio_guard(s); .studio_collect(s)
}
.studio_revision <- function(df,sheet) {
  id <- .studio_new(); con <- .studio_conn(id); on.exit(.studio_close(con))
  entry <- .studio_write_frame(con,'sheet_1',df)
  if(as.numeric(DBI::dbGetQuery(con,'SELECT count(*) AS n FROM sheet_1')$n[1])!=nrow(df)) stop('Revision row count differs from the R result.')
  for(i in seq_along(df)) {
    offset <- 0
    while(offset<nrow(df)) {
      upper <- min(nrow(df),offset+65536)
      actual <- DBI::dbGetQuery(con,paste0('SELECT c',i,' AS v FROM sheet_1 WHERE rowid >= ',offset,' AND rowid < ',upper,' ORDER BY rowid'))$v
      expected <- df[[i]][seq.int(offset+1,upper)]
      if(!identical(is.na(expected),is.na(actual))) stop('Revision changed missing values in ',names(df)[i])
      good <- !is.na(expected)
      if(any(good)) {
        a <- expected[good]; b <- actual[good]
        if(is.factor(a)) a <- as.character(a)
        if(inherits(a,c('Date','POSIXt'))) { ok <- inherits(b,c('Date','POSIXt')) && isTRUE(all.equal(as.numeric(as.POSIXct(a,tz='UTC')),as.numeric(as.POSIXct(b,tz='UTC')),tolerance=0)) } else if(is.numeric(a)) ok <- is.numeric(b) && isTRUE(all.equal(as.numeric(a),as.numeric(b),tolerance=0)) else ok <- identical(a,b)
        if(!isTRUE(ok)) stop('Revision changed values or types in ',names(df)[i],'. No changes applied.')
      }
      offset <- upper
    }
  }
  tables <- setNames(list(entry),sheet)
  .studio_save_meta(id,list(ready=TRUE,sheets=sheet,tables=tables,ext='.ref'))
  jsonlite::base64_enc(.studio_marker(id))
}
 .studio_dup_count <- function(s) {
  cols <- paste(.studio_names(length(s$names)),collapse=','); n <- 0
  .studio_scan(s,paste0('SELECT count(*) AS n FROM ',s$table,' GROUP BY ',cols,' HAVING count(*) > 1'),function(batch) {n <<- n+sum(batch$n-1)})
  n
}
.studio_rows <- function(id,sheet,page,page_size,search,sort_by,sort_dir,filter_column,filter_value) {
  s <- .studio_open(id,sheet); on.exit(.studio_close(s$con)); cols <- .studio_names(length(s$names))
  contains <- function(col,value) paste0('contains(lower(coalesce(cast(',col,' AS VARCHAR),\'\')),lower(', .studio_q(s$con,value),'))')
  conditions <- character()
  if(nzchar(trimws(search))) conditions <- c(conditions,paste0('(',paste(vapply(cols,contains,character(1),value=search),collapse=' OR '),')'))
  if(nzchar(trimws(filter_value))) { i <- match(filter_column,s$names); if(is.na(i)) stop('Filter column not found.'); conditions <- c(conditions,contains(cols[i],filter_value)) }
  where <- if(length(conditions)) paste0(' WHERE ',paste(conditions,collapse=' AND ')) else ''
  order <- 'rowid'; if(nzchar(sort_by)) { i <- match(sort_by,s$names); if(is.na(i)) stop('Sort column not found.'); order <- paste0(cols[i],if(sort_dir=='desc') ' DESC' else ' ASC',' NULLS LAST, rowid') }
  total <- .studio_count(s); matching <- as.numeric(DBI::dbGetQuery(s$con,paste0('SELECT count(*) AS n FROM ',s$table,where))$n[1]); pages <- max(1,ceiling(matching/page_size)); page <- min(page,pages)
  rows <- .studio_restore(DBI::dbGetQuery(s$con,paste0('SELECT ',paste(cols,collapse=','),' FROM ',s$table,where,' ORDER BY ',order,' LIMIT ',page_size,' OFFSET ',format((page-1)*page_size,scientific=FALSE,trim=TRUE))),s$names)
  for(n in names(rows)) { if(inherits(rows[[n]],'POSIXt')) rows[[n]] <- format(rows[[n]],'%Y-%m-%d %H:%M:%S') else if(inherits(rows[[n]],'Date')) rows[[n]] <- as.character(rows[[n]]) }
  list(status='ok',selected_sheet=s$sheet,columns=s$names,rows=rows,total_rows=total,matching_rows=matching,page=page,page_size=page_size,total_pages=pages)
}
 .studio_export <- function(id,sheet) {
  s <- .studio_open(id,sheet); on.exit(.studio_close(s$con)); export <- .studio_new(); p <- file.path(.studio_dir(export),'export.csv')
  n <- .studio_count(s); offset <- 0
  # Preserve original header spelling, types as represented in R and row order.
  readr::write_csv(.studio_collect(s,limit=0L),p,na='')
  while(offset<n) {
    upper <- min(n,offset+65536)
    batch <- .studio_restore(DBI::dbGetQuery(s$con,paste0('SELECT * FROM ',s$table,' WHERE rowid >= ',format(offset,scientific=FALSE,trim=TRUE),' AND rowid < ',format(upper,scientific=FALSE,trim=TRUE),' ORDER BY rowid')),s$names)
    readr::write_csv(batch,p,na='',append=TRUE,col_names=FALSE); offset <- upper
  }
  export
}
# Chunk protocol: strictly sequential offsets, bounded requests, no full-file browser buffer.
api <- plumber::pr_post(api,'/studio/upload/start',function(req,res,name='',size='0') {
  tryCatch({
    ext<-tolower(tools::file_ext(name)); total<-suppressWarnings(as.numeric(size)); if(!ext %in% c('xlsx','xls','xlsm','csv','tsv','parquet')||!is.finite(total)||total<1||total>.studio_limit||total!=floor(total)) stop('Unsupported file or size outside the 50 GiB upload limit.')
    id<-.studio_new(); p<-file.path(.studio_dir(id),paste0('source.',ext)); if(!file.create(p)) stop('Cannot create upload file.')
    .studio_save_meta(id,list(ext=paste0('.',ext),size=total,ready=FALSE,sheets=NULL,tables=list())); list(status='ok',id=id)
  },error=function(e){res$status<-422L;list(status='error',message=conditionMessage(e))})
},parsers='octet',serializer=plumber::serializer_json(auto_unbox=TRUE))
api <- plumber::pr_post(api,'/studio/upload/chunk',function(req,res,id='',offset='0') {
  tryCatch({m<-.studio_meta(id); p<-file.path(.studio_dir(id),paste0('source',m$ext)); at<-suppressWarnings(as.numeric(offset)); b<-req$body
    if(isTRUE(m$ready)||!is.raw(b)||!length(b)||length(b)>.studio_chunk||!is.finite(at)||at!=file.info(p)$size||at+length(b)>m$size) stop('Invalid chunk or upload offset.')
    f<-file(p,'ab'); tryCatch(writeBin(b,f),finally=close(f)); list(status='ok',offset=at+length(b))
  },error=function(e){res$status<-422L;list(status='error',message=conditionMessage(e))})
},parsers='octet',serializer=plumber::serializer_json(auto_unbox=TRUE))
api <- plumber::pr_post(api,'/studio/upload/finish',function(req,res,id='') {
  tryCatch({m<-.studio_meta(id); p<-file.path(.studio_dir(id),paste0('source',m$ext)); if(file.info(p)$size!=m$size) stop('Incomplete upload.')
    if(m$ext %in% c('.xlsx','.xls','.xlsm')) m$sheets<-readxl::excel_sheets(p) else m$sheets<-'Data'
    if(!length(m$sheets)) stop('No readable worksheets.'); m$ready<-TRUE; .studio_save_meta(id,m); list(status='ok',id=id)
  },error=function(e){res$status<-422L;list(status='error',message=conditionMessage(e))})
},parsers='octet',serializer=plumber::serializer_json(auto_unbox=TRUE))
api <- plumber::pr_post(api,'/studio/upload/abort',function(req,res,id='') {
  tryCatch({m<-.studio_meta(id); if(!isTRUE(m$ready)) unlink(.studio_dir(id),recursive=TRUE); list(status='ok')},error=function(e){res$status<-422L;list(status='error',message=conditionMessage(e))})
},parsers='octet',serializer=plumber::serializer_json(auto_unbox=TRUE))

# Exact disk-backed profile: R processes every value in bounded chunks.
# DuckDB only groups and sorts records for storage/retrieval. The R routines
# compute means, variance, missing rates, counts, and type-7 interpolated quantiles.
 .studio_scan <- function(s,sql,fn) {
  temp <- 'studio_scan_batch'
  DBI::dbExecute(s$con,paste0('CREATE OR REPLACE TEMP TABLE ',temp,' AS ',sql))
  on.exit(DBI::dbExecute(s$con,paste0('DROP TABLE IF EXISTS ',temp)),add=TRUE)
  n <- as.numeric(DBI::dbGetQuery(s$con,paste0('SELECT count(*) AS n FROM ',temp))$n[1]); offset <- 0
  while(offset<n) {
    upper <- min(offset+65536,n)
    batch <- DBI::dbGetQuery(s$con,paste0('SELECT * FROM ',temp,' WHERE rowid >= ',format(offset,scientific=FALSE,trim=TRUE),' AND rowid < ',format(upper,scientific=FALSE,trim=TRUE),' ORDER BY rowid'))
    fn(batch); offset <- upper
  }
  invisible(NULL)
}
# Each immutable worksheet has its own cached frequency index. DuckDB performs
# disk-backed grouping/retrieval; R computes percentages from the exact counts.
.studio_frequency_table <- function(s,i) {
  if(length(i)!=1L || is.na(i) || i<1L || i>length(s$names)) stop('Column not found.')
  col <- .studio_names(length(s$names))[i]
  tbl <- .studio_ident(s$con,paste0(s$table,'_freq_v3_',i))
  DBI::dbExecute(s$con,paste0('CREATE TABLE IF NOT EXISTS ',tbl,' AS SELECT ',col,' AS v, count(*) AS n FROM ',s$table,' WHERE ',col,' IS NOT NULL GROUP BY ',col))
  tbl
}
.studio_frequency_where <- function(s,search) {
  if(!nzchar(search)) return('')
  paste0(' WHERE contains(lower(CAST(v AS VARCHAR)),lower(', .studio_q(s$con,search),'))')
}
.studio_frequency_count <- function(s,tbl,search='') {
  as.numeric(DBI::dbGetQuery(s$con,paste0('SELECT count(*) AS n FROM ',tbl,.studio_frequency_where(s,search)))$n[1])
}
.studio_frequency_rows <- function(s,tbl,valid_n,page,page_size,search) {
  offset <- format((page-1)*page_size,scientific=FALSE,trim=TRUE)
  batch <- DBI::dbGetQuery(s$con,paste0('SELECT v,n FROM ',tbl,.studio_frequency_where(s,search),' ORDER BY n DESC,v ASC LIMIT ',page_size,' OFFSET ',offset))
  lapply(seq_len(nrow(batch)),function(j) list(value=as.character(batch$v[j]),count=as.numeric(batch$n[j]),percentage=if(valid_n>0) round(100*batch$n[j]/valid_n,2) else 0))
}
.studio_frequency_page <- function(id,sheet,column,page=1,page_size=100,search='') {
  page <- suppressWarnings(as.numeric(page)); page_size <- suppressWarnings(as.numeric(page_size))
  if(length(page)!=1L || !is.finite(page) || page<1 || page!=floor(page)) stop('Invalid page.')
  if(length(page_size)!=1L || !is.finite(page_size) || !page_size %in% c(10,20,50,100)) stop('Invalid frequency page size.')
  if(length(search)!=1L || is.na(search) || nchar(search)>512) stop('Invalid category search.')
  s <- .studio_open(id,sheet); on.exit(.studio_close(s$con))
  p <- .studio_cached_profile(id,s)
  i <- match(column,s$names)
  matches <- Filter(function(x) identical(x$column,column),p$categorical_statistics)
  if(is.na(i) || !length(matches)) stop('Choose a categorical or logical column.')
  stat <- matches[[1]]; tbl <- .studio_frequency_table(s,i)
  matching <- if(nzchar(search)) .studio_frequency_count(s,tbl,search) else stat$unique_values
  pages <- max(1,ceiling(matching/page_size)); page <- min(page,pages)
  list(status='ok',column=column,rows=.studio_frequency_rows(s,tbl,p$overview$total_rows-stat$missing,page,page_size,search),page=page,page_size=page_size,total_pages=pages,matching_categories=matching,total_categories=stat$unique_values)
}
api <- plumber::pr_post(api,'/studio/frequencies',function(req,res,sheet='',column='',page='1',page_size='100',search='') {
  tryCatch({
    id <- .studio_ref(req$body); if(is.null(id)) stop('Upload the dataset through Stat Studio first.')
    .studio_frequency_page(id,sheet,column,page,page_size,search)
  },error=function(e){res$status<-422L;list(status='error',message=conditionMessage(e))})
},parsers='octet',serializer=plumber::serializer_json(auto_unbox=TRUE))

.studio_profile <- function(s) {
  # Immutable revisions make a cached exact profile safe. Never cache row data.
  n <- .studio_count(s); types <- vapply(.studio_collect(s,limit=0L),function(x) {
    if(inherits(x,c('Date','POSIXt'))) 'date' else if(is.numeric(x)) 'numeric' else if(is.logical(x)) 'logical' else 'categorical'
  },character(1))
  numeric_stats <- list(); categorical_stats <- list(); date_stats <- list(); quality <- list(); preview_columns <- list()
  for(i in seq_along(s$names)) {
    name <- s$names[i]; kind <- unname(types[i]); col <- .studio_names(length(s$names))[i]
    missing <- 0; valid_n <- 0; zeros <- 0; total <- 0; avg <- 0; m2 <- 0; lo <- Inf; hi <- -Inf; earliest <- NULL; latest <- NULL
    .studio_scan(s,paste0('SELECT ',col,' AS v FROM ',s$table),function(batch) {
      x <- batch$v; missing <<- missing+sum(is.na(x))
      if(kind=='numeric') {
        zeros <<- zeros+sum(x==0,na.rm=TRUE); v <- x[is.finite(x)]; k <- length(v)
        if(k) {
          mu <- mean(v); delta <- mu-avg; combined <- valid_n+k
          m2 <<- m2 + sum((v-mu)^2) + delta^2*valid_n*k/combined
          avg <<- avg + delta*k/combined; valid_n <<- combined
          total <<- total+sum(v); lo <<- min(lo,min(v)); hi <<- max(hi,max(v))
        }
      } else if(kind=='date') {
        v <- x[!is.na(x)]; valid_n <<- valid_n+length(v)
        if(length(v)) { earliest <<- if(is.null(earliest)) min(v) else min(earliest,min(v)); latest <<- if(is.null(latest)) max(v) else max(latest,max(v)) }
      } else valid_n <<- valid_n+sum(!is.na(x))
    })
    unique_n <- 0
    if(kind %in% c('categorical','logical')) {
      # Persist the grouped values on disk; do not materialize every category in R or JSON.
      freq <- .studio_frequency_table(s,i)
      unique_n <- .studio_frequency_count(s,freq)
      first <- .studio_frequency_rows(s,freq,valid_n,1,100,'')
      categorical_stats[[length(categorical_stats)+1L]] <- list(column=name,unique_values=unique_n,missing=missing,top_values=first,frequency_paged=unique_n>100,potential_identifier=unique_n>=100 && valid_n>0 && unique_n/valid_n>=0.95)
    } else {
      .studio_scan(s,paste0('SELECT DISTINCT ',col,' FROM ',s$table,' WHERE ',col,' IS NOT NULL'),function(batch) { unique_n <<- unique_n+nrow(batch) })
    }
    if(kind=='numeric') {
      quant <- rep(NA_real_,3)
      if(valid_n) {
        probs <- c(.25,.5,.75); h <- 1+(valid_n-1)*probs
        ranks <- sort(unique(c(floor(h),ceiling(h))))
        # Retrieve the exact sorted order statistics; R performs type-7 interpolation.
        sql <- paste0('SELECT v, rn FROM (SELECT ',col,' AS v, row_number() OVER (ORDER BY ',col,') AS rn FROM ',s$table,' WHERE ',col,' IS NOT NULL AND isfinite(CAST(',col,' AS DOUBLE))) WHERE rn IN (',paste(format(ranks,scientific=FALSE,trim=TRUE),collapse=','),') ORDER BY rn')
        order_stats <- DBI::dbGetQuery(s$con,sql); vals <- as.numeric(order_stats$v[match(ranks,order_stats$rn)])
        lower <- vals[match(floor(h),ranks)]; upper <- vals[match(ceiling(h),ranks)]; frac <- h-floor(h)
        quant <- (1-frac)*lower+frac*upper
      }
      numeric_stats[[length(numeric_stats)+1L]] <- list(column=name,count=valid_n,missing=missing,zeros=zeros,mean=if(valid_n) avg else NULL,median=if(valid_n) quant[2] else NULL,standard_deviation=if(valid_n>1) sqrt(max(0,m2)/(valid_n-1)) else NULL,minimum=if(valid_n) lo else NULL,maximum=if(valid_n) hi else NULL,q1=if(valid_n) quant[1] else NULL,q3=if(valid_n) quant[3] else NULL,sum=if(valid_n) total else NULL)
    }
    if(kind=='date') date_stats[[length(date_stats)+1L]] <- list(column=name,count=valid_n,missing=missing,earliest=if(valid_n) as.character(earliest) else NULL,latest=if(valid_n) as.character(latest) else NULL)
    quality[[length(quality)+1L]] <- list(column=name,type=kind,total_rows=n,missing=missing,missing_percent=if(n) round(100*missing/n,2) else 0,unique_values=unique_n)
    preview_columns[[length(preview_columns)+1L]] <- list(name=name,type=kind,missing=missing,unique=unique_n)
  }
  missing <- sum(vapply(quality,function(q) q$missing,numeric(1))); duplicates <- .studio_dup_count(s); total_cells <- n*length(s$names)
  overview <- list(total_rows=n,total_columns=length(s$names),total_cells=total_cells,missing_cells=missing,duplicate_rows=duplicates,completeness_percent=if(total_cells) round(100*(total_cells-missing)/total_cells,2) else 100,numeric_columns=sum(types=='numeric'),categorical_columns=sum(types=='categorical'),date_columns=sum(types=='date'),logical_columns=sum(types=='logical'))
  list(overview=overview,numerical_statistics=numeric_stats,categorical_statistics=categorical_stats,date_statistics=date_stats,column_quality=quality,columns=preview_columns)
}
.studio_cached_profile <- function(id,s) {
  path <- file.path(.studio_dir(id),paste0(s$table,'-profile-v2.rds'))
  if(file.exists(path)) return(readRDS(path))
  x <- .studio_profile(s); saveRDS(x,path); x
}
.studio_profile_response <- function(id,sheet,preview=FALSE) {
  s <- .studio_open(id,sheet); on.exit(.studio_close(s$con)); p <- .studio_cached_profile(id,s)
  sheets <- .studio_meta(id)$sheets
  if(!preview) return(c(list(status='ok',selected_sheet=s$sheet,available_sheets=unname(sheets)),p[setdiff(names(p),'columns')]))
  rows <- .studio_collect(s,limit=20L)
  for(n in names(rows)) if(inherits(rows[[n]],'POSIXt')) rows[[n]] <- format(rows[[n]],'%Y-%m-%d %H:%M:%S') else if(inherits(rows[[n]],'Date')) rows[[n]] <- as.character(rows[[n]])
  list(status='ok',selected_sheet=s$sheet,available_sheets=sheets,summary=p$overview[c('total_rows','total_columns','missing_cells','duplicate_rows')],columns=p$columns,preview=rows)
}
# Only the explicitly selected fields are transferred into the unchanged R statistical algorithms.
.studio_model_read <- function(bytes,sheet,options) {
  id <- .studio_ref(bytes)
  if(is.null(id)) return(.analytics_read_workbook(list(body=bytes),sheet))
  keys <- c('x','y','variables','group','outcomes','factors','covariates','predictors','time','outcome','group_column','time_column','reduced_predictors')
  requested <- unique(as.character(unlist(options[intersect(names(options),keys)],use.names=FALSE)))
  requested <- requested[!is.na(requested)&nzchar(requested)]
  s <- .studio_open(id,sheet); on.exit(.studio_close(s$con))
  cols <- which(s$names %in% requested)
  if(!length(cols)) stop('Choose the required analysis variables.')
  .studio_guard(s,cols); .studio_collect(s,cols)
}

.studio_clean_page <- function(id,sheet,page) {
  s <- .studio_open(id,sheet); on.exit(.studio_close(s$con)); n <- .studio_count(s); p <- suppressWarnings(as.integer(page)); if(is.na(p)||p<1L) stop('Invalid page.')
  pages <- max(1,ceiling(n/25)); p <- min(p,pages); offset <- (p-1)*25
  df <- .studio_restore(DBI::dbGetQuery(s$con,paste0('SELECT * FROM ',s$table,' ORDER BY rowid LIMIT 25 OFFSET ',format(offset,scientific=FALSE,trim=TRUE))),s$names)
  list(status='ok',total=n,page=p,pages=pages,columns=as.list(s$names),rows=lapply(seq_len(nrow(df)),function(i) list(row=offset+i,values=unname(lapply(df,function(x) .clean_show(x[i]))))))
}
.studio_duplicates <- function(id,sheet,page,page_size,search) {
  s <- .studio_open(id,sheet); on.exit(.studio_close(s$con)); cols <- .studio_names(length(s$names)); proj <- paste(cols,collapse=',')
  if('__duplicate_count' %in% s$names) stop('Reserved column name __duplicate_count is already present.')
  DBI::dbExecute(s$con,paste0('CREATE TEMP TABLE studio_duplicates AS SELECT ',proj,', count(*) AS occurrence, min(rowid) AS first_row FROM ',s$table,' GROUP BY ',proj,' HAVING count(*) > 1'))
  groups <- 0; repeated <- 0; extra <- 0
  .studio_scan(s,'SELECT occurrence FROM studio_duplicates',function(x) {groups <<- groups+nrow(x); repeated <<- repeated+sum(x$occurrence); extra <<- extra+sum(x$occurrence-1)})
  where <- if(nzchar(trimws(search))) paste0(' WHERE ',paste(vapply(cols,function(col) paste0('contains(lower(coalesce(cast(',col,' AS VARCHAR),\'\')),lower(', .studio_q(s$con,search),'))'),character(1)),collapse=' OR ')) else ''
  matching <- as.numeric(DBI::dbGetQuery(s$con,paste0('SELECT count(*) AS n FROM studio_duplicates',where))$n[1]); pages <- max(1,ceiling(matching/page_size)); page <- min(page,pages)
  rows <- .studio_restore(DBI::dbGetQuery(s$con,paste0('SELECT ',proj,', occurrence FROM studio_duplicates',where,' ORDER BY first_row LIMIT ',page_size,' OFFSET ',format((page-1)*page_size,scientific=FALSE,trim=TRUE))),c(s$names,'__duplicate_count'))
  for(n in s$names) if(inherits(rows[[n]],'POSIXt')) rows[[n]] <- format(rows[[n]],'%Y-%m-%d %H:%M:%S') else if(inherits(rows[[n]],'Date')) rows[[n]] <- as.character(rows[[n]])
  list(status='ok',selected_sheet=s$sheet,columns=s$names,rows=rows,total_rows=.studio_count(s),duplicate_groups=groups,duplicate_rows=repeated,extra_duplicate_rows=extra,matching_rows=matching,page=page,page_size=page_size,total_pages=pages)
}
