# V4/V5 install-time regression tests. Uses temporary datasets only.
args <- commandArgs(trailingOnly=FALSE)
backend_dir <- dirname(normalizePath(sub('^--file=','',grep('^--file=',args,value=TRUE)[1]),mustWork=TRUE))
for(path in list.files(backend_dir,pattern='[.]R$',full.names=TRUE))parse(file=path,encoding='UTF-8')
api <- plumber::pr()
for(f in c('import.R','storage.R','quality.R','cleaning.R','cleaning_disk.R'))source(file.path(backend_dir,f),encoding='UTF-8')
.studio_root <- tempfile('statstudio-clean-v4-');dir.create(.studio_root)
ref <- function(d).studio_ref(jsonlite::base64_dec(.studio_revision(d,'Data')))
from_report <- function(report).studio_ref(jsonlite::base64_dec(report$workbook))
ui <- function(id,view,kind,column='',group='',page='1',rule_op='',rule_value='',filters='{}',filter_column='',filter_search='',filter_value='__ALL__') .v4_ui(id,'Data',view,kind,column,group,page,rule_op,rule_value,'iqr','1.5','',filter_value,filters,filter_column,filter_search)
apply <- function(id,action,column='',replacement='',stage='apply',row='',source_value='') .v4_apply(id,'Data',action,column,replacement,stage,row,source_value)
run_test <- function(){
  on.exit(unlink(.studio_root,recursive=TRUE),add=TRUE)
  df <- data.frame(record_id=sprintf('ID%03d',1:12),age=c(20,21,22,23,24,25,26,27,-5,29,30,1000),income=c(100,110,120,130,140,150,160,170,180,NA,200,210),group=c('A','a',' A ','B','B','B','C','C','C',NA,'D','D'),constant=rep('X',12),stringsAsFactors=FALSE)
  df$peer <- df$constant;df <- rbind(df,df[2,]);rownames(df)<-NULL
  id <- ref(df);original <- .studio_load(id,'Data')
  old <- .studio_quality(original,collect_details=FALSE);new <- .v4_summary(id,'Data')
  stopifnot(new$rows==13,new$columns==6,all(unlist(new$counts)==unlist(old$counts)),new$counts$duplicates==1,new$counts$missing==2,new$counts$inconsistency==4)
  stopifnot(identical(new,.v4_summary(id,'Data')))
  g <- ui(id,'groups','duplicates');stopifnot(g$total==1,g$groups[[1]]$first_row==2,g$groups[[1]]$last_row==13)
  r <- ui(id,'records','duplicates',group='1');stopifnot(r$total==2,identical(as.integer(vapply(r$rows,function(z)z$row,numeric(1))),c(2L,13L)))
  m <- ui(id,'records','missing','income');stopifnot(m$total==1,m$rows[[1]]$row==10)
  smart <- ui(id,'variables','smart')$rules;old_smart <- .ssv_smart(original)
  stopifnot(identical(smart,old_smart))
  age_rule <- Filter(function(z)z$column=='age',smart)[[1]]
  sr <- ui(id,'records','smart','age',age_rule$id);stopifnot(sr$total==1,sr$rows[[1]]$row==9)
  f <- ui(id,'records','custom','age',rule_op='gt',rule_value='25',filters='{"group":["v:C"]}')
  stopifnot(f$total==2,all(vapply(f$rows,function(z)z$row,numeric(1))==c(7,8)))
  chart <- ui(id,'chart','outliers','age',filter_value='6');stopifnot(sum(vapply(chart$bins,function(z)z$count,numeric(1)))==13)
  cnd <- ui(id,'variables','redundancy');stopifnot(any(vapply(cnd$columns,function(z)z$column=='peer'&&z$peer=='constant',logical(1))))
  obj <- jsonlite::toJSON(list(kind='missing',method='median',scope='all',column_filters=list()),auto_unbox=TRUE)
  preview <- apply(id,'issue_cells','income',stage='preview',source_value=obj)
  stopifnot(preview$affected==1,is.null(preview$workbook),preview$columns_after==6)
  report <- apply(id,'issue_cells','income',source_value=obj)
  actual <- .studio_load(from_report(report),'Data');expect <- .ssv_issue_plan(original,'issue_cells','income','','',obj)$data
  stopifnot(isTRUE(all.equal(actual,expect,check.attributes=FALSE)))
  cleaned <- .studio_load(from_report(apply(id,'duplicate_first')),'Data')
  stopifnot(isTRUE(all.equal(cleaned,original[!duplicated(original),],check.attributes=FALSE)))
  last <- .studio_load(from_report(apply(id,'duplicate_last')),'Data')
  stopifnot(isTRUE(all.equal(last,original[!duplicated(original,fromLast=TRUE),],check.attributes=FALSE)))
  d <- .studio_load(from_report(apply(id,'drop_column','peer')),'Data');stopifnot(identical(names(d),setdiff(names(original),'peer')))
  txt <- jsonlite::toJSON(list(kind='inconsistency',method='standard',scope='all',group='1'),auto_unbox=TRUE)
  text <- .studio_load(from_report(apply(id,'issue_cells','group',source_value=txt)),'Data')
  stopifnot(isTRUE(all.equal(text,.ssv_issue_plan(original,'issue_cells','group','','',txt)$data,check.attributes=FALSE)))
  stopifnot(identical(.studio_load(id,'Data'),original))
  cat('PASS: exact legacy R count parity, smart rule identity, duplicate groups, record review, filters, IQR chart, preview, imputation, duplicate removal, text standardisation, column removal, original unchanged.\n')
  # V5 progressive scan parity with blank strings, real NA, and cached profile.
  raw <- data.frame(record_id=paste0('R',seq_len(260)),survey_date=rep(c('2024-02-29','2023-02-29','2024-04-31','2025-01-01','other','2025-01-01',' 2025-01-01 ','2024-02-29'),length.out=260),label=rep(c('A',' a ','','  ','\t','\r\n',NA_character_,'B'),length.out=260),value=as.numeric(seq_len(260)),stringsAsFactors=FALSE)
  raw$late_difference <- raw$value; raw$late_difference[260] <- -1
  raw$exact_copy <- raw$value
  raw$value[1] <- NA_real_;raw$exact_copy[1] <- NA_real_;raw$late_difference[1] <- NA_real_
  raw <- rbind(raw,raw[2,]);row.names(raw)<-NULL
  sid <- ref(raw);actual <- .studio_load(sid,'Data')
  # Check the vectorised calendar parser against the previous per-value parser.
  txt <- trimws(actual$survey_date); good <- !is.na(txt)&nzchar(txt); iso <- grepl('^\\d{4}-\\d{2}-\\d{2}$',txt,perl=TRUE)
  parsed <- rep(NA_character_,length(txt)); candidates <- which(good&iso)
  parsed[candidates] <- vapply(txt[candidates],function(z)tryCatch({d<-as.Date(z,format='%Y-%m-%d');if(is.na(d))NA_character_ else format(d,'%Y-%m-%d')},error=function(e)NA_character_),character(1))
  expected_ids <- which(good&(!iso|is.na(parsed)|parsed!=txt))
  detail <- 'Check date format — Most values look like YYYY-MM-DD, or the column name suggests dates. Other formats may be valid.'
  new_ids <- .studio_quality(actual['survey_date'],target=list(type='smart',column='survey_date',detail=detail),collect_details=FALSE)$matched_rows
  stopifnot(identical(expected_ids,new_ids))
  early <- .v5_summary(sid,'Data','missing');stopifnot(!early$complete,early$counts$missing==.studio_quality(actual,collect_details=FALSE)$counts$missing)
  # Force the profile-cache path rather than reusing the early missing count.
  db <- .studio_open(sid,'Data'); .studio_cached_profile(sid,db);unlink(file.path(.studio_dir(sid),paste0(db$table,'-missing-v5.rds')));.studio_close(db$con)
  cached_missing <- .v5_summary(sid,'Data','missing');stopifnot(identical(cached_missing$counts,early$counts))
  dup <- .v5_summary(sid,'Data','duplicates');stopifnot(!dup$complete,dup$counts$duplicates==sum(duplicated(actual)))
  final <- .v5_summary(sid,'Data','all');stopifnot(final$complete,all(unlist(final$counts)==unlist(.studio_quality(actual,collect_details=FALSE)$counts)))
  stopifnot(identical(final,.v5_summary(sid,'Data','missing')))
  issues <- ui(sid,'variables','redundancy')$columns
  stopifnot(any(vapply(issues,function(z)z$column=='exact_copy'&&z$peer=='value',logical(1))),!any(vapply(issues,function(z)z$column=='late_difference'&&nzchar(z$peer),logical(1))))
  stopifnot(identical(actual,.studio_load(sid,'Data')))
  cat('PASS: V5 progressive counts, whitespace and NA parity, exact profile-cache reuse, vectorised date validation, late differing columns, cached complete results.\n')
  # Force a full-frame guard failure while each individual column fits the budget.
  n <- 100000L;wide <- as.data.frame(setNames(lapply(1:24,function(j)as.numeric(seq_len(n))+j),paste0('variable_',1:24)))
  wide[100,1] <- NA_real_;wid <- ref(wide);rm(wide);gc()
  .studio_memory <<- 64*1024^2
  stopifnot(inherits(try(.studio_load(wid,'Data'),silent=TRUE),'try-error'))
  summary <- .v4_summary(wid,'Data');stopifnot(summary$rows==n,summary$columns==24,summary$counts$missing==1,summary$counts$duplicates==0)
  page <- ui(wid,'records','missing','variable_1');stopifnot(page$total==1,page$rows[[1]]$row==100,length(page$rows[[1]]$values)==24)
  fixed <- apply(wid,'missing_custom','variable_1','999');fixedid <- from_report(fixed)
  s <- .studio_open(fixedid,'Data');tryCatch({stopifnot(.v4_col(s,'variable_1')[[1]][100]==999,.v4_col(s,'variable_2')[[1]][100]==102)},finally=.studio_close(s$con))
  cat('PASS: 100,000 x 24 dataset with enforced 64 MiB guard, exact overview, paginated review, disk revision without full-frame loading.\n')
}
run_test()
