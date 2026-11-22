# Phase 4A: stateless, preview-first cleaning of the selected worksheet.
.clean_missing <- function(x) is.na(x) | (is.character(x) & !is.na(x) & !nzchar(trimws(as.character(x))))

# Phase 4B: explicit edits only. Row numbers refer to the current worksheet order.
.clean_show <- function(x) if (length(x) != 1L || is.na(x)) "Missing" else as.character(x)
.clean_row <- function(row, n) {
  if (length(row)!=1L || !grepl("^[1-9][0-9]*$",row)) stop("Enter a valid record number (after the header).")
  i <- suppressWarnings(as.integer(row))
  if (is.na(i) || i > n) stop("Record number is outside the current dataset.")
  i
}
.clean_cast <- function(value, x) {
  if (!nzchar(trimws(value))) stop("Enter a nonblank value, or choose Mark value as missing.")
  if (inherits(x,"Date")) {
    if (!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$",value)) stop("Use a date in YYYY-MM-DD format.")
    z <- suppressWarnings(as.Date(value,format="%Y-%m-%d"))
    if (is.na(z) || format(z,"%Y-%m-%d")!=value) stop("Invalid calendar date.")
    return(z)
  }
  if (inherits(x,"POSIXt")) {
    fmt <- if (nchar(value)==10L) "%Y-%m-%d" else "%Y-%m-%d %H:%M:%S"
    z <- suppressWarnings(as.POSIXct(value,format=fmt,tz="UTC"))
    if (is.na(z) || format(z,fmt,tz="UTC")!=value) stop("Use a valid YYYY-MM-DD or YYYY-MM-DD HH:MM:SS value (UTC).")
    return(z)
  }
  if (is.numeric(x)) {
    z <- suppressWarnings(as.numeric(value)); if (!is.finite(z)) stop("Enter a valid finite number.")
    return(z)
  }
  if (is.logical(x)) {
    if (!tolower(trimws(value)) %in% c("true","false")) stop("Enter TRUE or FALSE.")
    return(tolower(trimws(value))=="true")
  }
  if (is.character(x)) return(value)
  stop("This column type cannot be edited.")
}
.clean_advanced <- function(df, action, column, replacement, row, source_value) {
  before <- nrow(df); before_cols <- ncol(df)
  if (!before || !before_cols) stop("The dataset has no records or columns to clean.")
  changes <- list(); affected <- 0L; unit <- "cells"
  label <- action
  if (action %in% c("remove_record","remove_rows","remove_affected")) {
    ids <- if (action=="remove_affected") .clean_affected(df,source_value) else if(action=="remove_rows") .clean_rows(row,before) else .clean_row(row,before)
    if (length(ids)>=before) stop("Cannot remove every record. Choose a smaller selection.")
    sample <- head(names(df),4L)
    changes <- lapply(head(ids,20L),function(i) list(row=i,before=paste(vapply(sample,function(nm) paste0(nm,": ",.clean_show(df[[nm]][i])),character(1)),collapse=" | "),after="Remove entire record"))
    if(length(ids)) df <- df[-ids,,drop=FALSE]
    affected <- length(ids); unit <- "rows"; label <- if(action=="remove_affected") "Remove all records matching selected check" else "Remove selected records"
  } else {
    if (!column %in% names(df)) stop("Select an existing column.")
    x <- df[[column]]
    if (action == "drop_column") {
      if (ncol(df)==1L) stop("Cannot remove the last column.")
      changes <- list(list(row=0L,before=paste(column, "—", length(x),"records"),after="Remove entire column"))
      df[[column]] <- NULL; affected <- 1L; unit <- "columns"; label <- paste("Remove column",column)
    } else {
      z <- x
      if (action %in% c("edit_cell","mark_missing")) {
        i <- .clean_row(row,before)
        if (action=="edit_cell") z[i] <- .clean_cast(replacement,x) else z[i] <- NA
        label <- paste(if (action=="edit_cell") "Correct value in" else "Mark value missing in",column)
      } else if (action=="replace_category") {
        if (!is.character(x)) stop("Category replacement requires a text column.")
        if (!nzchar(trimws(replacement))) stop("Enter a nonblank new category name.")
        rows <- which(!is.na(x) & x == source_value)
        if (!length(rows)) stop("The exact original category was not found. Check capitalization and spaces.")
        z[rows] <- replacement; label <- paste("Replace exact category in",column)
      } else if (action %in% c("trim_text","uppercase_text","lowercase_text")) {
        if (!is.character(x)) stop("Choose a text column.")
        z <- switch(action,trim_text=trimws(x),uppercase_text=toupper(trimws(x)),lowercase_text=tolower(trimws(x)))
        # Blank-only text is treated as missing in the working Excel format.
        z[!is.na(z) & !nzchar(z)] <- NA_character_
        label <- paste("Standardize text in",column)
      } else if (action %in% c("convert_numeric","convert_text","convert_logical","convert_date")) {
        blank <- .clean_missing(x); raw <- as.character(x); valid <- !blank
        if (action=="convert_numeric") {
          if (inherits(x,c("Date","POSIXt"))) stop("Date to numeric conversion is ambiguous. Choose text instead.")
          z <- suppressWarnings(as.numeric(raw)); bad <- which(valid & !is.finite(z))
        } else if (action=="convert_logical") {
          v <- tolower(trimws(raw)); bad <- which(valid & !v %in% c("true","false","1","0")); z <- v %in% c("true","1")
        } else if (action=="convert_date") {
          if (inherits(x,"POSIXt") && any(valid & format(x,"%H:%M:%S",tz="UTC")!="00:00:00")) stop("Conversion would discard time information. Choose text instead.")
          if (inherits(x,c("Date","POSIXt"))) raw <- format(x,"%Y-%m-%d",tz="UTC")
          z <- suppressWarnings(as.Date(raw,format="%Y-%m-%d")); bad <- which(valid & (is.na(z) | !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$",raw) | (!is.na(z) & format(z,"%Y-%m-%d")!=raw)))
        } else { z <- raw; bad <- integer() }
        if (length(bad)) stop("Cannot safely convert ",length(bad)," value(s); first affected record: ",bad[1],". Correct those values first.")
        z[blank] <- NA
        label <- paste("Convert",column,"to",sub("convert_","",action))
      } else stop("Unknown cleaning action.")
      different <- xor(is.na(x),is.na(z)) | (!is.na(x) & !is.na(z) & as.character(x)!=as.character(z))
      if (!identical(class(x),class(z)) && startsWith(action,"convert_")) different <- different | !is.na(x)
      rows <- which(different); affected <- length(rows)
      changes <- lapply(head(rows,20L),function(i) list(row=i,before=.clean_show(x[i]),after=.clean_show(z[i])))
      df[[column]] <- z
    }
  }
  list(data=df,report=list(status="ok",label=label,affected=affected,unit=unit,rows_before=before,rows_after=nrow(df),columns_before=before_cols,columns_after=ncol(df),changes=changes,preview_limit=20L))
}
.clean_plan <- function(df, action, column, replacement, row="", source_value="") {
  if (action %in% c("edit_cell","mark_missing","remove_record","remove_rows","remove_affected","drop_column","replace_category","trim_text","uppercase_text","lowercase_text","convert_numeric","convert_text","convert_logical","convert_date")) return(.clean_advanced(df,action,column,replacement,row,source_value))
  if (!nrow(df)) stop("The dataset has no records to clean.")
  before <- nrow(df)
  changes <- list()
  if (action %in% c("duplicate_first", "duplicate_last")) {
    rows <- which(duplicated(df, fromLast = action == "duplicate_last"))
    changes <- lapply(head(rows, 20L), function(i) {
      cols <- head(names(df), 3L)
      snippet <- paste(vapply(cols, function(nm) paste0(nm, ": ", if (is.na(df[[nm]][i])) "Missing" else substr(as.character(df[[nm]][i]),1L,80L)), character(1)), collapse=" | ")
      list(row=i, before=paste0(snippet, if (ncol(df)>3L) " | ..." else ""), after="Remove row")
    })
    if (length(rows)) df <- df[-rows,,drop=FALSE]
    label <- if (action == "duplicate_first") "Remove duplicates; keep first" else "Remove duplicates; keep last"
  } else {
    if (!column %in% names(df)) stop("Select an existing column.")
    x <- df[[column]]
    rows <- which(.clean_missing(x))
    label <- paste("Missing values in", column)
    if (action == "missing_remove") {
      if (length(rows) == nrow(df)) stop("This would remove every record. Choose another treatment.")
      changes <- lapply(head(rows,20L), function(i) list(row=i,before="Missing",after="Remove row"))
      if (length(rows)) df <- df[-rows,,drop=FALSE]
    } else {
      valid <- x[!.clean_missing(x)]
      if (action %in% c("missing_mean","missing_median")) {
        if (!is.numeric(x) || inherits(x,c("Date","POSIXt"))) stop("Average and median require a numeric column.")
        valid <- valid[is.finite(valid)]
        if (!length(valid)) stop("No valid numbers are available for replacement.")
        value <- if (action == "missing_mean") mean(valid) else stats::median(valid)
      } else if (action == "missing_mode") {
        if (!length(valid)) stop("No existing values are available for replacement.")
        if (is.numeric(x)) valid <- valid[is.finite(valid)]
        if (!length(valid)) stop("No valid values are available for replacement.")
        distinct <- unique(valid)
        frequencies <- tabulate(match(valid,distinct), nbins=length(distinct))
        if (sum(frequencies == max(frequencies)) > 1L) stop("Several values are equally common. Choose a replacement yourself.")
        value <- distinct[which.max(frequencies)]
      } else if (action == "missing_custom") {
        if (!nzchar(trimws(replacement))) stop("Enter a nonblank replacement value.")
        if (inherits(x,c("Date","POSIXt"))) stop("Custom date replacements will be supported in the cell editing update. Choose another action.")
        if (is.numeric(x)) {
          value <- suppressWarnings(as.numeric(replacement))
          if (!is.finite(value)) stop("Enter a valid finite number.")
        } else if (is.logical(x)) {
          if (!tolower(trimws(replacement)) %in% c("true","false")) stop("Enter TRUE or FALSE for a logical column.")
          value <- tolower(trimws(replacement)) == "true"
        } else if (is.character(x)) value <- replacement
        else stop("This column type does not support custom replacement.")
      } else stop("Unknown cleaning action.")
      changes <- lapply(head(rows,20L), function(i) list(row=i,before="Missing",after=as.character(value)))
      if (length(rows)) { x[rows] <- value; df[[column]] <- x }
    }
  }
  list(data=df, report=list(status="ok", label=label, affected=length(rows), rows_before=before,
       rows_after=nrow(df), changes=changes, preview_limit=20L))
}
# Excel is a transport format for the working copy. Refuse conversion if it
# would silently alter other values or lose rows/columns. Date and datetime
# representations are compared as UTC instants; wholly empty columns have no
# observed type to preserve. Numeric comparisons allow serialization error only.
.clean_verify <- function(expected, actual) {
  if (!identical(dim(expected),dim(actual)) || !identical(names(expected),names(actual))) stop("The working copy would lose rows or columns during Excel conversion. No changes applied.")
  for (nm in names(expected)) {
    a <- expected[[nm]]; b <- actual[[nm]]
    if (!identical(is.na(a),is.na(b))) stop("Excel conversion would change missing values in column: ",nm)
    keep <- !is.na(a)
    if (!any(keep)) next
    a <- a[keep]; b <- b[keep]
    if (inherits(a,c("Date","POSIXt"))) {
      ok <- inherits(b,c("Date","POSIXt")) && isTRUE(all.equal(as.numeric(as.POSIXct(a,tz="UTC")),as.numeric(as.POSIXct(b,tz="UTC")),tolerance=1e-13))
    } else if (is.numeric(a)) {
      ok <- is.numeric(b) && all(is.finite(a)) && all(is.finite(b)) && all(abs(a-b) <= 1e-13*pmax(1,abs(a)))
    } else if (is.character(a)) ok <- is.character(b) && identical(a,b)
    else if (is.logical(a)) ok <- is.logical(b) && identical(a,b)
    else ok <- FALSE
    if (!isTRUE(ok)) stop("Excel conversion would alter values or types in column: ",nm,". No changes applied.")
  }
}
api <- plumber::pr_post(api, "/excel/clean", function(req,res,sheet="",action="",column="",replacement="",stage="preview",row="",source_value="") {
  tryCatch({
    if (!stage %in% c("preview","apply")) stop("Invalid cleaning stage.")
    if (!action %in% c("duplicate_first","duplicate_last","missing_remove","missing_mean","missing_median","missing_mode","missing_custom","edit_cell","mark_missing","remove_record","remove_rows","remove_affected","drop_column","replace_category","trim_text","uppercase_text","lowercase_text","convert_numeric","convert_text","convert_logical","convert_date")) stop("Unknown cleaning action.")
    df <- .analytics_read_workbook(req,sheet)
    plan <- .clean_plan(df,action,column,replacement,row,source_value)
    if (stage == "preview") return(plan$report)
    if (!plan$report$affected) stop("No records need this treatment.")
    path <- tempfile(fileext=".xlsx")
    on.exit(unlink(path),add=TRUE)
    writexl::write_xlsx(setNames(list(plan$data),sheet),path)
    size <- file.info(path)$size
    if (is.na(size) || size > MAX_UPLOAD_SIZE) stop("The working Excel copy exceeds the upload limit. No changes applied.")
    check <- as.data.frame(.studio_read(path,sheet=sheet,.name_repair="unique"),check.names=FALSE)
    .clean_verify(plan$data,check)
    plan$report$workbook <- jsonlite::base64_enc(readBin(path,"raw",n=as.integer(size)))
    plan$report
  },error=function(e){res$status <- 422L;list(status="error",error=conditionMessage(e))})
},parsers="octet",serializer=plumber::serializer_json(auto_unbox=TRUE,na="null",digits=15))

# Recommendations are read-only estimates, never source-verified corrections.
.clean_recommend <- function(df, column, action, row="", source_value="") {
  if (!column %in% names(df)) stop("Select an existing column.")
  if (!action %in% c("edit_cell","missing_custom","replace_category")) stop("This action does not require a replacement.")
  x <- df[[column]]
  i <- if (action=="edit_cell") .clean_row(row,nrow(df)) else integer()
  ok <- !.clean_missing(x); ok[i] <- FALSE
  token <- gsub("[^a-z0-9]+","_",tolower(column))
  has <- function(p) grepl(paste0("(^|_)(",p,")(_|$)"),token)
  result <- list(status="ok", current=if(length(i)) .clean_show(x[i]) else if(action=="replace_category") source_value else "Missing", candidates=list(), reference_count=0L, note="")
  candidate <- function(method,value,reason) list(method=method,value=as.character(value),reason=reason)
  if (has("id|identifier|uuid|recordid|code|kod|postcode|zip|phone|telefon|email|emel|account|akaun|year|tahun" ) || inherits(x,c("Date","POSIXt"))) {
    result$note <- "Identifiers, codes and dates should be verified against the source, not estimated."
    return(result)
  }
  if (is.numeric(x) && !inherits(x,c("Date","POSIXt")) && action!="replace_category") {
    ok <- ok & is.finite(x)
    change <- has("growth|change|difference|delta|net|balance|pertumbuhan|perubahan|beza|baki")
    nonnegative <- !change && ((has("age|umur") && !has("group|band|kumpulan|category|kategori")) || (has("population|penduduk|count|bilangan|quantity|kuantiti|employees|headcount") && !has("rate|kadar|density|kepadatan|percent|percentage|peratus|ratio|nisbah")))
    share <- !change && has("share|proportion|percentage|percent|peratus") && !has("rate|kadar|index")
    if (nonnegative) ok <- ok & x>=0
    if (share) ok <- ok & x>=0 & x<=100
    v <- x[which(ok)]
    # Avoid using obvious extreme observations as donors, when the sample supports IQR.
    trimmed <- FALSE
    if (length(v)>=5L) {
      q <- stats::quantile(v,c(.25,.75),names=FALSE); spread <- diff(q)
      if (is.finite(spread) && spread>0) {
        selected <- v>=q[1]-1.5*spread & v<=q[2]+1.5*spread
        if (sum(selected)>=3L && any(!selected)) { v <- v[selected]; trimmed <- TRUE }
      }
    }
    result$reference_count <- length(v)
    if (length(v)<3L) { result$note <- "Too few usable reference values to suggest a numerical replacement. Verify the source or mark the value missing."; return(result) }
    integer_values <- all(v==round(v))
    fmt <- function(z) format(if(integer_values) round(z) else signif(z,15),scientific=FALSE,trim=TRUE,digits=15)
    result$candidates <- list(candidate("Median",fmt(stats::median(v)),"Middle of the reference values; less affected by extreme values."),candidate("Mean",fmt(mean(v)),"Average of the reference values; useful only if an average is appropriate."))
    distinct <- unique(v); counts <- tabulate(match(v,distinct),nbins=length(distinct))
    if(max(counts)>1L && sum(counts==max(counts))==1L) result$candidates[[length(result$candidates)+1L]] <- candidate("Mode",fmt(distinct[which.max(counts)]),"Most common reference value.")
    result$note <- paste("These are statistical estimates, not verified values. Confirm the column meaning and whether imputation is appropriate.", if(nonnegative||share) "Values outside the suggested semantic range were excluded." else "", if(trimmed) "Extreme reference values were excluded using the IQR rule." else "", if(integer_values) "Estimates were rounded to whole numbers because reference values are whole numbers." else "")
    return(result)
  }
  if (is.character(x) || is.logical(x)) {
    v <- as.character(x[which(ok)])
    target <- if (length(i)) as.character(x[i]) else if(action=="replace_category") source_value else NA_character_
    if (is.character(x) && !is.na(target) && nzchar(trimws(target))) {
      # Only propose spelling variants differing by case or outer whitespace.
      v <- v[tolower(trimws(v))==tolower(trimws(target)) & v!=target]
      result$reference_count <- length(v)
      if (length(v)) {
        counts <- sort(table(v),decreasing=TRUE)
        result$candidates <- lapply(head(names(counts),3L),function(z) candidate("Existing text variant",z,paste("Appears",counts[[z]],"time(s) in the reference values; confirm the category spelling.")))
      }
      result$note <- "Only existing case/spacing variants are suggested for nonblank text. Different categories may be genuinely different."
      return(result)
    }
    result$reference_count <- length(v)
    if (length(v)>=3L && length(unique(v))<=min(20L, floor(length(v)/2))) {
      counts <- sort(table(v),decreasing=TRUE)
      if (counts[1]>1L && sum(counts==counts[1])==1L) result$candidates <- list(candidate("Mode",names(counts)[1],"Most frequent existing category; this is an estimate, not a verified correction."))
    }
    result$note <- "No category should be invented. A common category is suggested only when there is sufficient repetition; verify whether filling it is appropriate."
    return(result)
  }
  result$note <- "No reliable replacement suggestion is available for this column type."
  result
}
api <- plumber::pr_post(api,"/excel/clean/recommend",function(req,res,sheet="",column="",action="",row="",source_value="") {
  tryCatch(.clean_recommend(.analytics_read_workbook(req,sheet),column,action,row,source_value),error=function(e){res$status<-422L;list(status="error",error=conditionMessage(e))})
},parsers="octet",serializer=plumber::serializer_json(auto_unbox=TRUE,na="null",digits=15))

# Phase 4C: row indices are validated against the exact current working copy.
.clean_rows <- function(row,n) {
  if (!nzchar(row) || nchar(row)>4000L) stop("Select between 1 and 200 records.")
  tokens <- strsplit(row,",",fixed=TRUE)[[1L]]
  if (length(tokens)>200L) stop("Select up to 200 records at once, or use Remove all affected records for a check.")
  sort(unique(vapply(tokens,.clean_row,integer(1),n=n)))
}
.clean_affected <- function(df,scope) {
  target <- jsonlite::fromJSON(scope,simplifyVector=FALSE)
  if (!is.list(target) || length(target$type)!=1L || !target$type %in% c("missing","duplicates","outliers","inconsistency","invalid","smart")) stop("Choose a row-level quality check.")
  settings <- target$settings
  value <- function(nm,default="") { z <- settings[[nm]]; if(is.null(z)) default else as.character(z) }
  method <- value("method","iqr"); threshold <- suppressWarnings(as.numeric(value("threshold","1.5")))
  if(!method %in% c("iqr","zscore") || length(threshold)!=1L || !is.finite(threshold) || threshold<=0 || threshold>20) stop("Invalid scan settings.")
  .studio_quality(df,method,threshold,value("key"),value("range_column"),value("minimum"),value("maximum"),target=target,collect_details=FALSE)$matched_rows
}
api <- plumber::pr_post(api,"/excel/clean/rows",function(req,res,sheet="",page="1",scope="",selected_rows="") {
  tryCatch({
    df <- .analytics_read_workbook(req,sheet)
    ids <- if(nzchar(scope)) .clean_affected(df,scope) else seq_len(nrow(df))
    if(nzchar(selected_rows)) ids <- intersect(ids,.clean_rows(selected_rows,nrow(df)))
    n <- length(ids); p <- suppressWarnings(as.integer(page)); if(is.na(p)||p<1L) stop("Invalid page.")
    pages <- max(1L,ceiling(n/25)); p <- min(p,pages)
    shown <- if(n) ids[seq.int((p-1L)*25L+1L,min(p*25L,n))] else integer()
    list(status="ok",total=n,page=p,pages=pages,columns=as.list(names(df)),rows=lapply(shown,function(i) list(row=i,values=lapply(df,function(x) .clean_show(x[i])))))
  },error=function(e){res$status<-422L;list(status="error",error=conditionMessage(e))})
},parsers="octet",serializer=plumber::serializer_json(auto_unbox=TRUE,na="null",digits=15))
api <- plumber::pr_post(api,"/excel/clean/summary",function(req,res,sheet="") {
  tryCatch({df <- .analytics_read_workbook(req,sheet); q <- .studio_quality(df,collect_details=FALSE);list(status="ok",rows=nrow(df),columns=ncol(df),counts=q$counts)},error=function(e){res$status<-422L;list(status="error",error=conditionMessage(e))})
},parsers="octet",serializer=plumber::serializer_json(auto_unbox=TRUE,na="null",digits=15))
api <- plumber::pr_post(api,"/excel/clean/export",function(req,res,sheet="",format="xlsx") {
  tryCatch({
    if (!format %in% c("xlsx","csv")) stop("Choose Excel or CSV.")
    df <- .analytics_read_workbook(req,sheet)
    path <- tempfile(fileext=paste0(".",format)); on.exit(unlink(path),add=TRUE)
    if(format=="xlsx") {
      writexl::write_xlsx(setNames(list(df),sheet),path)
      .clean_verify(df,as.data.frame(.studio_read(path,sheet=sheet,.name_repair="unique"),check.names=FALSE))
    } else readr::write_csv(df,path,na="")
    size <- file.info(path)$size
    if(is.na(size)||size>50*1024^2) stop("Export exceeds the 50 MB limit.")
    list(status="ok",content=jsonlite::base64_enc(readBin(path,"raw",n=as.integer(size))))
  },error=function(e){res$status<-422L;list(status="error",error=conditionMessage(e))})
},parsers="octet",serializer=plumber::serializer_json(auto_unbox=TRUE,na="null",digits=15))
