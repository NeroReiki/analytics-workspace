# Phase 4A: stateless, preview-first cleaning of the selected worksheet.
.clean_missing <- function(x) if(is.character(x)) is.na(x) | (!is.na(x) & !nzchar(trimws(x))) else is.na(x)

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
      if (action=="mark_affected_missing") {
        if (!nzchar(source_value)) stop("Choose a Smart Validation rule first.")
        parsed <- jsonlite::fromJSON(source_value,simplifyVector=FALSE)
        if (!identical(parsed$type,"smart") || !identical(as.character(parsed$column),column)) stop("The selected rule does not match this column.")
        ids <- .clean_affected(df,source_value)
        if (!length(ids)) stop("No matching records remain. Refresh the scan.")
        z[ids] <- NA
        label <- paste("Mark flagged cells missing in",column)
      } else if (action=="column_mark_missing") {
        z[] <- NA
        label <- paste("Mark entire column missing:",column)
      } else if (action=="invalid_numeric_to_missing") {
        if (!is.character(x)) stop("Choose a text column that is intended to contain numbers.")
        blank <- .clean_missing(x)
        token <- trimws(x)
        number <- suppressWarnings(as.numeric(token))
        good <- !blank & is.finite(number)
        bad <- !blank & !is.finite(number)
        if (!any(good) || !any(bad)) stop("Column must contain both valid numeric text and invalid text.")
        if (mean(good[!blank]) < .70) stop("Fewer than 70% of nonmissing values are numeric. Verify that this is a numeric variable first.")
        if (grepl("(^|_)(id|identifier|code|kod|postcode|zip|phone|telefon|account|akaun|year|tahun|date|tarikh|url)(_|$)",tolower(gsub("[^a-z0-9]+","_",column)))) stop("This resembles an identifier/date/URL. Automatic numeric conversion is blocked.")
        z <- number
        z[blank | bad] <- NA_real_
        label <- paste("Convert numeric text; mark invalid tokens missing in",column)
      } else if (action %in% c("edit_cell","mark_missing")) {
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
      if (!identical(class(x),class(z)) && (startsWith(action,"convert_") || action=="invalid_numeric_to_missing")) different <- different | !is.na(x)
      rows <- which(different); affected <- length(rows)
      if (action=="invalid_numeric_to_missing") { invalid_rows <- which(!.clean_missing(x) & is.na(z)); rows <- c(invalid_rows, setdiff(rows,invalid_rows)) }
      changes <- lapply(head(rows,20L),function(i) list(row=i,before=.clean_show(x[i]),after=.clean_show(z[i])))
      df[[column]] <- z
    }
  }
  list(data=df,report=list(status="ok",label=label,affected=affected,unit=unit,rows_before=before,rows_after=nrow(df),columns_before=before_cols,columns_after=ncol(df),changes=changes,preview_limit=20L))
}
.clean_plan <- function(df, action, column, replacement, row="", source_value="") {
  if (action %in% c("issue_cells","duplicate_group","issue_columns","issue_groups_all")) return(.ssv_issue_plan(df,action,column,replacement,row,source_value))
  if (action %in% c("edit_cell","mark_missing","remove_record","remove_rows","remove_affected","drop_column","column_mark_missing","mark_affected_missing","invalid_numeric_to_missing","replace_category","trim_text","uppercase_text","lowercase_text","convert_numeric","convert_text","convert_logical","convert_date")) return(.clean_advanced(df,action,column,replacement,row,source_value))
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
    if (!action %in% c("issue_cells","duplicate_group","issue_columns","issue_groups_all","duplicate_first","duplicate_last","missing_remove","missing_mean","missing_median","missing_mode","missing_custom","edit_cell","mark_missing","remove_record","remove_rows","remove_affected","drop_column","column_mark_missing","mark_affected_missing","invalid_numeric_to_missing","replace_category","trim_text","uppercase_text","lowercase_text","convert_numeric","convert_text","convert_logical","convert_date")) stop("Unknown cleaning action.")
    id <- .studio_ref(req$body)
    if(!is.null(id)){result <- .v4_apply(id,sheet,action,column,replacement,stage,row,source_value);if(!is.null(result))return(result)}
    df <- .analytics_read_workbook(req,sheet)
    plan <- .clean_plan(df,action,column,replacement,row,source_value)
    if (stage == "preview") return(plan$report)
    if (!plan$report$affected) stop("No records need this treatment.")
    plan$report$workbook <- .studio_revision(plan$data,sheet)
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
  missing_count <- sum(.clean_missing(x))
  missing_percent <- 100 * missing_count / max(1L,length(x))
  sensitive <- has("id|identifier|uuid|recordid|code|kod|year|tahun|date|tarikh|postcode|phone|email") || inherits(x,c("Date","POSIXt"))
  recommended_action <- if(sensitive) "Keep as missing and verify with source" else if(missing_percent>=40) "Avoid automatic imputation; investigate missingness" else if(missing_percent>=10) "Consider imputation after checking missingness patterns" else "Keep missing or review an appropriate estimate"
  recommended_reason <- if(sensitive) "This resembles an identifier, code or date: filling missing entries can invent facts." else if(missing_percent>=40) "A high missing proportion makes mean/median/mode filling especially risky and may distort results." else "Compare the meaning and distribution of this variable before using a statistical estimate."
  result <- list(status="ok", current=if(length(i)) .clean_show(x[i]) else if(action=="replace_category") source_value else "Missing", candidates=list(), reference_count=0L, missing_count=missing_count,total_count=length(x),missing_percent=missing_percent,recommended_action=recommended_action,recommended_reason=recommended_reason,note="")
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
  tryCatch({id <- .studio_ref(req$body); if(!is.null(id)){s <- .studio_open(id,sheet);on.exit(.studio_close(s$con));return(.clean_recommend(.v4_col(s,column),column,action,row,source_value))}; .clean_recommend(.analytics_read_workbook(req,sheet),column,action,row,source_value)},error=function(e){res$status<-422L;list(status="error",error=conditionMessage(e))})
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
    id <- .studio_ref(req$body)
    if(!is.null(id) && !nzchar(scope) && !nzchar(selected_rows)) return(.studio_clean_page(id,sheet,page))
    if(!is.null(id) && !nzchar(scope)){s <- .studio_open(id,sheet);on.exit(.studio_close(s$con));p <- suppressWarnings(as.integer(page));if(is.na(p)||p<1L)stop("Invalid page.");return(c(list(status="ok"),.v4_page(s,.clean_rows(selected_rows,.studio_count(s)),p)))}
    df <- .analytics_read_workbook(req,sheet)
    ids <- if(nzchar(scope)) .clean_affected(df,scope) else seq_len(nrow(df))
    if(nzchar(selected_rows)) ids <- intersect(ids,.clean_rows(selected_rows,nrow(df)))
    n <- length(ids); p <- suppressWarnings(as.integer(page)); if(is.na(p)||p<1L) stop("Invalid page.")
    pages <- max(1L,ceiling(n/25)); p <- min(p,pages)
    shown <- if(n) ids[seq.int((p-1L)*25L+1L,min(p*25L,n))] else integer()
    list(status="ok",total=n,page=p,pages=pages,columns=as.list(names(df)),rows=lapply(shown,function(i) list(row=i,values=unname(lapply(df,function(x) .clean_show(x[i]))))))
  },error=function(e){res$status<-422L;list(status="error",error=conditionMessage(e))})
},parsers="octet",serializer=plumber::serializer_json(auto_unbox=TRUE,na="null",digits=15))
api <- plumber::pr_post(api,"/excel/clean/summary",function(req,res,sheet="",stage="all") {
  tryCatch({id <- .studio_ref(req$body); if(!is.null(id))return(.v5_summary(id,sheet,stage)); df <- .analytics_read_workbook(req,sheet); q <- .studio_quality(df,collect_details=FALSE);list(status="ok",rows=nrow(df),columns=ncol(df),counts=q$counts,complete=TRUE)},error=function(e){res$status<-422L;list(status="error",error=conditionMessage(e))})
},parsers="octet",serializer=plumber::serializer_json(auto_unbox=TRUE,na="null",digits=15))
api <- plumber::pr_post(api,"/excel/clean/export",function(req,res,sheet="",format="xlsx") {
  tryCatch({
    if (!format %in% c("xlsx","csv")) stop("Choose Excel or CSV.")
    id <- .studio_ref(req$body)
    if(format=="csv" && !is.null(id)) return(list(status="ok",download_id=.studio_export(id,sheet)))
    df <- .analytics_read_workbook(req,sheet)
    if(format=="xlsx" && nrow(df)>1048575L) stop("Excel worksheet row limit exceeded. Export CSV instead.")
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


# Variable-first quality summaries. Inspect full columns, return only counts and a small page.
.clean_numeric_candidate <- function(name,x) {
  if (!is.character(x)) return(NULL)
  token <- tolower(gsub("[^a-z0-9]+","_",name))
  if (grepl("(^|_)(id|identifier|code|kod|postcode|zip|phone|telefon|account|akaun|year|tahun|date|tarikh|url|email|emel)(_|$)",token)) return(NULL)
  valid <- !.clean_missing(x)
  if (!any(valid)) return(NULL)
  number <- suppressWarnings(as.numeric(trimws(x)))
  numeric <- valid & is.finite(number)
  invalid <- valid & !is.finite(number)
  if (!any(numeric) || !any(invalid) || sum(numeric) / sum(valid) < .70) return(NULL)
  list(invalid=sum(invalid),numeric=sum(numeric),nonmissing=sum(valid))
}
api <- plumber::pr_post(api,"/excel/clean/inspect",function(req,res,sheet="") {
  tryCatch({
    df <- .analytics_read_workbook(req,sheet)
    items <- lapply(names(df),function(nm) {
      x <- df[[nm]]; candidate <- .clean_numeric_candidate(nm,x)
      list(column=nm,type=if(is.numeric(x)) "numeric" else if(inherits(x,"Date")) "date" else "categorical",
           missing=sum(.clean_missing(x)),total=length(x),invalid_numeric=if(is.null(candidate)) 0L else candidate$invalid,
           numeric_candidate=!is.null(candidate))
    })
    list(status="ok",columns=items,total_rows=nrow(df))
  },error=function(e){res$status<-422L;list(status="error",error=conditionMessage(e))})
},parsers="octet",serializer=plumber::serializer_json(auto_unbox=TRUE,na="null",digits=15))
api <- plumber::pr_post(api,"/excel/clean/inspect-rows",function(req,res,sheet="",column="",kind="missing",page="1") {
  tryCatch({
    df <- .analytics_read_workbook(req,sheet)
    if (!column %in% names(df)) stop("Select an existing variable.")
    if (!kind %in% c("missing","invalid_numeric")) stop("Invalid review type.")
    x <- df[[column]]
    if (kind=="missing") ids <- which(.clean_missing(x))
    else {
      if (is.null(.clean_numeric_candidate(column,x))) stop("No safe numeric-text candidate found.")
      ids <- which(!.clean_missing(x) & !is.finite(suppressWarnings(as.numeric(trimws(x)))))
    }
    pg <- suppressWarnings(as.integer(page))
    if (is.na(pg)||pg<1L) stop("Invalid page.")
    pages <- max(1L,ceiling(length(ids)/25L)); pg <- min(pg,pages)
    sel <- if(length(ids)) ids[seq.int((pg-1L)*25L+1L,min(length(ids),pg*25L))] else integer()
    list(status="ok",total=length(ids),page=pg,pages=pages,rows=lapply(sel,function(i) list(row=i,value=.clean_show(x[i]))))
  },error=function(e){res$status<-422L;list(status="error",error=conditionMessage(e))})
},parsers="octet",serializer=plumber::serializer_json(auto_unbox=TRUE,na="null",digits=15))


# Compact Find & Fix UI helpers. Only the selected 25 records are returned to the browser.
# All row identifiers refer to current worksheet order (excluding the header).
.ssv_as_list <- function(x) if(length(x)) as.list(x) else list()
.ssv_groups <- function(df) {
  if(nrow(df)<2L) return(list())
  codes <- lapply(df,function(x) match(x,unique(x)))
  keys <- do.call(paste,c(codes,sep="|"))
  groups <- split(seq_len(nrow(df)),factor(keys,levels=unique(keys)))
  Filter(function(v) length(v)>1L,groups)
}
.ssv_text_groups <- function(x) {
  if(!is.character(x)) return(list())
  good <- !.clean_missing(x)
  ids <- which(good)
  if(!length(ids)) return(list())
  distinct <- unique(x[ids]); nd <- tolower(trimws(distinct)); ambiguous <- unique(nd[duplicated(nd)])
  if(!length(ambiguous))return(list())
  norms <- tolower(trimws(x[ids]))
  keep <- norms %in% ambiguous; ids <- ids[keep]; norms <- norms[keep]
  groups <- split(ids,factor(norms,levels=unique(norms)))
  lapply(groups,function(g){
    variants <- table(x[g]); top <- names(variants)[which.max(variants)]
    list(rows=g,standard=trimws(top),variations=length(unique(x[g])))
  })
}
.ssv_outlier <- function(x,method="iqr",threshold=1.5) {
  empty <- list(ids=integer(),lo=NULL,hi=NULL,q1=NULL,q3=NULL,median=NULL,points=list())
  if(!is.numeric(x)||inherits(x,c("Date","POSIXt"))) return(empty)
  good <- which(is.finite(x));v <- x[good]
  if(length(v)<4L||length(unique(v))<2L) return(empty)
  q <- as.numeric(stats::quantile(v,c(.25,.75),names=FALSE)); med <- stats::median(v)
  if(method=="zscore") {
    sdv <- stats::sd(v); if(!is.finite(sdv)||sdv<=0) return(empty)
    lo <- mean(v)-threshold*sdv;hi <- mean(v)+threshold*sdv
  } else {
    spread <- diff(q); if(!is.finite(spread)||spread<=0) return(empty)
    lo <- q[1L]-threshold*spread;hi <- q[2L]+threshold*spread
  }
  ids <- which(is.finite(x)&(x<lo|x>hi))
  ordinary <- setdiff(good,ids)
  sample_rows <- function(a,n) if(length(a)>n) a[unique(as.integer(round(seq(1,length(a),length.out=n))))] else a
  shown <- sort(unique(c(sample_rows(ordinary,450L),sample_rows(ids,180L))))
  list(ids=ids,lo=lo,hi=hi,q1=q[1L],q3=q[2L],median=med,
       points=lapply(shown,function(i) list(row=i,value=as.numeric(x[i]),flagged=i %in% ids)))
}
.ssv_columns <- function(df) {
  result <- list()
  for(j in seq_along(df)){
    x <- df[[j]];nm <- names(df)[j];valid <- x[!.clean_missing(x)]
    issues <- character();peer <- ""
    if(!length(valid)) issues <- c(issues,"Entirely empty")
    else if(length(unique(valid))==1L) issues <- c(issues,"Constant")
    if(j>1L) for(k in seq_len(j-1L)) if(identical(x,df[[k]])) {
      issues <- c(issues,"Duplicate column");peer <- names(df)[k];break
    }
    if(length(issues))result[[length(result)+1L]] <- list(column=nm,kind=paste(issues,collapse=" / "),peer=peer,nonmissing=length(valid))
  }
  result
}
.ssv_smart <- function(df) {
  q <- .studio_quality(df,collect_details=FALSE)
  result <- list()
  for(r in q$smart_rules){
    if(r$flagged>0L)result[[length(result)+1L]] <- list(id=r$id,column=r$column,label=r$label,detail=paste(r$label,"—",r$reason),count=r$flagged)
  }
  # Also include conservative numeric-text candidates, even if they did not satisfy
  # the quality scanner's stricter heuristic.
  for(nm in names(df)){
    c <- .clean_numeric_candidate(nm,df[[nm]])
    if(!is.null(c)&&c$invalid>0L && !any(vapply(result,function(r) identical(r$column,nm)&&grepl("mixed number and text",r$label,fixed=TRUE),logical(1))))
      result[[length(result)+1L]] <- list(id=paste0("numeric_text:",nm),column=nm,label="Invalid numeric text",detail="Non-numeric text in a predominantly numeric column",count=c$invalid)
  }
  result
}
.ssv_rule <- function(df,column,op,value) {
  if(!column %in% names(df)) stop("Choose a valid rule variable.")
  if(!op %in% c("gt","lt","eq","ne","missing","notmissing"))stop("Unsupported rule condition.")
  x <- df[[column]];valid <- !.clean_missing(x)
  if(op=="missing")return(which(!valid))
  if(op=="notmissing")return(which(valid))
  if(is.numeric(x)&&!inherits(x,c("Date","POSIXt"))){
    n <- suppressWarnings(as.numeric(value));if(length(n)!=1L||!is.finite(n))stop("Enter a finite numeric rule value.")
    match <- switch(op,gt=x>n,lt=x<n,eq=x==n,ne=x!=n)
  }else{
    if(op %in% c("gt","lt"))stop("Greater/less conditions require a numeric column.")
    match <- if(op=="eq") as.character(x)==value else as.character(x)!=value
  }
  which(valid & !is.na(match) & match)
}
.ssv_issue_ids <- function(df,kind,column="",group="",rule_op="",rule_value="",method="iqr",threshold=1.5) {
  if(kind=="duplicates"){
    gs <- .ssv_groups(df);i <- suppressWarnings(as.integer(group));
    if(is.na(i)||i<1L||i>length(gs))stop("Select a duplicate group.")
    return(gs[[i]])
  }
  if(!column %in% names(df))stop("Select an existing variable.")
  x <- df[[column]]
  if(kind=="missing")return(which(.clean_missing(x)))
  if(kind=="outliers")return(.ssv_outlier(x,method,threshold)$ids)
  if(kind=="inconsistency"){
    gs <- .ssv_text_groups(x);i <- suppressWarnings(as.integer(group))
    if(is.na(i)||i<1L||i>length(gs))stop("Select a text group.")
    return(gs[[i]]$rows)
  }
  if(kind=="smart"){
    sr <- .ssv_smart(df);r <- Filter(function(z) identical(z$id,group)&&identical(z$column,column),sr)
    if(!length(r))stop("Selected Smart Validation rule is no longer available.")
    if(startsWith(group,"numeric_text:"))return(which(!.clean_missing(x)&!is.finite(suppressWarnings(as.numeric(trimws(as.character(x)))))))
    t <- list(type="smart",column=column,detail=r[[1L]]$detail)
    return(.studio_quality(df,target=t,collect_details=FALSE)$matched_rows)
  }
  if(kind=="custom")return(.ssv_rule(df,column,rule_op,rule_value))
  stop("Unsupported issue category.")
}
.ssv_stats <- function(df,column,kind="",group="",method="iqr",threshold=1.5) {
  x <- df[[column]]
  usable <- !.clean_missing(x)
  numeric <- is.numeric(x)&&!inherits(x,c("Date","POSIXt"))
  candidate <- if(is.character(x)) .clean_numeric_candidate(column,x) else NULL
  token <- tolower(gsub("[^a-z0-9]+","_",column))
  identifier <- grepl("(^|_)(id|identifier|code|kod|postcode|zip|phone|telefon|account|akaun|year|tahun|date|tarikh|url|email|emel)(_|$)",token)
  numberText <- if(is.character(x)&&!identifier) suppressWarnings(as.numeric(trimws(x))) else numeric()
  likelyNumeric <- length(numberText)>0L && sum(usable)>=3L && sum(usable & is.finite(numberText))/sum(usable)>=.8
  if(numeric || !is.null(candidate) || likelyNumeric){
    raw <- if(numeric) as.numeric(x) else suppressWarnings(as.numeric(trimws(x)))
    valid <- which(usable&is.finite(raw))
    if(kind=="outliers")valid <- setdiff(valid,.ssv_outlier(raw,method,threshold)$ids)
    v <- raw[valid];if(!length(v))return(list(type="numeric",whole=FALSE,reference_count=0L,suggestions=list()))
    distinct <- unique(v);counts <- tabulate(match(v,distinct),nbins=length(distinct))
    whole <- all(v==round(v));means <- mean(v);median <- stats::median(v)
    options <- list(list(key="median",value=median,usable=(!whole||median==round(median))),list(key="mean",value=means,usable=(!whole||means==round(means))))
    if(sum(counts==max(counts))==1L) options[[length(options)+1L]] <- list(key="mode",value=distinct[which.max(counts)],usable=TRUE)
    return(list(type="numeric",whole=whole,reference_count=length(v),suggestions=options))
  }
  if(is.character(x)||is.logical(x)){
    valueType <- if(is.logical(x))"logical" else "categorical"
    v <- as.character(x[usable]);if(!length(v))return(list(type=valueType,whole=FALSE,reference_count=0L,suggestions=list()))
    distinct <- unique(v);counts <- tabulate(match(v,distinct),nbins=length(distinct));options <- list()
    if(sum(counts==max(counts))==1L)options <- list(list(key="mode",value=distinct[which.max(counts)],usable=TRUE))
    return(list(type=valueType,whole=FALSE,reference_count=length(v),suggestions=options))
  }
  list(type="other",whole=FALSE,reference_count=0L,suggestions=list())
}
# Exact-value filters are evaluated against the full matching issue set before pagination.
.ssv_parse_filters <- function(raw,df) {
  if(is.character(raw) && (!nzchar(raw)||identical(raw,"{}")))return(list())
  if(is.list(raw)&&!length(raw))return(list())
  filters <- if(is.character(raw))jsonlite::fromJSON(raw,simplifyVector=FALSE) else raw
  if(!is.list(filters)||length(filters)>ncol(df)+1L)stop("Invalid table filters.")
  for(nm in names(filters)) {
    if(!nm %in% c(names(df),"Row","Column","Issue","Matching column"))stop("Invalid filter column.")
    vals <- filters[[nm]]
    if(!is.list(vals)||length(vals)>100L||any(vapply(vals,function(x)length(x)!=1L||!is.character(x)||nchar(x)>500L,logical(1))))stop("Invalid filter values.")
    filters[[nm]] <- unlist(vals,use.names=FALSE)
  }
  filters
}
.ssv_keys <- function(x)ifelse(is.na(x),"__MISSING__",paste0("v:",as.character(x)))
.ssv_filtered_ids <- function(df,ids,filters) {
  if(!length(filters)||!length(ids))return(ids)
  for(nm in names(filters)) {
    allowed <- filters[[nm]]
    if(!length(allowed))next
    vals <- if(nm=="Row") ids else if(nm %in% names(df))df[[nm]][ids] else next
    ids <- ids[.ssv_keys(vals) %in% allowed]
    if(!length(ids))break
  }
  ids
}
.ssv_page <- function(df,ids,p) {
  n <- length(ids);pages <- max(1L,ceiling(n/25L));p <- min(p,pages)
  shown <- if(n) ids[seq.int((p-1L)*25L+1L,min(p*25L,n))] else integer()
  list(total=n,page=p,pages=pages,columns=.ssv_as_list(names(df)),rows=lapply(shown,function(i)list(row=i,values=unname(lapply(df,function(x).clean_show(x[i]))))))
}
api <- plumber::pr_post(api,"/excel/clean/ui",function(req,res,sheet="",view="variables",kind="missing",column="",group="",page="1",rule_op="",rule_value="",method="iqr",threshold="1.5",focus="",filter_value="__ALL__",column_filters="{}",filter_column="",filter_search=""){
 tryCatch({
  id <- .studio_ref(req$body); if(!is.null(id))return(.v4_ui(id,sheet,view,kind,column,group,page,rule_op,rule_value,method,threshold,focus,filter_value,column_filters,filter_column,filter_search))
  df <- .analytics_read_workbook(req,sheet)
  p <- suppressWarnings(as.integer(page));t <- suppressWarnings(as.numeric(threshold))
  if(is.na(p)||p<1L||!method %in% c("iqr","zscore")||!is.finite(t)||t<=0||t>20)stop("Invalid review settings.")
  if(view=="variables"){
    if(kind=="duplicates"){
      gs <- .ssv_groups(df)
      groups <- lapply(seq_along(gs),function(i)list(id=i,count=length(gs[[i]]),extra=length(gs[[i]])-1L,first_row=gs[[i]][1L]))
      return(list(status="ok",total=length(gs),extra=sum(vapply(gs,function(g)length(g)-1L,integer(1)))))
    }
    if(kind=="redundancy")return(list(status="ok",columns=.ssv_columns(df)))
    if(kind=="smart")return(list(status="ok",rules=.ssv_smart(df)))
    if(kind=="custom")return(list(status="ok",columns=lapply(names(df),function(nm)list(column=nm,numeric=is.numeric(df[[nm]])))))
    result <- list()
    for(nm in names(df)){
      x <- df[[nm]];n <- switch(kind,missing=sum(.clean_missing(x)),outliers=length(.ssv_outlier(x,method,t)$ids),inconsistency=sum(vapply(.ssv_text_groups(x),function(z)length(z$rows),integer(1))),0L)
      if(n>0)result[[length(result)+1L]] <- list(column=nm,count=n,groups=if(kind=="inconsistency")length(.ssv_text_groups(x)) else 0L)
    }
    result <- result[order(vapply(result,function(z)-z$count,numeric(1)))]
    return(list(status="ok",variables=result))
  }
  if(view=="groups"){
    if(kind=="duplicates"){
      gs <- .ssv_groups(df);items <- lapply(seq_along(gs),function(i)list(id=i,count=length(gs[[i]]),first_row=gs[[i]][1L],last_row=tail(gs[[i]],1L)))
    } else if(kind=="inconsistency"){
      if(!column %in% names(df))stop("Choose a text variable.")
      gs <- .ssv_text_groups(df[[column]])
      items <- lapply(seq_along(gs),function(i)list(id=i,count=length(gs[[i]]$rows),variations=gs[[i]]$variations,standard=gs[[i]]$standard))
    }else stop("Choose a grouped issue category.")
    pages <- max(1L,ceiling(length(items)/20L));p <- min(p,pages)
    shown <- if(length(items))items[seq.int((p-1L)*20L+1L,min(length(items),p*20L))] else list()
    return(list(status="ok",total=length(items),page=p,pages=pages,groups=shown))
  }
  if(view=="group_plans"){
    if(kind=="inconsistency"){
      if(!column %in% names(df) || !is.character(df[[column]]))stop("Choose a text variable.")
      gs <- .ssv_text_groups(df[[column]])
      items <- lapply(seq_along(gs),function(i) list(id=i,count=length(gs[[i]]$rows),standard=gs[[i]]$standard,variations=gs[[i]]$variations,first_row=gs[[i]]$rows[1L]))
    } else if(kind=="duplicates"){
      gs <- .ssv_groups(df)
      items <- lapply(seq_along(gs),function(i) list(id=i,count=length(gs[[i]]),first_row=gs[[i]][1L],last_row=tail(gs[[i]],1L)))
    } else stop("Group plans are only available for duplicate rows and inconsistent text.")
    if(length(items)>20000L)stop("Too many groups for a single preview. Review groups individually.")
    return(list(status="ok",total=length(items),groups=items))
  }
  if(view=="filter_options"){
    filters <- .ssv_parse_filters(column_filters,df)
    if(kind=="redundancy" && filter_column %in% c("Column","Issue","Matching column")){
      issues <- .ssv_columns(df)
      raw <- vapply(issues,function(z) switch(filter_column,Column=z$column,Issue=z$kind,`Matching column`=z$peer),character(1))
      vals <- raw
    } else {
      if(!filter_column %in% c(names(df),"Row"))stop("Choose a valid filter column.")
      ids <- if(kind=="redundancy")seq_len(nrow(df)) else .ssv_issue_ids(df,kind,column,group,rule_op,rule_value,method,t)
      filters[[filter_column]] <- NULL
      ids <- .ssv_filtered_ids(df,ids,filters)
      vals <- if(filter_column=="Row")ids else df[[filter_column]][ids]
    }
    keys <- .ssv_keys(vals);freq <- sort(table(keys),decreasing=TRUE)
    if(nzchar(filter_search))freq <- freq[grepl(filter_search,ifelse(names(freq)=="__MISSING__","(Missing)",substring(names(freq),3L)),fixed=TRUE,ignore.case=TRUE)]
    total <- length(freq);freq <- head(freq,100L)
    options <- lapply(seq_along(freq),function(i)list(key=names(freq)[i],label=if(names(freq)[i]=="__MISSING__")"(Missing)" else substring(names(freq)[i],3L),count=as.integer(freq[i])))
    return(list(status="ok",options=options,truncated=total>100L))
  }
  # Read-only chart queries: full numeric population, paginated record drill-down.
  if(view=="chart"){
    if(!column %in% names(df))stop("Choose a numeric variable.")
    x <- df[[column]]
    if(!is.numeric(x)||inherits(x,c("Date","POSIXt")))stop("Choose a numeric variable.")
    good <- which(is.finite(x)); v <- x[good]
    k <- suppressWarnings(as.integer(filter_value))
    if(length(k)!=1L||is.na(k)||!k %in% c(6L,8L,12L,16L,20L))stop("Invalid histogram bin count.")
    o <- .ssv_outlier(x,method,t)
    if(!length(good))return(list(status="ok",total_valid=0L,bins=list(),plot=o,record=NULL))
    a <- min(v); b <- max(v)
    edges <- if(a==b)c(a,b) else unique(seq(a,b,length.out=k+1L))
    k <- length(edges)-1L
    ix <- if(a==b)rep.int(1L,length(v)) else findInterval(v,edges,rightmost.closed=TRUE,all.inside=TRUE)
    flag <- good %in% o$ids
    totals <- tabulate(ix,nbins=k); flagged <- tabulate(ix[flag],nbins=k)
    bins <- lapply(seq_len(k),function(j)list(index=j,lower=edges[j],upper=edges[j+1L],count=totals[j],flagged=flagged[j]))
    regular <- v[!flag]
    o$whiskerLow <- if(length(regular))min(regular) else a
    o$whiskerHigh <- if(length(regular))max(regular) else b
    o$min <- a; o$max <- b; o$totalRows <- nrow(df)
    o$totalValid <- length(good); o$totalFlagged <- length(o$ids)
    o$ids <- NULL
    chosen <- suppressWarnings(as.integer(group)); row <- suppressWarnings(as.integer(focus))
    ids <- integer()
    if(length(chosen)==1L&&!is.na(chosen)&&chosen>=1L&&chosen<=k)ids <- good[ix==chosen]
    if(length(row)==1L&&!is.na(row)&&row %in% good)ids <- row
    details <- .ssv_page(df,ids,p)
    details$rows <- lapply(details$rows,function(r){r$flagged <- r$row %in% good[flag];r})
    return(list(status="ok",total_valid=length(good),bins=bins,plot=o,record=details))
  }
  if(view=="records"){
    if(kind=="redundancy"){
      if(!column %in% names(df))stop("Select a valid column.")
      if(nzchar(group)&&(!group %in% names(df)||!identical(df[[column]],df[[group]])))stop("These columns are not identical across the entire worksheet.")
      z <- .ssv_page(df,.ssv_filtered_ids(df,seq_len(nrow(df)),.ssv_parse_filters(column_filters,df)),p)
      z$pair <- list(left=column,right=group,exact=nzchar(group))
      return(c(list(status="ok"),z))
    }
    ids <- .ssv_issue_ids(df,kind,column,group,rule_op,rule_value,method,t)
    if(kind=="smart" && column %in% names(df)) {
      original_ids <- ids
      raw <- df[[column]]
      keys <- ifelse(is.na(raw[original_ids]),"__MISSING__",paste0("v:",as.character(raw[original_ids])))
      freq <- table(keys)
      options <- lapply(names(freq),function(k)list(key=k,label=if(k=="__MISSING__")"Missing / NA" else substring(k,3L),count=as.integer(freq[[k]])))
      if(!identical(filter_value,"__ALL__"))ids <- original_ids[keys==filter_value]
    } else options <- list()
    ids <- .ssv_filtered_ids(df,ids,.ssv_parse_filters(column_filters,df))
    focusRow <- suppressWarnings(as.integer(focus))
    if(length(focusRow)==1L&&!is.na(focusRow)&&focusRow %in% ids)p <- ceiling(match(focusRow,ids)/25)
    z <- .ssv_page(df,ids,p)
    if(kind=="smart")z$value_options <- options
    if(kind=="outliers")z$plot <- .ssv_outlier(df[[column]],method,t)
    if(kind %in% c("missing","smart","outliers"))z$stats <- .ssv_stats(df,column,kind,group,method,t)
    if(kind=="inconsistency")z$standard <- .ssv_text_groups(df[[column]])[[as.integer(group)]]$standard
    return(c(list(status="ok"),z))
  }
  stop("Unknown review view.")
 },error=function(e){res$status<-422L;list(status="error",error=conditionMessage(e))})
},parsers="octet",serializer=plumber::serializer_json(auto_unbox=TRUE,na="null",digits=15))

.ssv_issue_plan <- function(df,action,column,replacement,row,source_value,ids_override=NULL) {
  obj <- jsonlite::fromJSON(source_value,simplifyVector=FALSE)
  if(!is.list(obj))stop("Invalid treatment request.")
  before <- nrow(df);before_cols <- ncol(df)
  if(action=="issue_groups_all"){
    kind <- if(is.null(obj$kind))"" else as.character(obj$kind)
    choices <- if(is.null(obj$choices))list() else obj$choices
    if(!is.list(choices))stop("Invalid group treatment choices.")
    if(kind=="duplicates"){
      gs <- .ssv_groups(df)
      if(!length(gs))stop("No duplicate groups remain.")
      if(length(choices)>length(gs))stop("Invalid duplicate group selections.")
      drop <- integer()
      for(i in seq_along(gs)){
        ids <- gs[[i]]; key <- as.character(i);choice <- choices[[key]]
        treatment <- if(is.null(choice))"first" else as.character(choice$method)
        if(!treatment %in% c("first","last","keep"))stop("Choose Keep First, Keep Last, or Keep All for each group.")
        if(treatment=="keep")next
        keep <- if(treatment=="last")tail(ids,1L) else ids[1L]
        drop <- c(drop,setdiff(ids,keep))
      }
      changes <- lapply(head(drop,20L),function(i)list(row=i,before="Duplicate record",after="Remove extra copy"))
      if(length(drop))df <- df[-drop,,drop=FALSE]
      return(list(data=df,report=list(status="ok",label="Review and resolve all duplicate groups",affected=length(drop),unit="rows",rows_before=before,rows_after=nrow(df),columns_before=before_cols,columns_after=ncol(df),changes=changes,preview_limit=20L)))
    }
    if(kind=="inconsistency"){
      if(!column %in% names(df)||!is.character(df[[column]]))stop("Choose a text variable.")
      gs <- .ssv_text_groups(df[[column]])
      if(!length(gs))stop("No text groups remain.")
      if(length(choices)>length(gs))stop("Invalid text group selections.")
      x <- df[[column]];z <- x
      for(i in seq_along(gs)){
        g <- gs[[i]];ids <- g$rows;choice <- choices[[as.character(i)]]
        treatment <- if(is.null(choice))"standard" else as.character(choice$method)
        if(!treatment %in% c("standard","trim","upper","lower","proper","custom","keep"))stop("Unsupported text group treatment.")
        if(treatment=="keep")next
        if(treatment=="custom"){
          v <- if(is.null(choice$value))"" else as.character(choice$value)
          if(length(v)!=1L||!nzchar(trimws(v)))stop("Enter a valid custom text value for group ",i)
          z[ids] <- v
        }else if(treatment=="standard")z[ids] <- g$standard
        else if(treatment=="trim")z[ids] <- trimws(x[ids])
        else if(treatment=="upper")z[ids] <- toupper(trimws(x[ids]))
        else if(treatment=="lower")z[ids] <- tolower(trimws(x[ids]))
        else if(treatment=="proper")z[ids] <- tools::toTitleCase(tolower(trimws(x[ids])))
      }
      changed <- which(xor(is.na(x),is.na(z)) | (!is.na(x)&!is.na(z)&x!=z))
      changes <- lapply(head(changed,20L),function(i)list(row=i,before=.clean_show(x[i]),after=.clean_show(z[i])))
      df[[column]] <- z
      return(list(data=df,report=list(status="ok",label=paste("Standardize all text groups in",column),affected=length(changed),unit="cells",rows_before=before,rows_after=nrow(df),columns_before=before_cols,columns_after=ncol(df),changes=changes,preview_limit=20L)))
    }
    stop("Unsupported grouped cleaning category.")
  }
  if(action=="duplicate_group"){
    gs <- .ssv_groups(df);g <- suppressWarnings(as.integer(obj$group))
    if(length(g)!=1L||is.na(g)||g<1L||g>length(gs))stop("Invalid duplicate group.")
    ids <- gs[[g]];keepMode <- if(is.null(obj$keep_mode)) "manual" else as.character(obj$keep_mode)
    keep <- if(keepMode=="first") ids[1L] else if(keepMode=="last") tail(ids,1L) else suppressWarnings(as.integer(obj$keep))
    if(length(keep)!=1L||is.na(keep)||!keep %in% ids)stop("Choose one record from this duplicate group to keep.")
    removing <- setdiff(ids,keep)
    changes <- lapply(head(removing,20L),function(i)list(row=i,before="Duplicate record",after="Remove duplicate row"))
    df <- df[-removing,,drop=FALSE]
    return(list(data=df,report=list(status="ok",label=paste("Remove extra duplicates in group",g),affected=length(removing),unit="rows",rows_before=before,rows_after=nrow(df),columns_before=before_cols,columns_after=ncol(df),changes=changes,preview_limit=20L)))
  }
  if(action=="issue_columns"){
    namesToDrop <- unique(unlist(obj$columns,use.names=FALSE))
    if(!length(namesToDrop)||any(!namesToDrop %in% names(df))||length(namesToDrop)>=ncol(df))stop("Choose a valid selection; at least one column must remain.")
    changes <- lapply(head(namesToDrop,20L),function(nm)list(row=0L,before=nm,after="Remove column"))
    df[namesToDrop] <- NULL
    return(list(data=df,report=list(status="ok",label="Remove selected columns",affected=length(namesToDrop),unit="columns",rows_before=before,rows_after=nrow(df),columns_before=before_cols,columns_after=ncol(df),changes=changes,preview_limit=20L)))
  }
  if(action!="issue_cells")stop("Unsupported cleaning action.")
  kind <- as.character(obj$kind);group <- if(is.null(obj$group))"" else as.character(obj$group)
  op <- if(is.null(obj$rule_op))"" else as.character(obj$rule_op)
  value <- if(is.null(obj$rule_value))"" else as.character(obj$rule_value)
  strategy <- as.character(obj$method)
  if(!strategy %in% c("missing","median","mean","mode","custom","standard","trim","upper","lower","proper"))stop("Invalid correction method.")
  if(!column %in% names(df))stop("Choose a valid variable.")
  ids <- if(is.null(ids_override)) .ssv_issue_ids(df,kind,column,group,op,value) else ids_override
  if(is.null(ids_override) && kind=="smart" && !is.null(obj$value_filter) && !identical(obj$value_filter,"__ALL__")) {
    k <- as.character(obj$value_filter)
    raw <- df[[column]][ids]
    values <- ifelse(is.na(raw),"__MISSING__",paste0("v:",as.character(raw)))
    ids <- ids[values==k]
  }
  if(is.null(ids_override) && !is.null(obj$column_filters))ids <- .ssv_filtered_ids(df,ids,.ssv_parse_filters(obj$column_filters,df))
  if(identical(obj$scope,"selected")){
    chosen <- .clean_rows(row,nrow(df));if(any(!chosen %in% ids))stop("Selected rows no longer match this issue. Refresh the review.")
    ids <- chosen
  } else if(!identical(obj$scope,"all"))stop("Choose selected or all affected cells.")
  if(!length(ids))stop("No matching cells remain. Refresh the review.")
  x <- df[[column]];z <- x
  if(strategy=="missing")z[ids] <- NA
  else if(strategy %in% c("median","mean","mode")){
    s <- .ssv_stats(df,column,kind,group)
    opt <- Filter(function(t)identical(t$key,strategy),s$suggestions)
    if(!length(opt)||!isTRUE(opt[[1L]]$usable))stop("This statistical replacement is unavailable for the selected variable.")
    v <- opt[[1L]]$value
    z[ids] <- .clean_cast(as.character(v),x)
  } else if(strategy=="custom")z[ids] <- .clean_cast(replacement,x)
  else if(strategy %in% c("standard","trim","upper","lower","proper")){
    if(kind!="inconsistency"||!is.character(x))stop("Text standardization requires an inconsistent text group.")
    text <- switch(strategy,standard=.ssv_text_groups(x)[[as.integer(group)]]$standard,trim=trimws(x[ids]),upper=toupper(trimws(x[ids])),lower=tolower(trimws(x[ids])),proper=tools::toTitleCase(tolower(trimws(x[ids]))))
    z[ids] <- text
  }
  different <- xor(is.na(x),is.na(z)) | (!is.na(x)&!is.na(z)&as.character(x)!=as.character(z))
  changed <- which(different);changes <- lapply(head(changed,20L),function(i)list(row=i,before=.clean_show(x[i]),after=.clean_show(z[i])))
  df[[column]] <- z
  list(data=df,report=list(status="ok",label=paste("Treat",kind,"values in",column),affected=length(changed),unit="cells",rows_before=before,rows_after=nrow(df),columns_before=before_cols,columns_after=ncol(df),changes=changes,preview_limit=20L))
}
