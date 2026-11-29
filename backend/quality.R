# Read-only diagnostics. Row numbers are data-record indices, not physical Excel rows.
.studio_quality <- function(df, method="iqr", threshold=1.5, key="", range_column="", minimum="", maximum="", target=NULL, collect_details=TRUE, check_duplicate_rows=TRUE) {
  matched_rows <- integer()
  types <- c("missing", "duplicates", "outliers", "redundancy", "inconsistency", "invalid", "smart")
  counts <- setNames(integer(length(types)), types)
  findings <- list(); cap <- 5000L
  plots <- list(); validation_plots <- list(); smart_plots <- list(); smart_rules <- list()
  plot_data <- function(v, flagged, lo, hi, center, column, rule) {
    valid <- which(is.finite(v)); ordinary <- setdiff(valid, flagged)
    sample_indices <- function(x, n) if(length(x) > n) x[unique(round(seq(1,length(x),length.out=n)))] else x
    shown <- sort(c(sample_indices(ordinary,400L),sample_indices(flagged,200L)))
    list(column=column, rule=rule, lower=if(is.finite(lo)) lo else NULL,
         upper=if(is.finite(hi)) hi else NULL, center=center,
         minimum=if(length(valid)) min(v[valid]) else NULL,
         maximum=if(length(valid)) max(v[valid]) else NULL,
         total=length(valid), flagged=length(flagged),
         points=lapply(shown,function(i) list(row=i,value=as.numeric(v[i]),flagged=i %in% flagged)))
  }
  add <- function(type, column, rows, values, detail) {
    if (!is.null(target) && identical(type,target$type) && (is.null(target$column) || identical(column,target$column)) && (is.null(target$detail) || identical(detail,target$detail))) matched_rows <<- union(matched_rows,rows[!is.na(rows)])
    n <- length(rows); counts[[type]] <<- counts[[type]] + n
    if (!collect_details) return(invisible(NULL))
    remaining <- cap - sum(vapply(findings, function(z) identical(z$type,type), logical(1)))
    if (n && remaining > 0L) for (i in seq_len(min(n,remaining))) {
      findings[[length(findings)+1L]] <<- list(type=type,column=column,row=as.integer(rows[i]),value=as.character(values[i]),detail=detail)
    }
  }
  # Suggestions are not confirmed rules. Every check runs on the full worksheet.
  suggest <- function(column, label, reason, rows, values, v=NULL, lo=-Inf, hi=Inf) {
    id <- paste0("rule_", length(smart_rules)+1L)
    smart_rules[[length(smart_rules)+1L]] <<- list(id=id,column=column,label=label,reason=reason,flagged=length(rows))
    add("smart",column,rows,values,paste(label, "—", reason))
    if (collect_details && !is.null(v) && length(rows)) {
      z <- plot_data(v,rows,lo,hi,NULL,column,"Suggested range")
      z$id <- id; z$rule_label <- label
      smart_plots[[length(smart_plots)+1L]] <<- z
    }
  }
  for (j in seq_along(df)) {
    nm <- names(df)[j]; v <- df[[j]]
    token <- gsub("[^a-z0-9]+", "_", tolower(nm))
    has <- function(pattern) grepl(paste0("(^|_)(",pattern,")(_|$)"),token)
    id_name <- has("id|identifier|uuid|recordid")
    if(id_name || is.character(v) || is.factor(v)){
      txt <- trimws(as.character(v)); good <- !is.na(v) & !is.na(txt) & nzchar(txt)
    }
    numeric_col <- is.numeric(v) && !inherits(v,c("Date","POSIXt"))
    change <- has("growth|change|difference|delta|net|balance|pertumbuhan|perubahan|beza|baki")
    if (numeric_col && !change && has("age|umur") && !has("group|band|kumpulan|category|kategori")) {
      ii <- which(is.finite(v)&v<0)
      suggest(nm,"Age is normally non-negative","Column name suggests age; confirm the meaning.",ii,v[ii],v,0,Inf)
    } else if (numeric_col && !change && has("population|penduduk|count|bilangan|quantity|kuantiti|employees|headcount") && !has("rate|kadar|density|kepadatan|percent|percentage|peratus|ratio|nisbah")) {
      ii <- which(is.finite(v)&v<0)
      suggest(nm,"Counts are normally non-negative","Column name suggests a count or population; confirm the definition.",ii,v[ii],v,0,Inf)
    }
    if (numeric_col && !change && has("share|proportion|percentage|percent|peratus") && !has("rate|kadar|index")) {
      ii <- which(is.finite(v)&(v<0|v>100))
      suggest(nm,"Check percentage scale","Assumes a percentage share on a 0–100 scale; this may not apply to your variable.",ii,v[ii],v,0,100)
    }
    if (numeric_col && has("year|tahun") && !has("age|umur|growth|change|duration|tempoh")) {
      ii <- which(is.finite(v)&(v!=floor(v)|v<1000|v>9999))
      suggest(nm,"Check four-digit years","Column name suggests a calendar year; other year encodings may be valid.",ii,v[ii],v,1000,9999)
    }
    # Identifier patterns do not establish that uniqueness is required.
    id_pattern <- !id_name && (is.character(v)||is.factor(v)) && sum(good)>=5L &&
      mean(grepl("^[A-Za-z]{1,8}[-_]?[0-9]{2,}$",txt[good]))>=.9 &&
      length(unique(txt[good]))/sum(good)>=.8
    if (id_name || id_pattern) {
      ii <- which(good & (duplicated(txt)|duplicated(txt,fromLast=TRUE)))
      suggest(nm,"Check repeated identifiers","Repeated values may be valid, especially for records measured over time.",ii,txt[ii])
    }
    if ((is.character(v)||is.factor(v)) && sum(good)>=3L) {
      numeric_like <- grepl("^[+-]?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)([eE][+-]?[0-9]+)?$",txt)
      iso_like <- grepl("^\\d{4}-\\d{2}-\\d{2}$",txt,perl=TRUE)
      if (!id_name && !id_pattern && mean(numeric_like[good])>=.8) {
        ii <- which(good & !numeric_like)
        suggest(nm,"Check mixed number and text values","Most nonblank values look numeric; text may be valid codes or entry errors.",ii,txt[ii])
      }
      if (mean(iso_like[good])>=.7 || (has("date|tarikh") && any(iso_like[good]))) {
        # Parse each distinct ISO candidate once, using the same R calendar parser.
        candidates <- which(good & iso_like); values <- unique(txt[candidates])
        parsed <- tryCatch(format(as.Date(values,format="%Y-%m-%d"),"%Y-%m-%d"),error=function(e)
          vapply(values,function(z) tryCatch({d<-as.Date(z,format="%Y-%m-%d"); if(is.na(d)) NA_character_ else format(d,"%Y-%m-%d")},error=function(e) NA_character_),character(1)))
        valid <- !is.na(parsed) & parsed==values
        ii <- which(good & (!iso_like | !(txt %in% values[valid])))
        suggest(nm,"Check date format","Most values look like YYYY-MM-DD, or the column name suggests dates. Other formats may be valid.",ii,txt[ii])
      }
      if (has("email|emel")) {
        ii <- which(good & !grepl("^[^[:space:]@]+@[^[:space:]@]+\\.[^[:space:]@]+$",txt))
        suggest(nm,"Check email-like format","Basic format check only; does not verify whether an address exists.",ii,txt[ii])
      }
    }
  }
  if(check_duplicate_rows) { dup <- which(duplicated(df)); add("duplicates", "All columns", dup, rep("Repeated record",length(dup)), "Exact duplicate after first occurrence") }
  if (nzchar(key)) {
    if (!key %in% names(df)) stop("Key column not found.")
    v <- df[[key]]; good <- !is.na(v) & nzchar(trimws(as.character(v)))
    ii <- which(good & (duplicated(v) | duplicated(v,fromLast=TRUE)))
    add("invalid",key,ii,v[ii],"Repeated selected identifier — verify whether uniqueness is required")
  }
  if (nzchar(range_column)) {
    if (!range_column %in% names(df) || !is.numeric(df[[range_column]])) stop("Choose a numeric range column.")
    lo <- if (nzchar(minimum)) suppressWarnings(as.numeric(minimum)) else -Inf
    hi <- if (nzchar(maximum)) suppressWarnings(as.numeric(maximum)) else Inf
    if (is.na(lo) || is.na(hi) || lo>hi || (nzchar(minimum)&&!is.finite(lo)) || (nzchar(maximum)&&!is.finite(hi))) stop("Invalid range limits.")
    v <- df[[range_column]]; ii <- which(is.finite(v) & (v<lo | v>hi))
    add("invalid",range_column,ii,v[ii],"Outside your allowed range")
    if (collect_details) validation_plots[[1L]] <- plot_data(v,ii,lo,hi,NULL,range_column,"Allowed range")
  }
  for (j in seq_along(df)) {
    nm <- names(df)[j]; v <- df[[j]]
    # Native numeric/logical values cannot be whitespace-only strings.
    if((is.numeric(v) || is.logical(v)) && !inherits(v,c("Date","POSIXt"))){
      missing <- is.na(v)
    }else{
      txt <- as.character(v); missing <- is.na(v) | (!is.na(txt) & !nzchar(trimws(txt)))
    }
    ii <- which(missing); add("missing",nm,ii,rep("Missing / blank",length(ii)),"Missing or whitespace-only cell")
    good <- v[!missing]
    if (length(good) && length(unique(good))==1L) add("redundancy",nm,NA_integer_,"Constant column","One distinct nonmissing value; review usefulness")
    if (!length(good)) add("redundancy",nm,NA_integer_,"Empty column","No nonmissing values")
    if (j>1L) for (k in seq_len(j-1L)) if (identical(v,df[[k]])) {add("redundancy",nm,NA_integer_,names(df)[k],"Identical to this earlier column"); break}
    if (is.character(v) || is.factor(v)) {
      distinct <- unique(txt[!missing]); nd <- tolower(trimws(distinct)); ambiguous <- unique(nd[duplicated(nd)])
      ii <- if(length(ambiguous)) which(!missing & tolower(trimws(txt)) %in% ambiguous) else integer()
      add("inconsistency",nm,ii,txt[ii],"Case / outer-space variants of the same text")
    }
    if (is.numeric(v) && !inherits(v,c("Date","POSIXt"))) {
      ii <- which(!is.na(v) & !is.finite(v)); add("invalid",nm,ii,v[ii],"Non-finite numeric value")
      x <- v[is.finite(v)]
      if (length(x)>=4L && min(x)!=max(x)) {
        if (method=="iqr") {
          q <- quantile(x,c(.25,.75),names=FALSE); spread <- diff(q)
          if(spread<=0) next
          lo <- q[1]-threshold*spread; hi <- q[2]+threshold*spread; center <- if(collect_details) median(x) else NULL
        } else {
          sdx <- sd(x); if(!is.finite(sdx)||sdx<=0) next
          center <- mean(x); lo <- center-threshold*sdx; hi <- center+threshold*sdx
        }
        ii <- which(is.finite(v)&(v<lo|v>hi))
        add("outliers",nm,ii,v[ii],"Unusually low or high compared with other values in this column")
        if(collect_details && length(ii)) plots[[length(plots)+1L]] <- plot_data(v,ii,lo,hi,center,nm,"Expected range")
      }
    }
  }
  list(status="ok", matched_rows=if(is.null(target)) NULL else sort(as.integer(matched_rows)), total_rows=nrow(df), counts=as.list(counts), findings=findings, limit=cap, plots=plots, validation_plots=validation_plots, smart_plots=smart_plots, smart_rules=smart_rules, columns=lapply(names(df),function(nm) list(name=nm,numeric=is.numeric(df[[nm]]) && !inherits(df[[nm]],c("Date","POSIXt")))))
}
api <- plumber::pr_post(api,"/excel/quality",function(req,res,sheet="",method="iqr",threshold="1.5",key="",range_column="",minimum="",maximum="") {
  tryCatch({
    t <- suppressWarnings(as.numeric(threshold)); if (!method %in% c("iqr","zscore") || length(t)!=1L || !is.finite(t) || t<=0 || t>20) stop("Invalid outlier settings.")
    df <- .analytics_read_workbook(req,sheet)
    .studio_quality(df,method,t,key,range_column,minimum,maximum)
  },error=function(e){res$status<-422L;list(status="error",error=conditionMessage(e))})
},parsers="octet",serializer=plumber::serializer_json(auto_unbox=TRUE,na="null",digits=12))
