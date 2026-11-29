# Generates synthetic files on disk, not in an R data.frame.
# Rscript backend/tests/generate_big_demo.R [rows] [all|csv|tsv|parquet]
args <- commandArgs(trailingOnly=TRUE)
n <- if(length(args)) suppressWarnings(as.numeric(args[1])) else 20000
format <- if(length(args)>1) tolower(args[2]) else "all"
if(length(n)!=1 || !is.finite(n) || n!=floor(n) || n<1000 || n>20000000) stop("Use 1,000 to 20,000,000 rows.")
if(!format %in% c("all","csv","tsv","parquet")) stop("Use all, csv, tsv or parquet.")
if(!requireNamespace("duckdb",quietly=TRUE) || !requireNamespace("DBI",quietly=TRUE)) stop("Run backend/setup.R first.")
dir <- file.path("Data","bigdata-tests")
dir.create(dir,recursive=TRUE,showWarnings=FALSE)
con <- DBI::dbConnect(duckdb::duckdb(),config=list(memory_limit="1GB",threads="2"))
tryCatch({
  query <- paste0("SELECT i+1 AS record_id, 'Occupation_' || lpad(CAST(i % 1000 AS VARCHAR),4,'0') AS occupation, ",
    "CASE WHEN (i+1) % 10=0 THEN NULL ELSE 1000+i%9000 END AS amount_rm, ",
    "repeat('X',200) AS description FROM range(",sprintf("%.0f",n),") t(i)")
  for(ext in if(format=="all") c("csv","tsv","parquet") else format){
    path <- file.path(dir,paste0("demo_",sprintf("%.0f",n),".",ext))
    if(file.exists(path)) stop("File already exists: ",path,". Remove it before regenerating.")
    options <- switch(ext,csv="FORMAT CSV, HEADER true",tsv="FORMAT CSV, HEADER true, DELIMITER '\t'",parquet="FORMAT PARQUET")
    DBI::dbExecute(con,paste0("COPY (",query,") TO ",as.character(DBI::dbQuoteString(con,file.path(normalizePath(dir,winslash="/",mustWork=TRUE),basename(path))))," (",options,")"))
    cat(path,": ",formatC(file.info(path)$size/1024^2,digits=2,format="f")," MiB\n",sep="")
  }
  cat("Expected: ",n," rows, 4 columns, 1,000 occupations, ",floor(n/10)," missing amount_rm values, no missing cells elsewhere.\n",sep="")
},finally=DBI::dbDisconnect(con,shutdown=TRUE))
