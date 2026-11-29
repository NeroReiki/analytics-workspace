# Unified import helpers. Never execute macros or alter the original file.
.studio_format <- function(upload) {
  if (!is.null(.studio_ref(upload))) return(".ref")
  sig <- as.integer(head(upload, 8L))
  if (length(sig) >= 4L && identical(sig[1:4], c(80L,75L,3L,4L))) return(".xlsx")
  if (length(sig) >= 8L && identical(sig[1:8], c(208L,207L,17L,224L,161L,177L,26L,225L))) return(".xls")
  # Accept UTF-8 text (including BOM), reject binary data and invalid encoding.
  if (!length(upload) || any(upload == as.raw(0))) return(NULL)
  txt <- rawToChar(upload)
  if (!validUTF8(txt) || grepl("[\x01-\x08\x0b\x0c\x0e-\x1f]", txt, perl=TRUE)) return(NULL)
  if (grepl("^\\s*(<!DOCTYPE|<html|<\\?xml|%PDF)", sub("^\ufeff", "", txt), ignore.case=TRUE, perl=TRUE)) return(NULL)
  ".txt"
}
.studio_delim <- function(path) {
  # Count delimiters in the first logical record, ignoring quoted fields.
  lines <- readLines(path, n=100L, warn=FALSE, encoding="UTF-8")
  lines <- sub("^\ufeff", "", lines)
  lines <- lines[nzchar(trimws(lines))]
  if (!length(lines)) stop("The text dataset is empty.")
  counts <- c(","=0L, "\t"=0L, ";"=0L)
  quoted <- FALSE
  for (line in lines) {
    chars <- strsplit(line, "", fixed=TRUE)[[1]]
    for (ch in chars) {
      if (ch == '"') quoted <- !quoted
      else if (!quoted && ch %in% names(counts)) counts[ch] <- counts[ch]+1L
    }
    if (!quoted) break
  }
  names(counts)[which.max(counts)]
}
.studio_read <- function(path, sheet=NULL, .name_repair="unique") {
  id <- .studio_path_id(path)
  if (!is.null(id)) return(.studio_load(id,sheet))
  if (!endsWith(path, ".txt")) return(readxl::read_excel(path, sheet=sheet, .name_repair=.name_repair, trim_ws=FALSE))
  .studio_read_text(path,.name_repair)
}
.studio_read_text <- function(path,.name_repair="unique") {
  result <- readr::read_delim(path, delim=.studio_delim(path),
    name_repair=.name_repair, show_col_types=FALSE, progress=FALSE,
    guess_max=Inf, na=c(""), locale=readr::locale(encoding="UTF-8"),
    trim_ws=FALSE, skip_empty_rows=FALSE)
  issues <- readr::problems(result)
  if (nrow(issues)) stop("Delimited file has parsing problems. First issue at row ", issues$row[1], ", column ", issues$col[1], ". Review the source file.")
  if (!ncol(result)) stop("No columns found.")
  result
}
.studio_sheets <- function(path) {
  id <- .studio_path_id(path)
  if (!is.null(id)) return(.studio_meta(id)$sheets)
  if (!endsWith(path, ".txt")) return(readxl::excel_sheets(path))
  .studio_read(path)
  "Data"
}
