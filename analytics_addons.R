# OPTIONAL CONSOLIDATED ANALYTICS ENDPOINTS
# Source this file ONCE, before pr_run(...), after api is defined.
# Depends on plumber, readxl and MAX_UPLOAD_SIZE from 04_run_api.R.
# Does not modify any Excel workbook.

.analytics_read_workbook <- function(req, sheet) {
  upload <- req$body
  if (!is.raw(upload) || length(upload) == 0L) stop("No workbook was received.")
  if (length(upload) > MAX_UPLOAD_SIZE) stop("Workbook exceeds the configured upload limit.")
  sig <- as.integer(head(upload, 8L))
  xlsx <- length(sig) >= 4L && identical(sig[1:4], c(80L,75L,3L,4L))
  xls <- length(sig) >= 8L && identical(sig[1:8], c(208L,207L,17L,224L,161L,177L,26L,225L))
  if (!xlsx && !xls) stop("Unsupported Excel format.")
  path <- tempfile(fileext = if (xlsx) ".xlsx" else ".xls")
  on.exit(unlink(path), add = TRUE)
  writeBin(upload, path)
  sheets <- readxl::excel_sheets(path)
  if (!(sheet %in% sheets)) stop("Worksheet not found.")
  as.data.frame(readxl::read_excel(path, sheet = sheet, .name_repair = "unique"), check.names = FALSE)
}

.analytics_stat <- function(x) if (length(x)) as.numeric(x) else NULL

api <- plumber::pr_post(api, "/excel/advanced",
  function(req, res, sheet = "", x = "", y = "", bins = "20") {
    tryCatch({
      if (!nzchar(sheet)) stop("Select a worksheet.")
      frame <- .analytics_read_workbook(req, sheet)
      if (!x %in% names(frame)) stop("X column was not found.")
      if (!is.numeric(frame[[x]])) stop("X must be a numeric column.")
      if (!y %in% names(frame)) stop("Y column was not found.")
      if (!is.numeric(frame[[y]])) stop("Y must be a numeric column.")
      n_bins <- suppressWarnings(as.integer(bins))
      if (is.na(n_bins) || n_bins < 5L || n_bins > 80L) stop("Choose between 5 and 80 histogram bins.")
      a <- frame[[x]]; b <- frame[[y]]
      valid_x <- a[is.finite(a)]
      if (!length(valid_x)) stop("No finite numeric X observations.")
      if (length(unique(valid_x)) > 1L) {
        h <- hist(valid_x, breaks = n_bins, plot = FALSE)
        histogram <- lapply(seq_along(h$counts), function(i) list(
          lower = as.numeric(h$breaks[i]), upper = as.numeric(h$breaks[i + 1L]),
          count = as.integer(h$counts[i])
        ))
      } else {
        histogram <- list(list(lower = as.numeric(valid_x[1]), upper = as.numeric(valid_x[1]), count = as.integer(length(valid_x))))
      }
      complete <- is.finite(a) & is.finite(b)
      ax <- a[complete]; by <- b[complete]
      correlation <- NULL; regression <- NULL
      if (length(ax) >= 3L && length(unique(ax)) > 1L && length(unique(by)) > 1L) {
        correlation <- as.numeric(stats::cor(ax, by))
        fit <- stats::lm(by ~ ax)
        coef <- stats::coef(fit)
        regression <- list(intercept = as.numeric(coef[1]), slope = as.numeric(coef[2]), r_squared = as.numeric(summary(fit)$r.squared))
      }
      list(status = "ok", x = x, y = y, total_rows = nrow(frame),
           paired_rows = as.integer(sum(complete)),
           correlation = correlation, regression = regression, histogram = histogram,
           note = "Exploratory analysis of worksheet records; correlation does not establish causation.")
    }, error = function(e) {res$status <- 422L; list(status = "error", error = conditionMessage(e))})
  }, parsers = "octet", serializer = plumber::serializer_json(auto_unbox = TRUE, na = "null", digits = 10)
)

api <- plumber::pr_post(api, "/excel/relationships",
  function(req, res, sheet_left = "", sheet_right = "", key_left = "", key_right = "") {
    tryCatch({
      if (!nzchar(sheet_left) || !nzchar(sheet_right)) stop("Choose both worksheets.")
      if (!nzchar(key_left) || !nzchar(key_right)) stop("Choose both matching columns.")
      left <- .analytics_read_workbook(req, sheet_left)
      right <- .analytics_read_workbook(req, sheet_right)
      if (!key_left %in% names(left) || !key_right %in% names(right)) stop("A matching column was not found.")
      l <- as.character(left[[key_left]]); r <- as.character(right[[key_right]])
      l[is.na(left[[key_left]]) | !nzchar(trimws(l))] <- NA_character_
      r[is.na(right[[key_right]]) | !nzchar(trimws(r))] <- NA_character_
      lv <- l[!is.na(l)]; rv <- r[!is.na(r)]
      overlap <- intersect(unique(lv), unique(rv))
      list(status = "ok", sheet_left = sheet_left, sheet_right = sheet_right,
           left_rows = nrow(left), right_rows = nrow(right),
           left_unique_keys = length(unique(lv)), right_unique_keys = length(unique(rv)),
           left_duplicate_keys = sum(duplicated(lv)), right_duplicate_keys = sum(duplicated(rv)),
           matching_keys = length(overlap),
           matching_left_rows = sum(lv %in% overlap), matching_right_rows = sum(rv %in% overlap),
           note = "Relationship check only. This does not merge sheets or prove a one-to-many relationship.")
    }, error = function(e) {res$status <- 422L; list(status = "error", error = conditionMessage(e))})
  }, parsers = "octet", serializer = plumber::serializer_json(auto_unbox = TRUE, na = "null", digits = 10)
)
