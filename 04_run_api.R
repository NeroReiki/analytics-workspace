
# ============================================================
# DOMESTIC TOURISM ANALYTICS PLATFORM
# R BACKEND API
#
# Features:
# 1. API health check
# 2. Existing DTS data profiling
# 3. General Excel worksheet detection
# 4. Excel file validation
# ============================================================

suppressPackageStartupMessages({
  library(plumber)
  library(readxl)
})

# ============================================================
# 1. PROJECT DIRECTORY
# ============================================================

args <- commandArgs(trailingOnly = FALSE)

script_arg <- grep(
  "^--file=",
  args,
  value = TRUE
)

project_folder <- if (length(script_arg)) {

  dirname(
    normalizePath(
      sub("^--file=", "", script_arg[1]),
      mustWork = TRUE
    )
  )

} else {

  getwd()

}

# ============================================================
# 2. LOAD EXISTING DTS PROFILING FUNCTION
# ============================================================

source(
  file.path(
    project_folder,
    "03_profile_data.R"
  ),
  local = TRUE,
  encoding = "UTF-8"
)

# ============================================================
# 3. API SETTINGS
# ============================================================

MAX_UPLOAD_SIZE <- 20 * 1024 * 1024

api <- pr()

# ============================================================
# 4. HEALTH CHECK
# ============================================================

api <- pr_get(
  api,
  "/health",

  function() {

    list(
      status = "ok",
      message = "DTS R API is running",
      r_version = R.version.string
    )

  },

  serializer = serializer_json(
    auto_unbox = TRUE
  )
)

# ============================================================
# 5. EXISTING DOMESTIC TOURISM PROFILING
#
# IMPORTANT:
# This endpoint is preserved for the DTS dashboard.
# ============================================================

api <- pr_post(
  api,
  "/profile",

  function(req, res) {

    upload <- req$body

    if (
      !is.raw(upload) ||
      length(upload) == 0L
    ) {

      res$status <- 400L

      return(
        list(
          error = "No workbook was received."
        )
      )

    }

    if (
      length(upload) > MAX_UPLOAD_SIZE
    ) {

      res$status <- 413L

      return(
        list(
          error = "The maximum upload size is 20 MB."
        )
      )

    }

    temp_file <- tempfile(
      fileext = ".xlsx"
    )

    on.exit(
      unlink(temp_file),
      add = TRUE
    )

    tryCatch({

      writeBin(
        upload,
        temp_file
      )

      # Existing profiling function
      result <- profile_dts(
        temp_file
      )

      list(

        status = "ok",

        totals = list(

          records = sum(
            result$Ringkasan$jumlah_rekod
          ),

          review = nrow(
            result$Isu_Nilai
          ),

          duplicate_rows = nrow(
            result$Pendua
          )

        ),

        tables = list(

          Summary =
            result$Ringkasan,

          Descriptive_statistics =
            result$Statistik_Deskriptif,

          Value_issues =
            result$Isu_Nilai,

          Duplicate_rows =
            result$Pendua,

          Source_checks =
            result$Semakan_Sumber

        )

      )

    }, error = function(e) {

      res$status <- 422L

      list(
        error = paste(
          "The workbook could not be profiled.",
          conditionMessage(e)
        )
      )

    })

  },

  parsers = "octet",

  serializer = serializer_json(
    auto_unbox = TRUE,
    dataframe = "rows",
    na = "null",
    digits = 10
  )
)

# ============================================================
# 6. GENERAL EXCEL WORKSHEET DETECTION
#
# NEW FEATURE
#
# Endpoint:
# POST /excel/sheets
#
# Accepts:
# Raw Excel workbook (.xlsx or .xls)
#
# Returns:
# - Workbook type
# - Worksheet names
# - Total worksheets
# ============================================================

api <- pr_post(
  api,
  "/excel/sheets",

  function(req, res) {

    upload <- req$body

    # --------------------------------------------------------
    # Validate uploaded file
    # --------------------------------------------------------

    if (
      !is.raw(upload) ||
      length(upload) == 0L
    ) {

      res$status <- 400L

      return(
        list(
          status = "error",
          message = "No Excel workbook was received."
        )
      )

    }

    if (
      length(upload) > MAX_UPLOAD_SIZE
    ) {

      res$status <- 413L

      return(
        list(
          status = "error",
          message = "The maximum upload size is 20 MB."
        )
      )

    }

    # --------------------------------------------------------
    # Detect Excel file format from file signature
    # --------------------------------------------------------

    signature <- as.integer(
      head(upload, 8L)
    )

    is_xlsx <- (
      length(signature) >= 4L &&
      identical(
        signature[1:4],
        c(80L, 75L, 3L, 4L)
      )
    )

    is_xls <- (
      length(signature) >= 8L &&
      identical(
        signature[1:8],
        c(
          208L, 207L, 17L, 224L,
          161L, 177L, 26L, 225L
        )
      )
    )

    if (!is_xlsx && !is_xls) {

      res$status <- 400L

      return(
        list(
          status = "error",
          message = "Unsupported file format. Upload a valid .xlsx or .xls workbook."
        )
      )

    }

    extension <- if (is_xlsx) {
      ".xlsx"
    } else {
      ".xls"
    }

    # --------------------------------------------------------
    # Create temporary workbook
    # --------------------------------------------------------

    temp_file <- tempfile(
      fileext = extension
    )

    on.exit(
      unlink(temp_file),
      add = TRUE
    )

    # --------------------------------------------------------
    # Read worksheets
    # --------------------------------------------------------

    tryCatch({

      writeBin(
        upload,
        temp_file
      )

      worksheets <- readxl::excel_sheets(
        temp_file
      )

      list(

        status = "ok",

        message = "Workbook detected successfully.",

        file_type = extension,

        total_sheets = length(
          worksheets
        ),

        worksheets = unname(
          worksheets
        )

      )

    }, error = function(e) {

      res$status <- 422L

      list(
        status = "error",
        message = paste(
          "Unable to read Excel workbook:",
          conditionMessage(e)
        )
      )

    })

  },

  parsers = "octet",

  serializer = serializer_json(
    auto_unbox = TRUE,
    dataframe = "rows",
    na = "null",
    digits = 10
  )
)


# ============================================================
# GENERAL EXCEL WORKSHEET PREVIEW
#
# Endpoint: POST /excel/preview?sheet=Sheet1
#
# Accepts:
# Raw Excel workbook bytes
#
# Returns:
# Dataset summary, column information, first 20 rows
# ============================================================

api <- pr_post(
  api,
  "/excel/preview",

  function(req, res, sheet = NULL) {

    upload <- req$body

    # Validate upload
    if (!is.raw(upload) || length(upload) == 0L) {
      res$status <- 400L
      return(list(error = "No workbook received."))
    }

    if (length(upload) > MAX_UPLOAD_SIZE) {
      res$status <- 413L
      return(list(error = "Maximum upload size is 20 MB."))
    }

    # Detect Excel format
    signature <- as.integer(head(upload, 8L))

    is_xlsx <- (
      length(signature) >= 4L &&
      identical(signature[1:4], c(80L, 75L, 3L, 4L))
    )

    is_xls <- (
      length(signature) >= 8L &&
      identical(
        signature[1:8],
        c(208L, 207L, 17L, 224L,
          161L, 177L, 26L, 225L)
      )
    )

    if (!is_xlsx && !is_xls) {
      res$status <- 400L
      return(list(error = "Invalid Excel file format."))
    }

    ext <- if (is_xlsx) ".xlsx" else ".xls"

    temp_file <- tempfile(fileext = ext)
    on.exit(unlink(temp_file), add = TRUE)

    tryCatch({

      writeBin(upload, temp_file)

      # Discover worksheets
      available_sheets <- readxl::excel_sheets(temp_file)

      if (length(available_sheets) == 0L) {
        stop("The workbook has no readable worksheets.")
      }

      # Default to the first sheet
      if (is.null(sheet) || !nzchar(sheet)) {
        sheet <- available_sheets[1]
      }

      if (!sheet %in% available_sheets) {
        res$status <- 400L
        return(list(
          error = "Worksheet not found.",
          available_sheets = available_sheets
        ))
      }

      # Read selected worksheet
      df <- as.data.frame(
        readxl::read_excel(
          temp_file,
          sheet = sheet,
          .name_repair = "unique"
        ),
        check.names = FALSE
      )

      # Identify column data type
      get_column_type <- function(x) {

        if (inherits(x, c("POSIXct", "Date"))) {
          return("date")
        }

        if (is.numeric(x)) {
          return("numeric")
        }

        if (is.logical(x)) {
          return("logical")
        }

        return("categorical")
      }

      # Generate column profile
      column_profiles <- lapply(
        names(df),
        function(column_name) {

          x <- df[[column_name]]

          list(
            name = column_name,
            type = get_column_type(x),
            missing = sum(is.na(x)),
            unique = length(unique(x[!is.na(x)]))
          )
        }
      )

      # Dataset overview
      total_rows <- nrow(df)
      total_columns <- ncol(df)

      missing_cells <- sum(is.na(df))

      duplicate_rows <- sum(duplicated(df))

      # First 20 rows for frontend preview
      preview <- head(df, 20L)

      # Convert dates to readable strings
      for (col in names(preview)) {

        if (inherits(preview[[col]], "POSIXct")) {
          preview[[col]] <- format(
            preview[[col]],
            "%Y-%m-%d %H:%M:%S"
          )
        } else if (inherits(preview[[col]], "Date")) {
          preview[[col]] <- as.character(preview[[col]])
        }
      }

      list(
        status = "ok",

        selected_sheet = sheet,

        available_sheets = available_sheets,

        summary = list(
          total_rows = total_rows,
          total_columns = total_columns,
          missing_cells = missing_cells,
          duplicate_rows = duplicate_rows
        ),

        columns = column_profiles,

        preview = preview
      )

    }, error = function(e) {

      res$status <- 422L

      list(
        error = paste(
          "Unable to preview worksheet:",
          conditionMessage(e)
        )
      )

    })
  },

  parsers = "octet",

  serializer = serializer_json(
    auto_unbox = TRUE,
    dataframe = "rows",
    na = "null",
    digits = 10
  )
)


# ============================================================
# GENERAL EXCEL DESCRIPTIVE ANALYSIS
#
# Endpoint:
# POST /excel/analyze?sheet=Sheet1
#
# Automatically analyzes numeric, categorical,
# logical and date columns.
# ============================================================

api <- pr_post(
  api,
  "/excel/analyze",

  function(req, res, sheet = NULL) {

    upload <- req$body

    # --------------------------------------------------------
    # 1. VALIDATE UPLOAD
    # --------------------------------------------------------

    if (!is.raw(upload) || length(upload) == 0L) {
      res$status <- 400L
      return(list(error = "No workbook received."))
    }

    if (length(upload) > MAX_UPLOAD_SIZE) {
      res$status <- 413L
      return(list(error = "Maximum upload size is 20 MB."))
    }

    signature <- as.integer(head(upload, 8L))

    is_xlsx <- (
      length(signature) >= 4L &&
      identical(signature[1:4], c(80L, 75L, 3L, 4L))
    )

    is_xls <- (
      length(signature) >= 8L &&
      identical(
        signature[1:8],
        c(208L, 207L, 17L, 224L,
          161L, 177L, 26L, 225L)
      )
    )

    if (!is_xlsx && !is_xls) {
      res$status <- 400L
      return(list(error = "Invalid Excel workbook."))
    }

    extension <- if (is_xlsx) ".xlsx" else ".xls"

    temp_file <- tempfile(fileext = extension)
    on.exit(unlink(temp_file), add = TRUE)

    tryCatch({

      writeBin(upload, temp_file)

      # ------------------------------------------------------
      # 2. SELECT WORKSHEET
      # ------------------------------------------------------

      sheets <- readxl::excel_sheets(temp_file)

      if (length(sheets) == 0L) {
        stop("No worksheets were found.")
      }

      if (is.null(sheet) || !nzchar(sheet)) {
        sheet <- sheets[1]
      }

      if (!sheet %in% sheets) {
        res$status <- 400L
        return(list(
          error = "Worksheet not found.",
          available_sheets = sheets
        ))
      }

      df <- as.data.frame(
        readxl::read_excel(
          temp_file,
          sheet = sheet,
          .name_repair = "unique"
        ),
        check.names = FALSE
      )

      total_rows <- nrow(df)
      total_columns <- ncol(df)
      total_cells <- total_rows * total_columns

      # ------------------------------------------------------
      # 3. DETECT COLUMN TYPES
      # ------------------------------------------------------

      detect_type <- function(x) {

        if (inherits(x, c("Date", "POSIXct"))) {
          return("date")
        }

        if (is.numeric(x)) {
          return("numeric")
        }

        if (is.logical(x)) {
          return("logical")
        }

        return("categorical")
      }

      column_types <- vapply(
        df,
        detect_type,
        character(1)
      )

      # ------------------------------------------------------
      # 4. DATASET OVERVIEW
      # ------------------------------------------------------

      missing_cells <- sum(is.na(df))

      completeness <- if (total_cells > 0) {
        round(
          100 * (total_cells - missing_cells) /
            total_cells,
          2
        )
      } else {
        100
      }

      duplicate_rows <- sum(duplicated(df))

      overview <- list(
        total_rows = total_rows,
        total_columns = total_columns,
        total_cells = total_cells,
        missing_cells = missing_cells,
        duplicate_rows = duplicate_rows,
        completeness_percent = completeness,
        numeric_columns = sum(column_types == "numeric"),
        categorical_columns = sum(
          column_types == "categorical"
        ),
        date_columns = sum(column_types == "date"),
        logical_columns = sum(column_types == "logical")
      )

      # ------------------------------------------------------
      # 5. NUMERICAL STATISTICS
      # ------------------------------------------------------

      numeric_names <- names(
        column_types[column_types == "numeric"]
      )

      numeric_statistics <- lapply(
        numeric_names,
        function(name) {

          x <- df[[name]]

          # Exclude missing and non-finite values
          valid <- x[is.finite(x)]

          count <- length(valid)
          missing <- sum(is.na(x))
          zeros <- sum(x == 0, na.rm = TRUE)

          if (count == 0L) {

            return(list(
              column = name,
              count = 0L,
              missing = missing,
              zeros = zeros,
              mean = NULL,
              median = NULL,
              standard_deviation = NULL,
              minimum = NULL,
              maximum = NULL,
              q1 = NULL,
              q3 = NULL,
              sum = NULL
            ))
          }

          quantiles <- stats::quantile(
            valid,
            probs = c(0.25, 0.75),
            names = FALSE
          )

          list(
            column = name,
            count = count,
            missing = missing,
            zeros = zeros,
            mean = mean(valid),
            median = stats::median(valid),
            standard_deviation = if (count > 1L) {
              stats::sd(valid)
            } else {
              NULL
            },
            minimum = min(valid),
            maximum = max(valid),
            q1 = unname(quantiles[1]),
            q3 = unname(quantiles[2]),
            sum = sum(valid)
          )
        }
      )

      # ------------------------------------------------------
      # 6. CATEGORICAL STATISTICS
      # ------------------------------------------------------

      categorical_names <- names(
        column_types[
          column_types %in% c("categorical", "logical")
        ]
      )

      categorical_statistics <- lapply(
        categorical_names,
        function(name) {

          x <- df[[name]]
          valid <- as.character(x[!is.na(x)])

          frequency <- sort(
            table(valid),
            decreasing = TRUE
          )

          top_frequency <- frequency

          top_values <- lapply(
            seq_along(top_frequency),
            function(i) {

              list(
                value = names(top_frequency)[i],
                count = as.integer(top_frequency[i]),
                percentage = if (length(valid) > 0L) {
                  round(
                    100 * as.integer(top_frequency[i]) /
                      length(valid),
                    2
                  )
                } else {
                  0
                }
              )
            }
          )

          list(
            column = name,
            unique_values = length(unique(valid)),
            missing = sum(is.na(x)),
            top_values = top_values
          )
        }
      )

      # ------------------------------------------------------
      # 7. DATE STATISTICS
      # ------------------------------------------------------

      date_names <- names(
        column_types[column_types == "date"]
      )

      date_statistics <- lapply(
        date_names,
        function(name) {

          x <- df[[name]]
          valid <- x[!is.na(x)]

          list(
            column = name,
            count = length(valid),
            missing = sum(is.na(x)),
            earliest = if (length(valid) > 0L) {
              as.character(min(valid))
            } else {
              NULL
            },
            latest = if (length(valid) > 0L) {
              as.character(max(valid))
            } else {
              NULL
            }
          )
        }
      )

      # ------------------------------------------------------
      # 8. COLUMN QUALITY REPORT
      # ------------------------------------------------------

      column_quality <- lapply(
        names(df),
        function(name) {

          x <- df[[name]]

          missing <- sum(is.na(x))

          list(
            column = name,
            type = unname(column_types[name]),
            total_rows = total_rows,
            missing = missing,
            missing_percent = if (total_rows > 0L) {
              round(100 * missing / total_rows, 2)
            } else {
              0
            },
            unique_values = length(
              unique(x[!is.na(x)])
            )
          )
        }
      )

      # ------------------------------------------------------
      # 9. RETURN ANALYSIS RESULTS
      # ------------------------------------------------------

      list(
        status = "ok",
        selected_sheet = sheet,
        available_sheets = unname(sheets),
        overview = overview,
        numerical_statistics = numeric_statistics,
        categorical_statistics = categorical_statistics,
        date_statistics = date_statistics,
        column_quality = column_quality
      )

    }, error = function(e) {

      res$status <- 422L

      list(
        status = "error",
        message = paste(
          "Unable to analyze worksheet:",
          conditionMessage(e)
        )
      )
    })
  },

  parsers = "octet",

  serializer = serializer_json(
    auto_unbox = TRUE,
    dataframe = "rows",
    na = "null",
    digits = 10
  )
)


# ============================================================
# 7. START API SERVER
# ============================================================

cat("\n")
cat("============================================\n")
cat(" DOMESTIC TOURISM ANALYTICS API\n")
cat("============================================\n")
cat(" Health Check      : GET  /health\n")
cat(" DTS Profiling     : POST /profile\n")
cat(" Excel Worksheets  : POST /excel/sheets\n")
cat("============================================\n")
cat(" Server: http://127.0.0.1:8000\n")
cat("============================================\n\n")

# ============================================================
# PAGINATED EXCEL ROWS - add BEFORE pr_run(...) in 04_run_api.R
# POST /excel/rows?sheet=DTS_Data&page=1&page_size=50
# Uses raw workbook bytes, consistent with other endpoints.
# ============================================================
api <- plumber::pr_post(
  api, "/excel/rows",
  function(req, res, sheet = NULL, page = 1, page_size = 50,
           search = "", sort_by = "", sort_dir = "asc",
           filter_column = "", filter_value = "") {

    upload <- req$body
    if (!is.raw(upload) || length(upload) == 0L) {
      res$status <- 400L
      return(list(error = "No workbook received."))
    }
    if (length(upload) > MAX_UPLOAD_SIZE) {
      res$status <- 413L
      return(list(error = "Maximum upload size is 20 MB."))
    }
    signature <- as.integer(head(upload, 8L))
    is_xlsx <- length(signature) >= 4L &&
      identical(signature[1:4], c(80L, 75L, 3L, 4L))
    is_xls <- length(signature) >= 8L &&
      identical(signature[1:8], c(208L, 207L, 17L, 224L,
                                 161L, 177L, 26L, 225L))
    if (!is_xlsx && !is_xls) {
      res$status <- 400L
      return(list(error = "Invalid Excel workbook format."))
    }

    page <- suppressWarnings(as.integer(page[1]))
    page_size <- suppressWarnings(as.integer(page_size[1]))
    if (is.na(page) || page < 1L || is.na(page_size) ||
        !page_size %in% c(25L, 50L, 100L, 500L)) {
      res$status <- 400L
      return(list(error = "Invalid page or page_size. Use 25, 50, 100 or 500."))
    }

    search <- as.character(search[1])
    sort_by <- as.character(sort_by[1])
    sort_dir <- as.character(sort_dir[1])
    filter_column <- as.character(filter_column[1])
    filter_value <- as.character(filter_value[1])
    if (any(nchar(c(search, filter_value), type = "chars") > 200L)) {
      res$status <- 400L
      return(list(error = "Search and filter text must not exceed 200 characters."))
    }
    if (!sort_dir %in% c("asc", "desc")) {
      res$status <- 400L
      return(list(error = "sort_dir must be asc or desc."))
    }

    ext <- if (is_xlsx) ".xlsx" else ".xls"
    temp_file <- tempfile(fileext = ext)
    on.exit(unlink(temp_file), add = TRUE)

    tryCatch({
      writeBin(upload, temp_file)
      available <- readxl::excel_sheets(temp_file)
      if (!length(available)) stop("Workbook contains no worksheets.")
      if (is.null(sheet) || !length(sheet) || !nzchar(sheet[1])) {
        sheet <- available[1]
      } else {
        sheet <- sheet[1]
      }
      if (!sheet %in% available) {
        res$status <- 400L
        return(list(error = "Worksheet not found.", available_sheets = available))
      }
      df <- as.data.frame(readxl::read_excel(
        temp_file, sheet = sheet, .name_repair = "unique"
      ), check.names = FALSE)
      total_rows <- nrow(df)
      col_names <- names(df)

      if (nzchar(sort_by) && !sort_by %in% col_names) {
        res$status <- 400L
        return(list(error = "Sort column not found."))
      }
      if (nzchar(filter_value) && !filter_column %in% col_names) {
        res$status <- 400L
        return(list(error = "Filter column not found."))
      }

      # Global search across ALL worksheet rows and columns.
      if (nzchar(trimws(search)) && total_rows > 0L) {
        matches <- rep(FALSE, total_rows)
        for (name in col_names) {
          values <- as.character(df[[name]])
          values[is.na(values)] <- ""
          matches <- matches | grepl(search, values,
                                     fixed = TRUE, ignore.case = TRUE)
        }
        df <- df[matches, , drop = FALSE]
      }

      # Column-specific case-insensitive contains filter.
      if (nzchar(filter_column) && nzchar(trimws(filter_value)) && nrow(df)) {
        values <- as.character(df[[filter_column]])
        values[is.na(values)] <- ""
        matches <- grepl(filter_value, values, fixed = TRUE,
                         ignore.case = TRUE)
        df <- df[matches, , drop = FALSE]
      }

      # Sort before slicing to ensure sorting covers all matching rows.
      if (nzchar(sort_by) && nrow(df) > 0L) {
        key <- df[[sort_by]]
        order_indices <- order(key, decreasing = identical(sort_dir, "desc"),
                               na.last = TRUE)
        df <- df[order_indices, , drop = FALSE]
      }

      matching_rows <- nrow(df)
      total_pages <- max(1L, as.integer(ceiling(matching_rows / page_size)))
      page <- min(page, total_pages)
      start_index <- (page - 1L) * page_size + 1L
      end_index <- min(page * page_size, matching_rows)
      rows <- if (matching_rows && start_index <= end_index) {
        df[start_index:end_index, , drop = FALSE]
      } else df[0, , drop = FALSE]

      # Dates represented as ISO strings for predictable browser display.
      for (name in names(rows)) {
        if (inherits(rows[[name]], "POSIXt")) {
          rows[[name]] <- format(rows[[name]], "%Y-%m-%d %H:%M:%S")
        } else if (inherits(rows[[name]], "Date")) {
          rows[[name]] <- as.character(rows[[name]])
        }
      }
      list(status = "ok", selected_sheet = sheet,
           columns = unname(col_names), rows = rows,
           total_rows = total_rows, matching_rows = matching_rows,
           page = page, page_size = page_size, total_pages = total_pages)
    }, error = function(e) {
      res$status <- 422L
      list(error = paste("Unable to load worksheet rows:", conditionMessage(e)))
    })
  },
  parsers = "octet",
  serializer = plumber::serializer_json(
    auto_unbox = TRUE, dataframe = "rows", na = "null", digits = 10
  )
)

# Exact duplicate groups: one displayed row per repeated full-row value.

api <- plumber::pr_post(
  api, "/excel/duplicates",
  function(req, res, sheet = NULL, page = 1, page_size = 50, search = "") {
    upload <- req$body
    if (!is.raw(upload) || length(upload) == 0L) {
      res$status <- 400L
      return(list(error = "No workbook received."))
    }
    if (length(upload) > MAX_UPLOAD_SIZE) {
      res$status <- 413L
      return(list(error = "Maximum upload size is 20 MB."))
    }
    signature <- as.integer(head(upload, 8L))
    is_xlsx <- length(signature) >= 4L &&
      identical(signature[1:4], c(80L, 75L, 3L, 4L))
    is_xls <- length(signature) >= 8L &&
      identical(signature[1:8], c(208L, 207L, 17L, 224L, 161L, 177L, 26L, 225L))
    if (!is_xlsx && !is_xls) {
      res$status <- 400L
      return(list(error = "Invalid Excel workbook format."))
    }
    page <- suppressWarnings(as.integer(page[1]))
    page_size <- suppressWarnings(as.integer(page_size[1]))
    search <- if (is.null(search) || !length(search)) "" else as.character(search[1])
    if (is.na(page) || page < 1L || is.na(page_size) ||
        !page_size %in% c(25L, 50L, 100L, 500L)) {
      res$status <- 400L
      return(list(error = "Invalid page or page_size (25, 50, 100 or 500)."))
    }
    if (is.na(search) || nchar(search, type = "chars") > 200L) {
      res$status <- 400L
      return(list(error = "Search must be 200 characters or fewer."))
    }

    ext <- if (is_xlsx) ".xlsx" else ".xls"
    tmp <- tempfile(fileext = ext)
    on.exit(unlink(tmp), add = TRUE)

    tryCatch({
      writeBin(upload, tmp)
      sheets <- readxl::excel_sheets(tmp)
      if (!length(sheets)) stop("Workbook contains no worksheets.")
      if (is.null(sheet) || !length(sheet) || !nzchar(sheet[1])) {
        sheet <- sheets[1]
      } else {
        sheet <- as.character(sheet[1])
      }
      if (!sheet %in% sheets) {
        res$status <- 400L
        return(list(error = "Worksheet not found.", available_sheets = sheets))
      }
      df <- as.data.frame(readxl::read_excel(
        tmp, sheet = sheet, .name_repair = "unique"
      ), check.names = FALSE)
      original_names <- names(df)
      if ("__duplicate_count" %in% original_names) {
        res$status <- 400L
        return(list(error = "Reserved column name '__duplicate_count' is already present."))
      }
      total_rows <- nrow(df)

      # Group using EVERY original column. NA is equal to NA for this purpose.
      if (total_rows > 0L && ncol(df) > 0L) {
        grouped <- dplyr::group_by(df, dplyr::across(dplyr::everything()))
        counts <- as.integer(dplyr::group_size(grouped))
        group_id <- dplyr::group_indices(grouped)
        group_count <- counts[group_id]
        duplicate_groups <- sum(counts > 1L)
        duplicate_rows <- sum(group_count > 1L)
        extra_duplicate_rows <- sum(pmax(counts - 1L, 0L))

        # One representative of each repeating group (first source occurrence).
        representative_indices <- which(!duplicated(group_id) & group_count > 1L)
        unique_dups <- df[representative_indices, , drop = FALSE]
        occurrences <- group_count[representative_indices]
      } else {
        duplicate_groups <- 0L
        duplicate_rows <- 0L
        extra_duplicate_rows <- 0L
        unique_dups <- df[FALSE, , drop = FALSE]
        occurrences <- integer(0)
      }

      # Search all full-row columns of the distinct duplicate groups.
      if (nzchar(trimws(search)) && nrow(unique_dups) > 0L) {
        matches <- rep(FALSE, nrow(unique_dups))
        for (column in original_names) {
          values <- as.character(unique_dups[[column]])
          values[is.na(values)] <- ""
          matches <- matches | grepl(search, values, fixed = TRUE,
                                     ignore.case = TRUE)
        }
        unique_dups <- unique_dups[matches, , drop = FALSE]
        occurrences <- occurrences[matches]
      }

      matching_rows <- nrow(unique_dups)  # number of distinct matching groups
      total_pages <- max(1L, as.integer(ceiling(matching_rows / page_size)))
      page <- min(page, total_pages)
      first <- (page - 1L) * page_size + 1L
      last <- min(page * page_size, matching_rows)
      indices <- if (matching_rows && first <= last) seq.int(first, last) else integer(0)
      rows <- unique_dups[indices, , drop = FALSE]
      rows[["__duplicate_count"]] <- as.integer(occurrences[indices])

      for (column in original_names) {
        if (inherits(rows[[column]], "POSIXt")) {
          rows[[column]] <- format(rows[[column]], "%Y-%m-%d %H:%M:%S")
        } else if (inherits(rows[[column]], "Date")) {
          rows[[column]] <- as.character(rows[[column]])
        }
      }

      list(
        status = "ok", selected_sheet = sheet,
        columns = unname(original_names), rows = rows,
        total_rows = total_rows,
        duplicate_groups = as.integer(duplicate_groups),
        duplicate_rows = as.integer(duplicate_rows),
        extra_duplicate_rows = as.integer(extra_duplicate_rows),
        matching_rows = matching_rows,
        page = page, page_size = page_size, total_pages = total_pages
      )
    }, error = function(e) {
      res$status <- 422L
      list(error = paste("Could not inspect duplicates:", conditionMessage(e)))
    })
  },
  parsers = "octet",
  serializer = plumber::serializer_json(
    auto_unbox = TRUE, dataframe = "rows", na = "null", digits = 10
  )
)

# ============================================================
# DASHBOARD BUILDER V6 - MULTI-SELECT FILTERS AND AGGREGATION
# IMPORTANT: REPLACE the existing V2 /excel/chart endpoint with
# this entire block. Do NOT add a second /excel/chart endpoint.
# Keep your existing /excel/values endpoint unchanged.
# Expects: api, MAX_UPLOAD_SIZE, readxl, plumber.
# No modifications to source Excel workbooks.
# ============================================================

.chart_cache <- new.env(parent = emptyenv())
.chart_cache_order <- character()

.chart_read <- function(upload, ext, sheet) {
  temp <- tempfile(fileext = ext)
  on.exit(unlink(temp), add = TRUE)
  writeBin(upload, temp)
  fingerprint <- unname(tools::md5sum(temp))
  cache_key <- paste0(fingerprint, "::", sheet)
  if (exists(cache_key, envir = .chart_cache, inherits = FALSE)) {
    return(get(cache_key, envir = .chart_cache, inherits = FALSE))
  }
  worksheets <- readxl::excel_sheets(temp)
  if (!(sheet %in% worksheets)) stop("Worksheet not found.")
  frame <- as.data.frame(readxl::read_excel(temp, sheet = sheet, .name_repair = "unique"), check.names = FALSE)
  assign(cache_key, frame, envir = .chart_cache)
  .chart_cache_order <<- c(.chart_cache_order, cache_key)
  if (length(.chart_cache_order) > 3L) {
    rm(list = .chart_cache_order[1L], envir = .chart_cache)
    .chart_cache_order <<- .chart_cache_order[-1L]
  }
  frame
}

.chart_json_array <- function(json, default = character()) {
  if (is.null(json) || !nzchar(json)) return(default)
  parsed <- jsonlite::fromJSON(json)
  if (length(parsed) == 0L) return(character())
  if (!is.character(parsed)) stop("Expected an array of column names.")
  unique(parsed[nzchar(parsed)])
}

api <- plumber::pr_post(api, "/excel/chart",
  function(req, res, sheet = "", category = "", series = "", measures = "[]",
           aggregation = "count", filters = "[]", tooltips = "[]") {
    upload <- req$body
    if (!is.raw(upload) || length(upload) == 0L) {
      res$status <- 400L; return(list(error = "No workbook received."))
    }
    if (length(upload) > MAX_UPLOAD_SIZE) {
      res$status <- 413L; return(list(error = "Workbook exceeds the 20 MB limit."))
    }
    sig <- as.integer(head(upload, 8L))
    is_xlsx <- length(sig) >= 4L && identical(sig[1:4], c(80L, 75L, 3L, 4L))
    is_xls <- length(sig) >= 8L && identical(sig[1:8], c(208L,207L,17L,224L,161L,177L,26L,225L))
    if (!is_xlsx && !is_xls) {
      res$status <- 400L; return(list(error = "Invalid Excel workbook."))
    }
    if (!(aggregation %in% c("count", "sum", "average", "median", "min", "max"))) {
      res$status <- 400L; return(list(error = "Invalid aggregation."))
    }
    tryCatch({
      if (!nzchar(sheet)) stop("Choose a worksheet.")
      df <- .chart_read(upload, if (is_xlsx) ".xlsx" else ".xls", sheet)
      fields <- names(df)
      if (nzchar(category) && !(category %in% fields)) stop("X-axis column not found.")
      if (nzchar(series) && !(series %in% fields)) stop("Legend/series column not found.")
      measure_names <- .chart_json_array(measures)
      tooltip_names <- .chart_json_array(tooltips)
      if (length(measure_names) > 4L) stop("Choose up to four Y-axis measures.")
      if (length(tooltip_names) > 3L) stop("Choose up to three tooltip columns.")
      if (!all(c(measure_names, tooltip_names) %in% fields)) stop("One or more selected columns are missing.")
      if (aggregation != "count" && !length(measure_names)) stop("Choose at least one numerical Y-axis measure.")
      if (aggregation == "count") measure_names <- "Record count"
      filter_items <- if (nzchar(filters)) jsonlite::fromJSON(filters, simplifyVector = FALSE) else list()
      if (!is.list(filter_items) || length(filter_items) > 12L) stop("Invalid filters.")
      for (item in filter_items) {
        if (!is.list(item) || !is.character(item$column) || length(item$column) != 1L ||
            !(item$column %in% fields)) stop("Invalid filter column.")
        # V6 accepts a list of ticked values (OR within a column).
        # Single-value filters from V3/V4/V5 remain compatible.
        choices <- if (!is.null(item$values)) {
          unlist(item$values, use.names = FALSE)
        } else if (!is.null(item$value)) {
          item$value
        } else {
          character()
        }
        if (!is.character(choices) || length(choices) > 250L || anyNA(choices)) {
          stop("Invalid filter values (maximum 250 selections).")
        }
        choices <- unique(choices[nzchar(choices)])
        if (length(choices)) {
          values <- as.character(df[[item$column]])
          # Include is the default for existing charts and imported projects.
          mode <- if (is.null(item$mode)) "include" else item$mode
          if (!is.character(mode) || length(mode) != 1L ||
              !(mode %in% c("include", "exclude"))) stop("Invalid filter mode.")
          matched <- !is.na(values) & values %in% choices
          df <- df[if (mode == "exclude") !matched else matched, , drop = FALSE]
        }
      }
      # DTS/unit safety: summing mixed units is invalid.
      if (aggregation != "count" && "unit" %in% fields) {
        units <- unique(trimws(as.character(df[["unit"]])))
        units <- units[!is.na(units) & nzchar(units)]
        if (length(units) > 1L) stop("Mixed units detected. Filter 'unit' before aggregating numerical measures.")
      }
      if (!nrow(df)) return(list(status = "ok", total_rows = 0L, group_count = 0L,
                                 measure_names = measure_names, points = data.frame(
                                   label = character(), series = character(), measure = character(),
                                   value = numeric(), count = integer(), tooltip = character())))
      label <- if (nzchar(category)) as.character(df[[category]]) else rep("Total", nrow(df))
      legend <- if (nzchar(series)) as.character(df[[series]]) else rep("All", nrow(df))
      label[is.na(label) | !nzchar(trimws(label))] <- "(Missing)"
      legend[is.na(legend) | !nzchar(trimws(legend))] <- "(Missing)"
      groups <- unique(data.frame(label = label, series = legend, stringsAsFactors = FALSE))
      if (nrow(groups) > 2000L) stop("Too many category/series combinations (over 2,000). Apply filters first.")
      # Use integer group IDs, not string concatenation of category values.
      ids <- match(paste(label, legend, sep = "\035"), paste(groups$label, groups$series, sep = "\035"))
      results <- vector("list", nrow(groups) * length(measure_names))
      index <- 0L
      for (m in measure_names) {
        values <- if (aggregation == "count") rep(1, nrow(df)) else suppressWarnings(as.numeric(df[[m]]))
        if (aggregation != "count" && !is.numeric(df[[m]])) {
          # Avoid silently converting text dimensions to numbers.
          stop(paste0("Measure '", m, "' is not numeric. Choose a numeric column."))
        }
        for (g in seq_len(nrow(groups))) {
          selected <- which(ids == g)
          valid <- values[selected]
          valid <- valid[is.finite(valid)]
          if (!length(valid)) next
          result <- switch(aggregation,
            count = length(valid), sum = sum(valid), average = mean(valid),
            median = stats::median(valid), min = min(valid), max = max(valid))
          if (!is.finite(result)) next
          details <- character()
          for (field in tooltip_names) {
            examples <- unique(as.character(df[[field]][selected]))
            examples <- examples[!is.na(examples) & nzchar(examples)]
            details <- c(details, paste0(field, ": ", paste(head(examples, 4L), collapse = ", "),
                                         if (length(examples) > 4L) " ..." else ""))
          }
          index <- index + 1L
          results[[index]] <- data.frame(
            label = groups$label[g], series = groups$series[g], measure = m,
            value = as.numeric(result), count = length(valid),
            tooltip = paste(details, collapse = " | "), stringsAsFactors = FALSE)
        }
      }
      points <- if (index) do.call(rbind, results[seq_len(index)]) else
        data.frame(label = character(), series = character(), measure = character(),
                   value = numeric(), count = integer(), tooltip = character())
      list(status = "ok", total_rows = nrow(df), group_count = nrow(groups),
           measure_names = measure_names, points = points)
    }, error = function(e) {
      res$status <- 422L
      list(error = conditionMessage(e))
    })
  },
  parsers = "octet",
  serializer = plumber::serializer_json(auto_unbox = TRUE, dataframe = "rows", na = "null", digits = 12)
)


# Optional filter-value lookup for Dashboard Builder V2.
# Add ONCE after ADD_TO_04_run_api_CHART.R and before pr_run(...).
api <- plumber::pr_post(api, "/excel/values", function(req, res, sheet = "", column = "") {
  upload <- req$body
  if (!is.raw(upload) || !length(upload) || length(upload) > MAX_UPLOAD_SIZE) {
    res$status <- 400L
    return(list(error = "Invalid workbook."))
  }
  sig <- as.integer(head(upload, 8L))
  xlsx <- length(sig) >= 4L && identical(sig[1:4], c(80L,75L,3L,4L))
  xls <- length(sig) >= 8L && identical(sig[1:8], c(208L,207L,17L,224L,161L,177L,26L,225L))
  if (!xlsx && !xls) { res$status <- 400L; return(list(error = "Invalid Excel format.")) }
  tryCatch({
    df <- .chart_read(upload, if (xlsx) ".xlsx" else ".xls", sheet)
    if (!(column %in% names(df))) stop("Column not found.")
    values <- sort(unique(as.character(df[[column]])), na.last = NA)
    list(status = "ok", values = head(values[nzchar(values)], 250))
  }, error = function(e) { res$status <- 422L; list(error = conditionMessage(e)) })
}, parsers = "octet", serializer = plumber::serializer_json(auto_unbox = TRUE))
source(file.path(project_folder, "analytics_addons.R"), local = TRUE, encoding = "UTF-8")



pr_run(
  api,
  host = "127.0.0.1",
  port = 8000,
  docs = FALSE
)


