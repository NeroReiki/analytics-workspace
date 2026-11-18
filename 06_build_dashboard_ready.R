# ============================================================
# DTS 2025 | Dashboard-ready, single-sheet indicators
#
# Reads:  Output/DTS_Master_Clean.xlsx
# Writes: Output/DTS_Master_Dashboard.xlsx (one sheet)
#         Output/DTS_Dashboard_Column_Guide.csv
#
# Keeps original published numeric values; DOES NOT aggregate.
# Converts Jadual 1's comparable state-year indicators to columns.
# Other detailed tables remain in DTS_Master_Clean.xlsx.
# ============================================================

suppressPackageStartupMessages({
  library(readxl)
  library(writexl)
})

args <- commandArgs(trailingOnly = FALSE)
script_arg <- grep("^--file=", args, value = TRUE)
project_folder <- if (length(script_arg)) {
  dirname(normalizePath(sub("^--file=", "", script_arg[1]), mustWork = TRUE))
} else getwd()

input_file <- file.path(project_folder, "Output", "DTS_Master_Clean.xlsx")
output_file <- file.path(project_folder, "Output", "DTS_Master_Dashboard.xlsx")
guide_file <- file.path(project_folder, "Output", "DTS_Dashboard_Column_Guide.csv")
if (!file.exists(input_file)) stop("Input file not found: ", input_file)

sheets <- readxl::excel_sheets(input_file)
sheet <- if ("DTS_Data" %in% sheets) "DTS_Data" else sheets[1]
dat <- as.data.frame(readxl::read_excel(input_file, sheet = sheet), check.names = FALSE)
required <- c("negeri", "jadual", "tahun", "kategori", "ukuran", "unit", "nilai")
missing_columns <- setdiff(required, names(dat))
if (length(missing_columns)) stop("Missing required columns: ", paste(missing_columns, collapse = ", "))

# Filter on the source's existing *indicator value* records only.
# Growth rates and other calculation / category rows are not used.
dat <- dat[
  as.character(dat$jadual) == "1" &
  trimws(as.character(dat$ukuran)) == "Nilai indikator" &
  !is.na(dat$nilai),
  required,
  drop = FALSE
]
if (!nrow(dat)) stop("No Jadual 1 indicator values found. Check the source's 'ukuran' labels.")

# Do not silently convert non-numeric values or invent missing values.
dat$nilai <- suppressWarnings(as.numeric(dat$nilai))
if (any(!is.finite(dat$nilai))) stop("Non-numeric or non-finite 'nilai' found; inspect the source.")
dat$tahun <- suppressWarnings(as.integer(dat$tahun))
if (anyNA(dat$tahun)) stop("Invalid or missing year in Jadual 1.")
dat$negeri <- trimws(as.character(dat$negeri))
dat$kategori <- trimws(as.character(dat$kategori))
dat$unit <- trimws(as.character(dat$unit))
if (anyNA(dat$negeri) || any(!nzchar(dat$negeri))) stop("Missing state name found.")
if (anyNA(dat$kategori) || any(!nzchar(dat$kategori))) stop("Missing category label found.")

# Clear English aliases for known Jadual 1 indicators.
# Unrecognized indicators are retained with readable, unique fallback names.
choose_name <- function(category, unit) {
  k <- tolower(iconv(category, to = "ASCII//TRANSLIT", sub = ""))
  k <- gsub("[[:space:]]+", " ", k)
  u <- tolower(trimws(unit))
  if (grepl("terimaan pelancongan", k)) return("tourism_receipts_rm_million")
  if (grepl("pelawat domestik", k)) return("domestic_visitors_thousand")
  if (grepl("perjalanan pelancongan", k)) return("tourism_trips_thousand")
  if (grepl("purata terimaan per kapita", k)) return("avg_receipts_per_capita_rm")
  if (grepl("purata terimaan per perjalanan", k)) return("avg_receipts_per_trip_rm")
  if (grepl("purata bilangan hari menginap", k)) return("avg_length_of_stay_days")
  if (grepl("purata hari menginap", k)) return("avg_length_of_stay_days")
  # Preserve as much of the exact source label as possible for unfamiliar indicators.
  fallback <- tolower(iconv(category, to = "ASCII//TRANSLIT", sub = ""))
  fallback <- gsub("[^a-z0-9]+", "_", fallback)
  fallback <- gsub("^_+|_+$", "", fallback)
  if (!nzchar(fallback)) fallback <- "indicator"
  suffix <- if (u == "%") "percent" else if (u == "rm") "rm" else
    if (u == "rm juta") "rm_million" else if (u == "hari") "days" else
    if (u %in% c("'000", "’000")) "thousand" else
    if (nzchar(u)) gsub("[^a-z0-9]+", "_", u) else "value"
  paste0(fallback, "_", suffix)
}

# Use indicator + unit as the pivot key to prevent mixing units.
dictionary <- unique(dat[c("kategori", "unit")])
dictionary$column <- mapply(choose_name, dictionary$kategori, dictionary$unit, USE.NAMES = FALSE)
# A collision of mapped labels must not cause silent aggregation.
dictionary$column <- make.unique(dictionary$column, sep = "_variant_")

key <- paste(dat$kategori, dat$unit, sep = "\035")
lookup <- paste(dictionary$kategori, dictionary$unit, sep = "\035")
dat$indicator_col <- dictionary$column[match(key, lookup)]

# A unique state-year-indicator row is required. Do not sum duplicate values.
record_key <- paste(dat$negeri, dat$tahun, dat$indicator_col, sep = "\035")
if (anyDuplicated(record_key)) {
  examples <- unique(record_key[duplicated(record_key)])
  stop("Repeated state/year/indicator records detected; no aggregation performed. Example: ",
       paste(head(examples, 3), collapse = "; "))
}

state_year <- unique(dat[c("negeri", "tahun")])
state_year <- state_year[order(state_year$negeri, state_year$tahun), , drop = FALSE]
row.names(state_year) <- NULL
wide <- state_year
for (col in dictionary$column) {
  # Exact lookup; missing indicator for a state/year remains NA (blank in Excel).
  idx <- match(
    paste(wide$negeri, wide$tahun, col, sep = "\035"),
    record_key
  )
  wide[[col]] <- dat$nilai[idx]
}

# Make saved output safe: never overwrite an existing dashboard-ready workbook.
if (file.exists(output_file)) {
  stop("Output already exists: ", output_file,
       ". Rename or move it first if you want to regenerate.")
}

# One-sheet Excel workbook. No formula columns, synthetic totals or recalculations.
writexl::write_xlsx(list(DTS_Dashboard = wide), output_file)
names(dictionary) <- c("source_category", "source_unit", "dashboard_column")
write.csv(dictionary, guide_file, row.names = FALSE, fileEncoding = "UTF-8")

cat("\nDASHBOARD MASTER COMPLETE\n")
cat("Source:", input_file, "\n")
cat("Output:", output_file, "\n")
cat("Worksheet: DTS_Dashboard\n")
cat("State-year rows:", nrow(wide), "\n")
cat("Indicator columns:", ncol(wide) - 2L, "\n")
cat("Column guide:", guide_file, "\n")
cat("Original data and numeric precision preserved (no aggregation).\n")
cat("Detailed Jadual 2-15 and 13a remain in DTS_Master_Clean.xlsx.\n")
