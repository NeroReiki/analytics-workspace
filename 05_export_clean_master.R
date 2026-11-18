
# ============================================================
# DTS 2025 - CLEAN SINGLE-SHEET MASTER DATABASE
#
# Input:
#   Output/DTS_Master.xlsx
#
# Output:
#   Output/DTS_Master_Clean.xlsx
#
# Rules:
# - Combine all Jadual*_Data worksheets
# - Keep original numeric observations only
# - Remove annual growth-rate records
# - Remove globally empty columns
# - Exclude analysis and validation worksheets
# - Never modify the original master workbook
# ============================================================

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(writexl)
})

# ------------------------------------------------------------
# 1. PROJECT DIRECTORY
# ------------------------------------------------------------

args <- commandArgs(trailingOnly = FALSE)
script_arg <- grep("^--file=", args, value = TRUE)

project_folder <- if (length(script_arg)) {
  dirname(normalizePath(
    sub("^--file=", "", script_arg[1]),
    mustWork = TRUE
  ))
} else {
  getwd()
}

output_folder <- file.path(project_folder, "Output")

input_file <- file.path(
  output_folder,
  "DTS_Master.xlsx"
)

output_file <- file.path(
  output_folder,
  "DTS_Master_Clean.xlsx"
)

if (!file.exists(input_file)) {
  stop("Master workbook not found: ", input_file)
}

# ------------------------------------------------------------
# 2. IDENTIFY DATA WORKSHEETS
# ------------------------------------------------------------

all_sheets <- readxl::excel_sheets(input_file)

data_sheets <- grep(
  "^Jadual[0-9]+a?_Data$",
  all_sheets,
  value = TRUE,
  ignore.case = TRUE
)

if (length(data_sheets) == 0L) {
  stop("No DTS data worksheets were found.")
}

cat("Data worksheets found:", length(data_sheets), "\n")

# ------------------------------------------------------------
# 3. COMBINE ALL DATA WORKSHEETS
# ------------------------------------------------------------

all_data <- lapply(data_sheets, function(sheet_name) {

  cat("Reading:", sheet_name, "\n")

  readxl::read_excel(
    input_file,
    sheet = sheet_name
  )

})

master <- dplyr::bind_rows(all_data)

cat("Original records:", nrow(master), "\n")

# ------------------------------------------------------------
# 4. VALIDATE REQUIRED FIELDS
# ------------------------------------------------------------

required_columns <- c(
  "jadual",
  "nilai",
  "status_nilai"
)

missing_columns <- setdiff(
  required_columns,
  names(master)
)

if (length(missing_columns) > 0L) {
  stop(
    "Required columns missing: ",
    paste(missing_columns, collapse = ", ")
  )
}

# ------------------------------------------------------------
# 5. KEEP ORIGINAL NUMERIC OBSERVATIONS
# ------------------------------------------------------------

master <- master %>%
  filter(
    status_nilai == "NUMERIK",
    !is.na(nilai),
    is.finite(nilai)
  )

cat("Numeric observations:", nrow(master), "\n")

# ------------------------------------------------------------
# 6. EXCLUDE GROWTH-RATE RECORDS
#
# These are published source statistics, but are
# excluded from this numerical-value-only export.
# ------------------------------------------------------------

if ("ukuran" %in% names(master)) {

  master <- master %>%
    filter(
      is.na(ukuran) |
      !grepl(
        "Kadar pertumbuhan tahunan|Annual growth rate",
        ukuran,
        ignore.case = TRUE
      )
    )

}

cat("Records after growth-rate exclusion:",
    nrow(master), "\n")

# ------------------------------------------------------------
# 7. REMOVE ANALYSIS AND EXTRA SOURCE METADATA
#
# Original numeric values remain in 'nilai'.
# No rounding or recalculation is performed.
# ------------------------------------------------------------

remove_columns <- c(
  "status_nilai",
  "nilai_asal",
  "label_asal",
  "fail_sumber",
  "sheet_sumber",
  "sel_sumber",
  "baris_sumber"
)

master <- master %>%
  select(-any_of(remove_columns))

# ------------------------------------------------------------
# 8. REMOVE COMPLETELY EMPTY COLUMNS
#
# A column is removed only if EVERY value is missing
# or blank across the entire combined database.
# Zeros are preserved.
# ------------------------------------------------------------

has_data <- function(x) {

  if (is.character(x)) {
    return(any(
      !is.na(x) & nzchar(trimws(x))
    ))
  }

  any(!is.na(x))
}

keep_columns <- vapply(
  master,
  has_data,
  logical(1)
)

master <- master[, keep_columns, drop = FALSE]

# ------------------------------------------------------------
# 9. ARRANGE IMPORTANT COLUMNS FIRST
# ------------------------------------------------------------

preferred_order <- c(
  "negeri",
  "jadual",
  "tahun",
  "kategori",
  "ukuran",
  "unit",
  "jenis_rekod",
  "kumpulan",
  "jantina",
  "jenis_pelawat",
  "negeri_asal",
  "negeri_dikunjungi",
  "nilai"
)

first_columns <- intersect(
  preferred_order,
  names(master)
)

remaining_columns <- setdiff(
  names(master),
  first_columns
)

master <- master %>%
  select(all_of(c(first_columns, remaining_columns)))

# ------------------------------------------------------------
# 10. SORT DATABASE
# ------------------------------------------------------------

sort_columns <- intersect(
  c("jadual", "negeri", "tahun", "kategori"),
  names(master)
)

if (length(sort_columns) > 0L) {

  master <- master %>%
    arrange(across(all_of(sort_columns)))

}

# ------------------------------------------------------------
# 11. EXPORT ONE WORKSHEET
# ------------------------------------------------------------

dir.create(
  output_folder,
  recursive = TRUE,
  showWarnings = FALSE
)

writexl::write_xlsx(
  list(DTS_Data = master),
  path = output_file
)

# ------------------------------------------------------------
# 12. FINAL REPORT
# ------------------------------------------------------------

cat("\n")
cat("============================================\n")
cat(" CLEAN DTS MASTER EXPORT COMPLETE\n")
cat("============================================\n")

cat("Worksheets: 1\n")
cat("Worksheet name: DTS_Data\n")
cat("Total records:", nrow(master), "\n")
cat("Total columns:", ncol(master), "\n")
cat("Missing numeric values:", sum(is.na(master$nilai)), "\n")
cat("Zero numeric values:", sum(master$nilai == 0), "\n")

cat("\nColumns retained:\n")
print(names(master))

cat("\nSaved to:\n")
cat(output_file, "\n")
cat("============================================\n")
