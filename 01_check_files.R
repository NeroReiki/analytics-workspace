# Install required packages only if they are missing
required_packages <- c("readxl", "dplyr", "tidyr", "writexl")

missing_packages <- setdiff(
  required_packages,
  rownames(installed.packages())
)

if (length(missing_packages) > 0) {
  install.packages(
    missing_packages,
    repos = "https://cloud.r-project.org"
  )
}

# Locate the source Excel files
data_folder <- "D:/Self-Project/Assesment MyStep/Data"

if (!dir.exists(data_folder)) {
  stop("Data folder not found: ", data_folder)
}

excel_files <- list.files(
  path = data_folder,
  pattern = "\\.xlsx$",
  full.names = TRUE,
  ignore.case = TRUE
)

# Exclude temporary Excel lock files
excel_files <- excel_files[
  !startsWith(basename(excel_files), "~$")
]

cat("Excel files found:", length(excel_files), "\n")

if (length(excel_files) == 0) {
  stop("No Excel files found.")
}

# Read and display the sheet names in each workbook
for (file in excel_files) {
  cat("\nFILE:", basename(file), "\n")

  tryCatch(
    print(readxl::excel_sheets(file)),
    error = function(e) {
      cat("READ ERROR:", conditionMessage(e), "\n")
    }
  )
}