packages <- c(
  "readxl", "dplyr", "tidyr",
  "writexl", "jsonlite", "plumber"
)

missing <- setdiff(
  packages,
  rownames(installed.packages())
)

if (length(missing) > 0) {
  install.packages(
    missing,
    repos = "https://cloud.r-project.org"
  )
}

for (package in packages) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop("Package failed to load: ", package)
  }
}

cat("\nSETUP COMPLETE\n")