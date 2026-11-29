# Install dependencies in a writable personal R library.
user_lib <- Sys.getenv("R_LIBS_USER")
if (!nzchar(user_lib)) {
  user_lib <- file.path(path.expand("~"), "R", "win-library",
                        paste(R.version$major, strsplit(R.version$minor, "[.]")[[1]][1], sep = "."))
}
user_lib <- path.expand(user_lib)
dir.create(user_lib, recursive = TRUE, showWarnings = FALSE)
if (file.access(user_lib, 2L) != 0L) stop("R library is not writable: ", user_lib)
.libPaths(c(user_lib, .libPaths()))
packages <- c("readxl", "readr", "dplyr", "tidyr", "writexl", "jsonlite", "plumber", "DBI", "duckdb")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, lib = user_lib, repos = "https://cloud.r-project.org")
for (package in packages) {
  if (!requireNamespace(package, quietly = TRUE)) stop("Package failed to load: ", package)
}
cat("\nSETUP COMPLETE\nLibrary: ", user_lib, "\n", sep = "")
