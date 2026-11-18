# DTS 2025 — compact, readable, all-variable export
# Run from the project directory: Rscript 07_build_all_variables.R
# Reads Output/DTS_Master.xlsx; backs up and replaces Output/DTS_All_Variables.xlsx
# Original numbers are not rounded, recalculated, summed, or averaged.

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(writexl)
})

args <- commandArgs(trailingOnly = FALSE)
script_arg <- grep('^--file=', args, value = TRUE)
project_folder <- if (length(script_arg)) {
  dirname(normalizePath(sub('^--file=', '', script_arg[1]), mustWork = TRUE))
} else getwd()
output_folder <- file.path(project_folder, 'Output')
input_file <- file.path(output_folder, 'DTS_Master.xlsx')
output_file <- file.path(output_folder, 'DTS_All_Variables.xlsx')
dictionary_file <- file.path(output_folder, 'DTS_All_Variables_Dictionary.csv')
audit_file <- file.path(output_folder, 'DTS_All_Variables_Audit.csv')
if (!file.exists(input_file)) stop('Source file missing: ', input_file)

sheets <- readxl::excel_sheets(input_file)
data_sheets <- grep('^Jadual[0-9]+a?_Data$', sheets, value = TRUE, ignore.case = TRUE)
if (!length(data_sheets)) stop('No Jadual*_Data worksheets found.')
raw <- dplyr::bind_rows(lapply(data_sheets, function(s) {
  cat('Reading ', s, '\n', sep = '')
  readxl::read_excel(input_file, sheet = s)
}))
required <- c('negeri', 'jadual', 'tahun', 'kategori', 'ukuran', 'unit', 'nilai')
if (!all(required %in% names(raw))) {
  stop('Missing columns: ', paste(setdiff(required, names(raw)), collapse = ', '))
}

# Retain every identifying dimension, including gender, visitor type and flow.
identity <- c('negeri', 'jadual', 'tahun', 'tahun_asas', 'kumpulan',
              'jenis_rekod', 'jenis_pelawat', 'jantina', 'negeri_asal',
              'negeri_dikunjungi', 'turutan_sumber', 'nilai_teks')
for (n in setdiff(identity, names(raw))) raw[[n]] <- NA
raw$tahun <- suppressWarnings(as.integer(raw$tahun))
raw$tahun_asas <- suppressWarnings(as.integer(raw$tahun_asas))
raw$nilai <- suppressWarnings(as.numeric(raw$nilai))
raw$nilai_teks <- as.character(raw$nilai_teks)
for (n in c('kategori', 'ukuran', 'unit')) {
  raw[[n]] <- trimws(as.character(raw[[n]]))
  raw[[n]][is.na(raw[[n]])] <- ''
}

# Normalize an indicator definition. Keep unit and measure separate:
# a count, a rate and a percentage are not interchangeable.
slug <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ''
  y <- iconv(x, from = '', to = 'ASCII//TRANSLIT', sub = '')
  y[is.na(y)] <- x[is.na(y)]
  y <- tolower(y)
  y <- gsub('[^a-z0-9]+', '_', y)
  y <- gsub('^_+|_+$', '', y)
  y[!nzchar(y)] <- 'unspecified'
  y
}

# Human-readable English names for frequent DTS indicators.
# Unmapped source categories are kept as recognizable snake_case names;
# the CSV dictionary always retains the original Malay label.
translate_category <- function(category) {
  k <- slug(category)
  known <- c(
    'pelawat_domestik_000' = 'domestic_visitors',
    'pelawat_domestik' = 'domestic_visitors',
    'perjalanan_pelancongan_000' = 'tourism_trips',
    'perjalanan_pelancongan' = 'tourism_trips',
    'terimaan_pelancongan_rm_juta' = 'tourism_receipts',
    'terimaan_pelancongan' = 'tourism_receipts',
    'purata_terimaan_per_kapita_rm' = 'average_receipts_per_capita',
    'purata_terimaan_per_kapita' = 'average_receipts_per_capita',
    'purata_terimaan_per_perjalanan_rm' = 'average_receipts_per_trip',
    'purata_terimaan_per_perjalanan' = 'average_receipts_per_trip',
    'purata_bilangan_hari_menginap' = 'average_length_of_stay',
    'bilangan_malam_000' = 'nights',
    'bilangan_malam' = 'nights',
    'perjalanan_harian' = 'same_day_trips',
    'perjalanan_bermalam' = 'overnight_trips',
    'pelancong' = 'tourists',
    'pelawat_harian' = 'excursionists',
    'bilangan_hotel' = 'hotels',
    'bilangan_bilik' = 'rooms'
  )
  matched <- unname(known[k])
  k[!is.na(matched)] <- matched[!is.na(matched)]
  k
}

unit_code <- function(unit) {
  u <- trimws(tolower(unit))
  out <- slug(unit)
  out[u %in% c('%', 'peratus', 'percent', 'percentage')] <- 'pct'
  out[u %in% c("'000", '’000', '000', 'ribu')] <- 'thousand'
  out[u %in% c('rm juta', 'rm million')] <- 'rm_million'
  out[u %in% c("rm '000", 'rm ’000', 'rm thousand')] <- 'rm_thousand'
  out[u == 'rm'] <- 'rm'
  out[u %in% c('hari', 'days')] <- 'days'
  out[u %in% c('hotel', 'hotels')] <- 'hotels'
  out[u %in% c('bilik', 'rooms')] <- 'rooms'
  out
}

measure_code <- function(measure) {
  m <- trimws(tolower(measure))
  out <- slug(measure)
  out[m %in% c('nilai indikator', 'indicator value')] <- 'value'
  out[m %in% c('kadar pertumbuhan tahunan', 'annual growth rate')] <- 'growth'
  out[m %in% c('peratus sumbangan', 'percentage share')] <- 'share'
  out
}

# One shared name for each same category/measure/unit definition,
# independent of its originating Jadual.
definitions <- raw %>% distinct(kategori, ukuran, unit) %>%
  arrange(kategori, ukuran, unit)
definitions$base <- translate_category(definitions$kategori)
definitions$measure_type <- measure_code(definitions$ukuran)
definitions$unit_code <- unit_code(definitions$unit)

definitions$indicator <- ifelse(
  definitions$measure_type == 'value',
  paste(definitions$base, definitions$unit_code, sep = '_'),
  ifelse(
    definitions$measure_type == 'growth' & definitions$unit_code == 'pct',
    paste0(definitions$base, '_growth_pct'),
    paste(definitions$base, definitions$measure_type, definitions$unit_code, sep = '_')
  )
)
definitions$indicator <- gsub('_+', '_', definitions$indicator)

# Even after translation, two truly distinct source definitions could
# collide. Only those collisions get a disambiguating suffix.
if (anyDuplicated(definitions$indicator)) {
  ambiguous <- definitions$indicator[duplicated(definitions$indicator) |
                                      duplicated(definitions$indicator, fromLast = TRUE)]
  idx <- definitions$indicator %in% ambiguous
  definitions$indicator[idx] <- paste0(
    definitions$indicator[idx], '_',
    vapply(seq_len(sum(idx)), function(i) sprintf('%02d', i), character(1))
  )
}
if (anyDuplicated(definitions$indicator)) stop('Unresolved indicator-name collisions.')

# Match the exact original definition, not only its shortened label.
join_key <- function(category, measure, unit) {
  paste(nchar(category), category, nchar(measure), measure,
        nchar(unit), unit, sep = '\034')
}
source_key <- join_key(raw$kategori, raw$ukuran, raw$unit)
dictionary_key <- join_key(definitions$kategori, definitions$ukuran, definitions$unit)
raw$indicator <- definitions$indicator[match(source_key, dictionary_key)]
if (anyNA(raw$indicator)) stop('Some indicator definitions were not matched.')

# Rows can legitimately contain repeated definitions with identical
# dimensions. An occurrence index prevents loss and avoids aggregation.
raw <- raw %>%
  group_by(across(all_of(c(identity, 'indicator')))) %>%
  mutate(occurrence_index = row_number()) %>%
  ungroup()
id_cols <- c(identity, 'occurrence_index')

# Numeric observations become individual indicator columns;
# source text (including Jadual 9 destinations) stays in nilai_teks.
wide <- raw %>%
  select(all_of(id_cols), indicator, nilai) %>%
  tidyr::pivot_wider(
    id_cols = all_of(id_cols),
    names_from = indicator,
    values_from = nilai,
    values_fill = NA_real_
  )
metric_cols <- setdiff(names(wide), id_cols)
metric_cols <- metric_cols[vapply(wide[metric_cols], function(x) any(!is.na(x)), logical(1))]
wide <- wide %>% select(all_of(id_cols), all_of(metric_cols)) %>%
  arrange(jadual, negeri, tahun, occurrence_index)
if (all(wide$occurrence_index == 1L)) wide$occurrence_index <- NULL

# Validate no numeric source observations were lost.
n_source <- sum(!is.na(raw$nilai))
n_export <- sum(vapply(wide[metric_cols], function(x) sum(!is.na(x)), integer(1)))
if (n_source != n_export) {
  stop('Numeric observation count mismatch: source ', n_source, ', export ', n_export)
}

# Preserve a source-to-column audit for every observation.
audit_cols <- intersect(c(identity, 'kategori', 'ukuran', 'unit', 'indicator',
                          'occurrence_index', 'nilai', 'nilai_asal',
                          'status_nilai', 'fail_sumber', 'sheet_sumber',
                          'sel_sumber'), names(raw))
audit <- raw %>% select(all_of(audit_cols))
dictionary_out <- definitions %>% select(indicator, kategori, ukuran, unit)

# Stage all outputs, then back up the old versions and replace them.
dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
staged_xlsx <- tempfile('DTS_All_Variables_', tmpdir = output_folder, fileext = '.xlsx')
staged_dict <- tempfile('DTS_Dictionary_', tmpdir = output_folder, fileext = '.csv')
staged_audit <- tempfile('DTS_Audit_', tmpdir = output_folder, fileext = '.csv')
writexl::write_xlsx(list(DTS_Data = wide), path = staged_xlsx)
write.csv(dictionary_out, staged_dict, row.names = FALSE, na = '')
write.csv(audit, staged_audit, row.names = FALSE, na = '')

backup_folder <- file.path(output_folder, 'Backups')
dir.create(backup_folder, recursive = TRUE, showWarnings = FALSE)
stamp <- format(Sys.time(), '%Y%m%d_%H%M%S')
old_paths <- c(output_file, dictionary_file, audit_file)
for (path in old_paths[file.exists(old_paths)]) {
  dest <- file.path(backup_folder, paste0(stamp, '_', basename(path)))
  if (!file.copy(path, dest, overwrite = FALSE)) stop('Backup failed for ', path)
}
for (pair in list(c(staged_xlsx, output_file), c(staged_dict, dictionary_file),
                  c(staged_audit, audit_file))) {
  if (!file.copy(pair[1], pair[2], overwrite = TRUE)) {
    stop('Could not replace ', pair[2], '. Close it in Excel and retry.')
  }
}
unlink(c(staged_xlsx, staged_dict, staged_audit))
cat('\nDTS EXPORT COMPLETE\n')
cat('Source observations:', nrow(raw), '\n')
cat('Source numeric observations preserved:', n_export, '\n')
cat('Wide rows:', nrow(wide), '\n')
cat('Indicator columns:', length(metric_cols), '\n')
cat('Saved:', output_file, '\n')
cat('Dictionary:', dictionary_file, '\n')
cat('Audit:', audit_file, '\n')
cat('Backups:', backup_folder, '\n')
