library(readxl)
library(dplyr)
library(writexl)

# Fungsi ini boleh digunakan semula oleh aplikasi nanti.
profile_dts <- function(file_path) {

  if (!file.exists(file_path)) {
    stop("File not found: ", file_path)
  }

  sheets <- excel_sheets(file_path)

  # Baca sheet data sahaja, bukan ringkasan atau semakan.
  data_sheets <- sheets[
    grepl("^Jadual[0-9]+a?_Data$", sheets)
  ]

  if (length(data_sheets) == 0) {
    stop("No DTS data sheets found.")
  }

  required_columns <- c(
    "negeri", "jadual", "tahun", "kumpulan",
    "kategori", "jenis_rekod", "jenis_pelawat",
    "jantina", "negeri_asal", "negeri_dikunjungi",
    "ukuran", "unit", "nilai", "nilai_asal",
    "status_nilai", "turutan_sumber",
    "fail_sumber", "sheet_sumber", "sel_sumber"
  )

  tables <- lapply(data_sheets, function(sheet) {

    cat("Profiling:", sheet, "\n")

    # Baca sebagai teks dahulu untuk mengelakkan
    # konflik jenis kolum antara sheet.
    x <- read_excel(
      file_path,
      sheet = sheet,
      col_types = "text"
    )

    missing_columns <- setdiff(required_columns, names(x))

    if (length(missing_columns) > 0) {
      stop(
        sheet, " missing columns: ",
        paste(missing_columns, collapse = ", ")
      )
    }

    x$sheet_master <- sheet
    x$baris_master <- seq_len(nrow(x)) + 1L

    x
  })

  data <- bind_rows(tables)

  # Simpan teks yang dibaca sebelum menukar kolum nilai.
  data$nilai_dibaca <- data$nilai
  data$nilai <- suppressWarnings(as.numeric(data$nilai))

  # Semakan bebas: bukan sekadar percaya status terdahulu.
  data$ralat_numerik <- (
    !is.na(data$nilai_dibaca) &
      nzchar(trimws(data$nilai_dibaca)) &
      !is.finite(data$nilai)
  ) | (
    !is.na(data$status_nilai) &
      data$status_nilai == "NUMERIK" &
      !is.finite(data$nilai)
  )

  summary <- data |>
    group_by(jadual) |>
    summarise(
      jumlah_rekod = n(),
      nilai_numerik_sah = sum(is.finite(nilai)),
      rekod_teks = sum(status_nilai == "TEKS", na.rm = TRUE),
      simbol_sumber = sum(
        status_nilai == "SIMBOL_SUMBER", na.rm = TRUE
      ),
      kosong_dilaporkan = sum(
        status_nilai == "KOSONG", na.rm = TRUE
      ),
      ralat_numerik = sum(ralat_numerik),
      .groups = "drop"
    )

  # Dimensi ini mengasingkan ukuran yang tidak setanding.
  dimensions <- c(
    "jadual", "tahun", "kumpulan", "kategori",
    "jenis_rekod", "jenis_pelawat", "jantina",
    "ukuran", "unit"
  )

  # Statistik merentas rekod dalam kumpulan yang sama.
  # Negeri tidak dimasukkan dalam grouping supaya
  # perbandingan antara negeri boleh dibuat.
  descriptive <- data |>
    filter(unit != "teks") |>
    group_by(across(all_of(dimensions))) |>
    summarise(
      n_rekod = n(),
      n_sah = sum(is.finite(nilai)),
      n_tiada_nilai_numerik = sum(!is.finite(nilai)),

      purata = if (any(is.finite(nilai))) {
        mean(nilai[is.finite(nilai)])
      } else NA_real_,

      median = if (any(is.finite(nilai))) {
        median(nilai[is.finite(nilai)])
      } else NA_real_,

      sisihan_piawai = if (sum(is.finite(nilai)) >= 2) {
        sd(nilai[is.finite(nilai)])
      } else NA_real_,

      minimum = if (any(is.finite(nilai))) {
        min(nilai[is.finite(nilai)])
      } else NA_real_,

      q1 = if (any(is.finite(nilai))) {
        unname(quantile(nilai[is.finite(nilai)], 0.25))
      } else NA_real_,

      q3 = if (any(is.finite(nilai))) {
        unname(quantile(nilai[is.finite(nilai)], 0.75))
      } else NA_real_,

      maksimum = if (any(is.finite(nilai))) {
        max(nilai[is.finite(nilai)])
      } else NA_real_,

      .groups = "drop"
    )

  # Duplicates based on observed identity,

  key_columns <- c(
    "negeri", "jadual", "tahun", "kumpulan",
    "kategori", "jenis_rekod", "jenis_pelawat",
    "jantina", "negeri_asal", "negeri_dikunjungi",
    "ukuran", "unit", "turutan_sumber"
  )

  keys <- as.data.frame(data[key_columns])

  duplicate_rows <- duplicated(keys) |
    duplicated(keys, fromLast = TRUE)

  duplicates <- data[duplicate_rows, ]

  issues <- data |>
    filter(
      ralat_numerik |
        is.na(status_nilai) |
        !status_nilai %in% c("NUMERIK", "TEKS")
    )

  source_checks <- if ("Semakan" %in% sheets) {
    read_excel(
      file_path,
      sheet = "Semakan",
      col_types = "text"
    )
  } else {
    data.frame(
      status = "TIADA",
      butiran = "Sheet Semakan tidak tersedia."
    )
  }

  notes <- data.frame(
    perkara = c(
      "Peringkat",
      "Purata",
      "Jumlah dan komponen",
      "Jadual 10",
      "Nilai tiada",
      "Pendua",
      "Semakan sumber"
    ),
    penerangan = c(
      "Profil data sebelum cleaning. Data sumber tidak diubah.",
      "Purata tidak berwajaran bagi rekod numerik dalam kumpulan yang sama; bukan anggaran purata nasional berwajaran.",
      "Jumlah, subtotal dan komponen dipisahkan mengikut jenis_rekod dan kategori.",
      "Statistik aliran merentas pasangan negeri. Jumlah asal, jumlah destinasi dan jumlah nasional dipisahkan.",
      "Simbol dan nilai bukan numerik dikecualikan daripada pengiraan, tetapi bilangannya dipaparkan.",
      "Sheet Pendua memaparkan semua rekod dalam kumpulan kunci berulang; tiada rekod dibuang.",
      "Semakan_Sumber disalin daripada master; hubungan aritmetik sumber tidak dikira semula oleh skrip profiling ini."
    )
  )

  list(
    Ringkasan = summary,
    Statistik_Deskriptif = descriptive,
    Isu_Nilai = issues,
    Pendua = duplicates,
    Semakan_Sumber = source_checks,
    Nota = notes
  )
}

# Run the Excel export only when this script is executed directly.
if (sys.nframe() == 0L) {
# Location of the project based on the file folder.
args <- commandArgs(trailingOnly = FALSE)
script_arg <- grep("^--file=", args, value = TRUE)

project_folder <- if (length(script_arg) > 0) {
  dirname(normalizePath(
    sub("^--file=", "", script_arg[1]),
    mustWork = TRUE
  ))
} else {
  getwd()
}

input_file <- file.path(
  project_folder, "Output", "DTS_Master.xlsx"
)

output_file <- file.path(
  project_folder, "Output", "DTS_Profile_Before.xlsx"
)

result <- profile_dts(input_file)

write_xlsx(result, output_file)

cat("\nPROFILING COMPLETE\n")
cat("Records:",
    sum(result$Ringkasan$jumlah_rekod), "\n")
cat("Rows requiring value review:",
    nrow(result$Isu_Nilai), "\n")
cat("Rows with duplicate keys:",
    nrow(result$Pendua), "\n")
cat("Saved:", output_file, "\n")

}