# functions/upload.R
# ============================================================
# PENGELOLAAN DATA (Anggota 1)
#
# Alur: file unggahan -> baca -> samakan format kolom -> bersihkan
#       -> gabungkan dengan data yang sudah dimuat -> dipakai semua menu.
#
# Format file yang dikenali:
#   A. Excel "Rekap" Dinas Pariwisata (sheet bernama "Rekap").
#   B. Tabel datar, satu baris per destinasi per bulan, dengan kolom
#      WNI dan WNA terpisah (contoh: file 2023).
#   C. Tabel panjang: kolom tahun, destinasi, wilayah, asal, bulan, jumlah.
#   D. Tabel lebar: satu kolom per bulan (wni_Jan ... wna_Des).
#   E. Judul tabel di atas dan/atau judul kolom dua tingkat (bulan di atas,
#      Wisnus/Wisman di bawahnya), contoh: data portal kabupaten.
#   F. Data tahunan tanpa bulan: workbook dengan satu sheet per tahun
#      (sheet "2018", "2019", ...) atau tabel datar tanpa kolom bulan.
#      Baris dimuat dengan bulan kosong (NA); menu bulanan tidak tersedia.
# Format B, C, dan D boleh berupa .xlsx, .xls, atau .csv.
#
# Hasil akhir selalu berformat panjang dengan kolom:
#   tahun, kategori, destinasi, kapanewon, asal, bulan, jumlah,
#   bulan_num, tanggal, status_nilai
# ============================================================

# ------------------------------------------------------------
# 1. KAMUS NAMA KOLOM DAN NILAI
# ------------------------------------------------------------

# Nama kolom (sudah dinormalkan: huruf kecil, spasi menjadi "_")
# yang dianggap sama. Tambahkan nama baru di sini jika ada file dengan
# judul kolom yang belum dikenali.
ALIAS_KOLOM <- list(
  tahun       = c("tahun", "year", "thn"),
  bulan       = c("bulan", "month", "nama_bulan"),
  bulan_no    = c("bulan_no", "no_bulan", "bulan_ke", "month_no"),
  kategori    = c("kategori", "kategori_wisata", "kategori_utama"),
  destinasi   = c("destinasi", "nama_destinasi", "nama_obyek", "nama_objek",
                  "obyek_wisata", "objek_wisata", "daya_tarik_wisata", "nama",
                  "object_wisata", "obyek", "objek", "object",
                  "the_visited_places_of_interest"),
  kapanewon   = c("kapanewon", "wilayah", "lokasi_kapanewon", "lokasi",
                  "kecamatan", "daerah", "desa", "kelurahan",
                  "kabupaten_kota", "kabupaten", "kota", "provinsi"),
  asal        = c("asal", "asal_wisatawan", "jenis_wisatawan", "wisatawan",
                  "kewarganegaraan"),
  jumlah      = c("jumlah", "jumlah_kunjungan", "kunjungan",
                  "jumlah_pengunjung", "pengunjung", "nilai"),
  wni         = c("wni", "kunjungan_wni", "jumlah_wni",
                  "wisatawan_nusantara", "nusantara"),
  wna         = c("wna", "kunjungan_wna", "jumlah_wna",
                  "wisatawan_mancanegara", "mancanegara"),
  subkategori = c("subkategori", "sub_kategori", "jenis_obyek", "jenis_objek")
)

# Penulisan bulan yang dikenali -> singkatan baku (sama dengan BULAN).
ALIAS_BULAN <- c(
  jan = "Jan", januari = "Jan", january = "Jan",
  feb = "Feb", februari = "Feb", pebruari = "Feb", february = "Feb",
  febuari = "Feb", peb = "Feb",
  mar = "Mar", maret = "Mar", march = "Mar",
  apr = "Apr", april = "Apr",
  mei = "Mei", may = "Mei",
  jun = "Jun", juni = "Jun", june = "Jun",
  jul = "Jul", juli = "Jul", july = "Jul",
  agu = "Agu", agt = "Agu", agus = "Agu", agustus = "Agu",
  aug = "Agu", august = "Agu",
  sep = "Sep", sept = "Sep", september = "Sep",
  okt = "Okt", oktober = "Okt", oct = "Okt", october = "Okt",
  nov = "Nov", nop = "Nov", november = "Nov", nopember = "Nov",
  des = "Des", desember = "Des", dec = "Des", december = "Des"
)

# Penulisan asal wisatawan yang dikenali -> "WNI" / "WNA".
ALIAS_ASAL <- c(
  wni = "WNI", nusantara = "WNI", domestik = "WNI",
  indonesia = "WNI", lokal = "WNI",
  wna = "WNA", mancanegara = "WNA", asing = "WNA",
  internasional = "WNA", foreign = "WNA",
  wisnus = "WNI", wisman = "WNA", wisma = "WNA"
)

# ------------------------------------------------------------
# 2. FUNGSI PENYESUAIAN FORMAT (satu fungsi untuk satu jenis nilai)
# ------------------------------------------------------------

# "Kunjungan WNI" -> "kunjungan_wni"
norm_kolom <- function(x) {
  x <- tolower(as.character(x))
  x <- stringr::str_replace_all(x, "[^a-z0-9]+", "_")
  stringr::str_remove_all(x, "^_+|_+$")
}

# Posisi kolom pertama yang namanya ada di daftar alias, atau NA.
cari_kolom <- function(nama_norm, kunci) {
  for (a in ALIAS_KOLOM[[kunci]]) {
    posisi <- match(a, nama_norm)
    if (!is.na(posisi)) return(posisi)
  }
  NA_integer_
}

# "Januari", "jan", "1" -> "Jan"; tidak dikenali -> NA.
ubah_bulan <- function(x) {
  x <- tolower(stringr::str_squish(as.character(x)))
  hasil <- unname(ALIAS_BULAN[x])
  angka <- suppressWarnings(as.integer(x))
  pakai_angka <- is.na(hasil) & !is.na(angka) & angka >= 1L & angka <= 12L
  hasil[pakai_angka] <- BULAN[angka[pakai_angka]]
  hasil
}

# "wni", "Mancanegara" -> "WNI" / "WNA"; tidak dikenali -> NA.
ubah_asal <- function(x) {
  x <- tolower(stringr::str_squish(as.character(x)))
  unname(ALIAS_ASAL[x])
}

# Kategori: kode romawi (I, II, III) diubah ke nama; huruf besar semua atau
# kecil semua dirapikan; lainnya dibiarkan sesuai sumber.
ubah_kategori <- function(x) {
  x <- stringr::str_squish(as.character(x))
  romawi <- toupper(stringr::str_remove(x, "\\.$"))
  dari_kode <- unname(KATEGORI_MAP[romawi])
  
  rapi <- ifelse(
    !is.na(x) & (x == toupper(x) | x == tolower(x)),
    stringr::str_to_title(x),
    x
  )
  
  hasil <- dplyr::coalesce(dari_kode, rapi)
  hasil[is.na(hasil) | hasil == ""] <- "Tidak Dikategorikan"
  hasil
}

# Teks -> angka. Sel kosong tetap NA (bukan 0). Mengenali:
#   "1.234.567" dan "1,234,567" (pemisah ribuan), "12,5" (koma desimal),
#   "-" (tanda minus pengganti kosong), dan teks lain (tidak valid).
# Nilai negatif dianggap tidak valid. Hasil: list(nilai, status).
ubah_angka <- function(x) {
  teks <- stringr::str_squish(as.character(x))
  
  kosong <- is.na(teks) | teks == "" |
    tolower(teks) %in% c("na", "n/a", "null", "nan")
  
  tanda_minus <- !kosong & teks %in% c("-", "--", "\u2013", "\u2014")
  
  bersih <- stringr::str_remove_all(teks, "\\s")
  ribuan <- !is.na(bersih) &
    stringr::str_detect(bersih, "^-?\\d{1,3}([.,]\\d{3})+$")
  bersih[ribuan] <- stringr::str_remove_all(bersih[ribuan], "[.,]")
  bersih <- stringr::str_replace(bersih, ",", ".")
  
  nilai <- suppressWarnings(as.numeric(bersih))
  nilai[kosong | tanda_minus] <- NA_real_
  
  tidak_valid <- !kosong & !tanda_minus & is.na(nilai)
  negatif <- !is.na(nilai) & nilai < 0
  nilai[negatif] <- NA_real_
  
  status <- rep("valid", length(teks))
  status[kosong] <- "kosong"
  status[tanda_minus] <- "tanda_minus"
  status[tidak_valid | negatif] <- "tidak_valid"
  
  list(nilai = nilai, status = status)
}

# ------------------------------------------------------------
# 3. PEMBACA PER JENIS FILE
# ------------------------------------------------------------

# CSV: pemisah koma atau titik koma dikenali otomatis. Semua kolom dibaca
# sebagai teks agar angka dan tahun diproses oleh ubah_angka().
baca_csv <- function(path) {
  baris_awal <- readLines(path, n = 1, warn = FALSE)
  pemisah <- if (
    length(baris_awal) == 1 &&
    stringr::str_count(baris_awal, ";") > stringr::str_count(baris_awal, ",")
  ) ";" else ","
  
  readr::read_delim(
    path,
    delim = pemisah,
    col_types = readr::cols(.default = readr::col_character()),
    na = character(),
    trim_ws = TRUE,
    name_repair = "minimal",
    show_col_types = FALSE,
    progress = FALSE
  )
}

# Excel format Rekap (format A) -> format panjang mentah.
rekap_ke_long <- function(path) {
  wide <- baca_satu_file(path)
  
  wide |>
    dplyr::select(
      tahun, kategori, destinasi, kapanewon,
      dplyr::all_of(c(KOLOM_BULAN_WNI, KOLOM_BULAN_WNA))
    ) |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(c(KOLOM_BULAN_WNI, KOLOM_BULAN_WNA)),
      names_to = c("asal", "bulan"),
      names_pattern = "^(wni|wna)_(.+)$",
      values_to = "jumlah"
    ) |>
    dplyr::mutate(asal = toupper(asal))
}

# Daftar kolom bulan pada format lebar: wni_jan, wna_januari, jan_wni, dst.
cari_kolom_bulan <- function(nama_norm) {
  pola_depan <- "^(wni|wna)_([a-z]+)$"
  pola_belakang <- "^([a-z]+)_(wni|wna)$"
  
  hasil <- lapply(seq_along(nama_norm), function(i) {
    n <- nama_norm[i]
    m <- stringr::str_match(n, pola_depan)
    if (!is.na(m[1, 1])) {
      return(data.frame(posisi = i, asal = toupper(m[1, 2]),
                        bulan = ubah_bulan(m[1, 3])))
    }
    m <- stringr::str_match(n, pola_belakang)
    if (!is.na(m[1, 1])) {
      return(data.frame(posisi = i, asal = toupper(m[1, 3]),
                        bulan = ubah_bulan(m[1, 2])))
    }
    NULL
  })
  
  hasil <- do.call(rbind, hasil)
  if (is.null(hasil)) return(NULL)
  hasil[!is.na(hasil$bulan), , drop = FALSE]
}

# Tabel datar (format B, C, D) -> format panjang mentah.
#   df       : tabel hasil baca (semua kolom teks)
#   nama_file: dipakai untuk mengambil tahun jika tidak ada kolom tahun
datar_ke_long <- function(df, nama_file) {
  if (nrow(df) == 0) {
    stop("File tidak berisi baris data.", call. = FALSE)
  }
  
  nm <- norm_kolom(names(df))
  kosong <- nm == ""
  nm[kosong] <- paste0("kolom_", which(kosong))
  nm <- make.unique(nm)
  names(df) <- nm
  
  idx <- lapply(names(ALIAS_KOLOM), function(k) cari_kolom(nm, k))
  names(idx) <- names(ALIAS_KOLOM)
  
  ambil <- function(kunci) {
    if (is.na(idx[[kunci]])) return(rep(NA_character_, nrow(df)))
    as.character(df[[idx[[kunci]]]])
  }
  
  if (is.na(idx$destinasi)) {
    stop(
      "Kolom nama destinasi tidak ditemukan. Gunakan salah satu judul: ",
      paste(ALIAS_KOLOM$destinasi, collapse = ", "), ".",
      call. = FALSE
    )
  }
  
  # Tahun: dari kolom tahun, jika tidak ada dari nama file.
  if (!is.na(idx$tahun)) {
    tahun <- suppressWarnings(as.integer(ambil("tahun")))
  } else {
    dari_nama <- stringr::str_extract(basename(nama_file), "20\\d{2}")
    if (is.na(dari_nama)) {
      stop(
        "Tahun tidak ditemukan. Tambahkan kolom 'tahun' atau tulis tahun ",
        "pada nama file, misalnya Kunjungan_2025.csv.",
        call. = FALSE
      )
    }
    tahun <- rep(as.integer(dari_nama), nrow(df))
  }
  
  if (is.na(idx$kapanewon)) {
    warning("Kolom wilayah tidak ditemukan; wilayah dikosongkan.", call. = FALSE)
  }
  if (is.na(idx$kategori)) {
    warning("Kolom kategori tidak ditemukan; diisi 'Tidak Dikategorikan'.",
            call. = FALSE)
  }
  
  dasar <- tibble::tibble(
    tahun = tahun,
    kategori = ambil("kategori"),
    destinasi = ambil("destinasi"),
    kapanewon = ambil("kapanewon")
  )
  
  # Subkategori yang dikecualikan (event, MICE, olahraga, mall).
  subkat <- tolower(stringr::str_squish(ambil("subkategori")))
  dibuang <- !is.na(subkat) & stringr::str_detect(subkat, BLOK_DIKELUARKAN)
  if (any(dibuang)) {
    warning(
      sum(dibuang), " baris subkategori event/MICE/olahraga/mall dikeluarkan.",
      call. = FALSE
    )
  }
  
  bulan_dari_kolom <- function() {
    b <- ubah_bulan(ambil("bulan"))
    if (!is.na(idx$bulan_no)) {
      gagal <- is.na(b)
      b[gagal] <- ubah_bulan(ambil("bulan_no"))[gagal]
    }
    b
  }
  ada_bulan <- !is.na(idx$bulan) || !is.na(idx$bulan_no)
  
  # Data tahunan: tidak ada kolom bulan. Bulan diisi NA dan baris tetap dimuat.
  tahunan <- FALSE
  bulan_atau_na <- function() {
    if (ada_bulan) bulan_dari_kolom() else rep(NA_character_, nrow(df))
  }
  
  if (!is.na(idx$asal) && !is.na(idx$jumlah)) {
    tahunan <- !ada_bulan
    # Format C: tabel panjang
    hasil <- dplyr::bind_cols(
      dasar,
      tibble::tibble(
        asal = ubah_asal(ambil("asal")),
        bulan = bulan_atau_na(),
        jumlah_mentah = ambil("jumlah")
      )
    )
    hasil <- hasil[!dibuang, , drop = FALSE]
    
  } else if (!is.na(idx$wni) && !is.na(idx$wna)) {
    # Format B: satu baris per bulan (atau per tahun jika tanpa kolom bulan),
    # kolom WNI dan WNA terpisah
    tahunan <- !ada_bulan
    bulan <- bulan_atau_na()
    hasil <- dplyr::bind_rows(
      dplyr::bind_cols(dasar, tibble::tibble(
        asal = "WNI", bulan = bulan, jumlah_mentah = ambil("wni"))),
      dplyr::bind_cols(dasar, tibble::tibble(
        asal = "WNA", bulan = bulan, jumlah_mentah = ambil("wna")))
    )
    hasil <- hasil[!rep(dibuang, 2), , drop = FALSE]
    
  } else {
    # Format D: satu kolom per bulan
    peta <- cari_kolom_bulan(nm)
    if (is.null(peta) || nrow(peta) == 0) {
      stop(
        "Format kolom tidak dikenali. Gunakan salah satu: ",
        "(1) kolom asal + bulan + jumlah, ",
        "(2) kolom bulan + kunjungan_wni + kunjungan_wna, atau ",
        "(3) kolom per bulan seperti wni_Jan ... wna_Des.",
        call. = FALSE
      )
    }
    
    hasil <- dplyr::bind_rows(lapply(seq_len(nrow(peta)), function(i) {
      dplyr::bind_cols(dasar, tibble::tibble(
        asal = peta$asal[i],
        bulan = peta$bulan[i],
        jumlah_mentah = as.character(df[[peta$posisi[i]]])
      ))
    }))
    hasil <- hasil[!rep(dibuang, nrow(peta)), , drop = FALSE]
  }
  
  # Asal / bulan yang tidak dikenali dibuang dengan catatan.
  if (tahunan) {
    warning(
      "Data tahunan tanpa rincian bulan. Total, destinasi, dan wilayah tetap ",
      "dihitung; menu Tren dan analisis per bulan tidak tersedia untuk tahun ini.",
      call. = FALSE
    )
  }
  salah <- is.na(hasil$asal) | (!tahunan & is.na(hasil$bulan))
  if (any(salah)) {
    warning(
      sum(salah), " baris dilewati karena asal wisatawan atau bulan ",
      "tidak dikenali.", call. = FALSE
    )
    hasil <- hasil[!salah, , drop = FALSE]
  }
  
  angka <- ubah_angka(hasil$jumlah_mentah)
  
  tidak_valid <- sum(angka$status == "tidak_valid")
  if (tidak_valid > 0) {
    warning(
      tidak_valid, " nilai bukan angka (atau negatif) dianggap kosong.",
      call. = FALSE
    )
  }
  
  hasil$jumlah <- angka$nilai
  hasil$status_nilai <- angka$status
  hasil$jumlah_mentah <- NULL
  hasil
}

# Membaca satu file unggahan dan menghasilkan format panjang mentah.
#   path : lokasi file (salinan dengan nama asli)
#   nama : nama asli file
baca_file_unggahan <- function(path, nama) {
  ekstensi <- tolower(tools::file_ext(nama))
  
  if (!ekstensi %in% c("xlsx", "xls", "csv")) {
    stop("Format file harus .xlsx, .xls, atau .csv.", call. = FALSE)
  }
  
  if (ekstensi == "csv") {
    return(datar_ke_long(baca_csv(path), nama))
  }
  
  sheet <- readxl::excel_sheets(path)
  
  if ("Rekap" %in% sheet) {
    if (is.na(stringr::str_extract(nama, "20\\d{2}"))) {
      stop(
        "Tahun tidak ditemukan pada nama file. ",
        "Tambahkan tahun, misalnya Kunjungan_2025.xlsx.",
        call. = FALSE
      )
    }
    return(rekap_ke_long(path))
  }
  
  # Workbook satu sheet per tahun (tanpa rincian bulan), mis. sheet "2018".
  sheet_tahun <- sheet_bertahun(sheet)
  if (length(sheet_tahun) > 0) {
    tahunan <- tryCatch(
      baca_workbook_per_tahun(path, sheet_tahun),
      bukan_tahunan = function(e) NULL
    )
    if (!is.null(tahunan)) return(tahunan)
  }
  
  # Baris pertama berisi judul kolom: format lama, tidak diubah.
  m <- baca_mentah(path, sheet[1])
  
  if (nrow(m) == 0 || ncol(m) == 0) {
    stop("File tidak berisi baris data.", call. = FALSE)
  }
  
  if (!any(norm_kolom(m[1, ]) %in% ALIAS_KOLOM$destinasi)) {
    # Judul tabel di atas / judul kolom dua tingkat (contoh: data portal).
    dua <- cari_judul_dua_tingkat(m)
    if (!is.null(dua)) {
      return(datar_ke_long(dua_tingkat_ke_datar(m, dua, nama), nama))
    }
    
    if (data_tahunan(m)) {
      stop(
        "Data tahunan dengan kolom per tahun dalam satu sheet belum didukung. ",
        "Gunakan sheet terpisah per tahun (sheet bernama 2018, 2019, ...) ",
        "atau tabel dengan kolom tahun, destinasi, asal, dan jumlah.",
        call. = FALSE
      )
    }
    
    h <- cari_baris_judul(m)
    if (!is.na(h)) {
      return(datar_ke_long(judul_satu_tingkat_ke_datar(m, h), nama))
    }
  }
  
  tabel <- readxl::read_excel(
    path,
    sheet = sheet[1],
    col_types = "text",
    .name_repair = "minimal"
  )
  datar_ke_long(tabel, nama)
}

# ------------------------------------------------------------
# 3b. TABEL DENGAN JUDUL DI ATAS ATAU JUDUL KOLOM DUA TINGKAT
#     (dipakai hanya jika baris pertama sheet bukan judul kolom)
# ------------------------------------------------------------

# Sheet dibaca apa adanya (tanpa judul kolom). Sel dirapikan: spasi
# berlebih dibuang dan sel kosong menjadi NA.
baca_mentah <- function(path, sheet) {
  raw <- readxl::read_excel(
    path, sheet = sheet, col_names = FALSE,
    col_types = "text", .name_repair = "minimal"
  )
  m <- as.matrix(raw)
  m[] <- stringr::str_squish(m)
  m[!is.na(m) & m == ""] <- NA_character_
  m
}

# Nama bulan saja (tanpa angka), agar kolom "No" berisi 1, 2, 3 tidak
# dikira bulan.
nama_bulan_saja <- function(x) {
  unname(ALIAS_BULAN[tolower(as.character(x))])
}

# Baris judul kolom biasa (satu tingkat) yang letaknya bukan di baris 1.
cari_baris_judul <- function(m, maks = 30) {
  for (i in seq_len(min(nrow(m), maks))) {
    if (any(norm_kolom(m[i, ]) %in% ALIAS_KOLOM$destinasi)) return(i)
  }
  NA_integer_
}

# Judul dua tingkat: baris atas berisi nama bulan (sel gabungan hanya
# menyimpan nilainya di sel pertama), baris di bawahnya berisi
# Wisnus/Wisman atau WNI/WNA. Hasil: NULL jika tidak ada.
cari_judul_dua_tingkat <- function(m, maks = 30) {
  if (nrow(m) < 2) return(NULL)
  for (i in seq_len(min(nrow(m) - 1L, maks))) {
    isi <- m[i, ]
    for (j in seq_along(isi)[-1]) {
      if (is.na(isi[j])) isi[j] <- isi[j - 1]
    }
    bulan <- nama_bulan_saja(isi)
    asal <- ubah_asal(m[i + 1L, ])
    if (sum(!is.na(bulan) & !is.na(asal)) >= 2) {
      return(list(baris = i, bulan = bulan, asal = asal))
    }
  }
  NULL
}

# Data tahunan: satu baris judul memuat dua tahun atau lebih sebagai judul
# kolom (2015, 2016, ...) bersama wisnus/wisman. Tidak ada rincian bulan,
# jadi belum bisa dipakai Dashboard dan menu Tren.
data_tahunan <- function(m, maks = 15) {
  atas <- m[seq_len(min(nrow(m), maks)), , drop = FALSE]
  ada_asal <- any(!is.na(ubah_asal(as.vector(atas))))
  
  banyak_tahun <- apply(atas, 1, function(r) {
    length(unique(r[grepl("^(19|20)[0-9]{2}$", r)]))
  })
  ada_asal && any(banyak_tahun >= 2)
}

# Tahun dari judul tabel (bagian di atas dan pada baris judul); jika tidak
# ada atau ambigu, dari nama file.
cari_tahun_judul <- function(m, baris, nama_file) {
  atas <- as.vector(m[seq_len(baris), , drop = FALSE])
  atas <- atas[!is.na(atas)]
  dari_judul <- unique(stats::na.omit(
    stringr::str_extract(atas, "(?<![0-9])20[0-9]{2}(?![0-9])")
  ))
  if (length(dari_judul) == 1) return(as.integer(dari_judul))
  
  dari_nama <- stringr::str_extract(basename(nama_file), "20[0-9]{2}")
  if (!is.na(dari_nama)) return(as.integer(dari_nama))
  
  stop(
    "Tahun tidak ditemukan atau tidak jelas pada judul tabel. ",
    "Tulis tahun pada nama file, misalnya Kunjungan_2025.xlsx.",
    call. = FALSE
  )
}

# Judul dua tingkat -> tabel lebar (kolom tahun, destinasi, wni_jan, ...,
# wna_des) yang langsung dibaca datar_ke_long() sebagai format D.
dua_tingkat_ke_datar <- function(m, judul, nama_file) {
  h <- judul$baris
  
  kol_dest <- cari_kolom(
    norm_kolom(dplyr::coalesce(m[h, ], m[h + 1L, ])), "destinasi"
  )
  if (is.na(kol_dest)) {
    stop(
      "Kolom nama destinasi tidak ditemukan. Gunakan salah satu judul: ",
      paste(ALIAS_KOLOM$destinasi, collapse = ", "), ".",
      call. = FALSE
    )
  }
  
  if (nrow(m) < h + 2L) {
    stop("File tidak berisi baris data.", call. = FALSE)
  }
  isi <- m[(h + 2L):nrow(m), , drop = FALSE]
  
  # Baris total ("Jumlah") dan baris tanpa nama destinasi dibuang.
  kata_total <- c("jumlah", "total", "jumlah_total", "sub_total", "subtotal")
  awal <- isi[, seq_len(kol_dest), drop = FALSE]
  baris_total <- apply(awal, 1, function(r) {
    any(norm_kolom(r) %in% kata_total, na.rm = TRUE)
  })
  buang <- is.na(isi[, kol_dest]) | baris_total
  if (any(baris_total)) {
    warning(
      sum(baris_total), " baris total ('Jumlah') dibuang agar tidak ",
      "terhitung dua kali.", call. = FALSE
    )
  }
  isi <- isi[!buang, , drop = FALSE]
  
  pakai <- which(!is.na(judul$bulan) & !is.na(judul$asal))
  nama_kolom <- paste0(tolower(judul$asal[pakai]), "_", tolower(judul$bulan[pakai]))
  if (anyDuplicated(nama_kolom) > 0) {
    stop(
      "Judul bulan dan jenis wisatawan muncul lebih dari sekali. ",
      "Pastikan satu kolom untuk setiap bulan dan jenis wisatawan.",
      call. = FALSE
    )
  }
  
  df <- tibble::tibble(
    tahun = rep(as.character(cari_tahun_judul(m, h, nama_file)), nrow(isi)),
    destinasi = isi[, kol_dest]
  )
  for (k in seq_along(pakai)) {
    df[[nama_kolom[k]]] <- isi[, pakai[k]]
  }
  df
}

# Judul satu tingkat di baris ke-h -> tabel datar biasa (semua teks).
judul_satu_tingkat_ke_datar <- function(m, h) {
  if (nrow(m) <= h) {
    stop("File tidak berisi baris data.", call. = FALSE)
  }
  isi <- m[(h + 1L):nrow(m), , drop = FALSE]
  isi <- isi[rowSums(!is.na(isi)) > 0, , drop = FALSE]
  
  nama <- m[h, ]
  nama[is.na(nama)] <- ""
  df <- as.data.frame(isi, stringsAsFactors = FALSE)
  names(df) <- nama
  df
}

# ------------------------------------------------------------
# 3c. WORKBOOK SATU SHEET PER TAHUN (TANPA RINCIAN BULAN)
#     Contoh: sheet "2018", "2019", ... berisi nama destinasi dan kolom
#     Wisnus/Wisman. Judul, catatan sumber, dan baris kosong di sekitar
#     tabel dilewati otomatis. Sheet lain (mis. "Original") tidak dipakai.
# ------------------------------------------------------------

sheet_bertahun <- function(sheets) {
  sheets[stringr::str_detect(sheets, "^[^0-9]*(19|20)[0-9]{2}[^0-9]*$")]
}

galat_bukan_tahunan <- function(pesan) {
  structure(
    class = c("bukan_tahunan", "error", "condition"),
    list(message = pesan, call = NULL)
  )
}

baca_sheet_tahunan <- function(path, sheet, tahun) {
  m <- baca_mentah(path, sheet)
  if (nrow(m) < 2 || ncol(m) < 2) {
    stop("Sheet hampir kosong.", call. = FALSE)
  }
  
  norm <- matrix(norm_kolom(m), nrow = nrow(m))
  
  # Baris judul kolom = baris pertama yang punya kolom nama destinasi.
  baris_header <- NA_integer_
  for (i in seq_len(min(nrow(m), 30))) {
    if (!is.na(cari_kolom(norm[i, ], "destinasi"))) {
      baris_header <- i
      break
    }
  }
  if (is.na(baris_header)) {
    stop("Kolom nama destinasi tidak ditemukan.", call. = FALSE)
  }
  kol_dest <- cari_kolom(norm[baris_header, ], "destinasi")
  
  # Baris label asal (wisnus/wisman, WNI/WNA) di bawah judul kolom.
  baris_label <- NA_integer_
  kol_asal <- integer()
  nama_asal <- character()
  for (i in baris_header:min(nrow(m), baris_header + 4L)) {
    a <- unname(ALIAS_ASAL[norm[i, ]])
    if (any(!is.na(a))) {
      baris_label <- i
      kol_asal <- which(!is.na(a))
      nama_asal <- a[kol_asal]
      break
    }
  }
  if (is.na(baris_label)) {
    stop("Kolom asal wisatawan (wisnus/wisman atau WNI/WNA) tidak ditemukan.",
         call. = FALSE)
  }
  
  # Tabel yang punya kolom atau judul bulan bukan format tahunan.
  h <- norm[baris_header, ]
  atas <- as.vector(m[seq_len(baris_label), , drop = FALSE])
  if (!is.na(cari_kolom(h, "bulan")) || !is.na(cari_kolom(h, "bulan_no")) ||
      !is.null(cari_kolom_bulan(h)) ||
      sum(!is.na(nama_bulan_saja(atas))) >= 2) {
    stop(galat_bukan_tahunan("Sheet memiliki kolom bulan."))
  }
  
  if (baris_label >= nrow(m)) {
    stop("Tidak ada baris data di bawah judul kolom.", call. = FALSE)
  }
  isi <- m[(baris_label + 1L):nrow(m), , drop = FALSE]
  
  # Berhenti di baris total/sumber/catatan.
  pola_stop <- "^(source|sumber|catatan|keterangan|jumlah|total)(\\s|:|$)"
  kiri <- isi[, seq_len(min(4L, ncol(isi))), drop = FALSE]
  kena <- apply(kiri, 1, function(r) {
    any(stringr::str_detect(stringr::str_to_lower(r), pola_stop), na.rm = TRUE)
  })
  if (any(kena)) {
    isi <- isi[seq_len(which(kena)[1] - 1L), , drop = FALSE]
  }
  
  destinasi <- isi[, kol_dest]
  ada <- !is.na(destinasi) & destinasi != ""
  isi <- isi[ada, , drop = FALSE]
  destinasi <- destinasi[ada]
  
  if (length(destinasi) == 0) {
    stop("Tidak ada baris destinasi.", call. = FALSE)
  }
  
  # Nama yang sama tercatat lebih dari sekali dalam satu sheet. Jika nilainya
  # berbeda, baris diberi urutan (1, 2, ...) agar tidak saling menimpa;
  # baris dengan nilai persis sama tetap urutan 1 (duplikat dibuang kemudian).
  tanda_nilai <- apply(isi[, kol_asal, drop = FALSE], 1, paste, collapse = "|")
  kunci_baris <- kunci_nama(destinasi)
  urut_ganda <- rep(1L, length(destinasi))
  for (k in unique(kunci_baris[duplicated(kunci_baris)])) {
    pos <- which(kunci_baris == k)
    urut_ganda[pos] <- match(tanda_nilai[pos], unique(tanda_nilai[pos]))
  }
  
  dplyr::bind_rows(lapply(seq_along(kol_asal), function(j) {
    tibble::tibble(
      tahun = tahun,
      kategori = NA_character_,
      destinasi = destinasi,
      kapanewon = NA_character_,
      asal = nama_asal[j],
      bulan = NA_character_,
      jumlah_mentah = as.character(isi[, kol_asal[j]]),
      urut_ganda = urut_ganda
    )
  }))
}

# Nama wilayah dirapikan: "DENPASAR CITY" -> "Denpasar",
# "BADUNG REGENCY" -> "Badung", "KABUPATEN TABANAN" -> "Tabanan".
bersihkan_nama_wilayah <- function(x) {
  x <- stringr::str_to_lower(x)
  x <- stringr::str_remove_all(x, "\\b(city|regency|kabupaten)\\b")
  stringr::str_to_title(stringr::str_squish(x))
}

# Kunci pencocokan nama destinasi: huruf kecil, spasi dirapikan.
kunci_nama <- function(x) {
  stringr::str_to_lower(stringr::str_squish(as.character(x)))
}

# Sheet yang mengelompokkan destinasi per wilayah: baris judul wilayah
# (teks di kolom sebelum/pada kolom destinasi tanpa angka di sebelah kanannya)
# diikuti destinasi milik wilayah itu. Baris JUMLAH/TOTAL dilewati.
# Hasil: list(peta = tabel kunci-wilayah, n_ambigu) atau NULL.
baca_peta_wilayah <- function(path, sheet) {
  m <- tryCatch(baca_mentah(path, sheet), error = function(e) NULL)
  if (is.null(m) || nrow(m) < 3 || ncol(m) < 5) return(NULL)
  
  h <- cari_baris_judul(m)
  if (is.na(h) || h >= nrow(m)) return(NULL)
  
  kol_dest <- cari_kolom(norm_kolom(m[h, ]), "destinasi")
  if (is.na(kol_dest) || kol_dest < 2 || kol_dest >= ncol(m)) return(NULL)
  
  pola_akhir <- "^(source|sumber|catatan|keterangan)(\\s|:|$)"
  pola_total <- "^(jumlah|total|sub total|subtotal)(\\s|:|$)"
  
  wilayah <- NA_character_
  hasil <- list()
  
  for (i in (h + 1L):nrow(m)) {
    baris <- m[i, ]
    kiri <- baris[seq_len(min(4L, length(baris)))]
    if (any(stringr::str_detect(stringr::str_to_lower(kiri), pola_akhir),
            na.rm = TRUE)) {
      break
    }
    
    kandidat <- baris[2:kol_dest]
    kandidat <- kandidat[!is.na(kandidat)]
    kandidat <- if (length(kandidat) > 0) kandidat[1] else NA_character_
    
    ada_angka <- any(!is.na(baris[(kol_dest + 1L):length(baris)]))
    
    if (!ada_angka) {
      # Baris judul wilayah.
      if (!is.na(kandidat) &&
          !stringr::str_detect(stringr::str_to_lower(kandidat), pola_total)) {
        wilayah <- bersihkan_nama_wilayah(kandidat)
      }
    } else if (!is.na(wilayah) && !is.na(baris[kol_dest]) &&
               !stringr::str_detect(
                 stringr::str_to_lower(baris[kol_dest]), pola_total
               )) {
      hasil[[length(hasil) + 1L]] <- tibble::tibble(
        kunci = kunci_nama(baris[kol_dest]),
        wilayah = wilayah
      )
    }
  }
  
  if (length(hasil) == 0) return(NULL)
  
  peta <- dplyr::distinct(dplyr::bind_rows(hasil))
  jumlah <- table(peta$kunci)
  ambigu <- names(jumlah)[jumlah > 1]
  peta <- peta[!peta$kunci %in% ambigu, , drop = FALSE]
  
  if (nrow(peta) == 0) return(NULL)
  list(peta = peta, n_ambigu = length(ambigu))
}

baca_workbook_per_tahun <- function(path, sheet_tahun) {
  tidak_tahunan <- 0L
  
  hasil <- lapply(sheet_tahun, function(s) {
    tahun <- as.integer(stringr::str_extract(s, "(19|20)[0-9]{2}"))
    tryCatch(
      baca_sheet_tahunan(path, s, tahun),
      bukan_tahunan = function(e) {
        tidak_tahunan <<- tidak_tahunan + 1L
        NULL
      },
      error = function(e) {
        warning("Sheet '", s, "' dilewati: ", conditionMessage(e),
                call. = FALSE)
        NULL
      }
    )
  })
  hasil <- dplyr::bind_rows(hasil)
  
  if (nrow(hasil) == 0) {
    if (tidak_tahunan > 0) {
      stop(galat_bukan_tahunan("Sheet tahunan berformat bulanan."))
    }
    stop("Tidak ada sheet tahunan yang berhasil dibaca.", call. = FALSE)
  }
  
  # Teks -> angka (sel kosong tetap NA), seperti pada datar_ke_long().
  angka <- ubah_angka(hasil$jumlah_mentah)
  tidak_valid <- sum(angka$status == "tidak_valid")
  if (tidak_valid > 0) {
    warning(
      tidak_valid, " nilai bukan angka (atau negatif) dianggap kosong.",
      call. = FALSE
    )
  }
  hasil$jumlah <- angka$nilai
  hasil$status_nilai <- angka$status
  hasil$jumlah_mentah <- NULL
  
  # Wilayah: sheet tahunan tidak memuat wilayah, tetapi sheet lain di file
  # yang sama (mis. "Original") sering mengelompokkan destinasi per wilayah.
  # Wilayah dipasangkan berdasarkan nama destinasi; nama yang tidak cocok
  # atau muncul di lebih dari satu wilayah dibiarkan kosong (tidak ditebak).
  lain <- setdiff(readxl::excel_sheets(path), sheet_tahun)
  wilayah_terisi <- FALSE
  for (s in lain) {
    ref <- baca_peta_wilayah(path, s)
    if (is.null(ref)) next
    
    posisi <- match(kunci_nama(hasil$destinasi), ref$peta$kunci)
    hasil$kapanewon <- ref$peta$wilayah[posisi]
    
    nama_unik <- unique(hasil$destinasi)
    n_cocok <- length(unique(hasil$destinasi[!is.na(posisi)]))
    warning(
      "Wilayah diambil dari sheet '", s, "' berdasarkan nama destinasi (",
      n_cocok, " dari ", length(nama_unik), " destinasi cocok).",
      call. = FALSE
    )
    if (ref$n_ambigu > 0) {
      warning(
        ref$n_ambigu, " nama destinasi muncul di lebih dari satu wilayah ",
        "sehingga wilayahnya dikosongkan.", call. = FALSE
      )
    }
    wilayah_terisi <- TRUE
    lain <- setdiff(lain, s)
    break
  }
  if (!wilayah_terisi) {
    warning("Kolom wilayah tidak ditemukan; wilayah dikosongkan.", call. = FALSE)
  }
  
  # Nama ganda dengan nilai berbeda pada tahun yang sama: baris kedua dan
  # seterusnya diberi nomor. Dilakukan setelah wilayah dipasangkan (memakai
  # nama asli) dan diberitahukan pada catatan.
  ganda <- hasil$urut_ganda > 1L
  if (any(ganda)) {
    hasil$destinasi[ganda] <- paste0(
      hasil$destinasi[ganda], " (", hasil$urut_ganda[ganda], ")"
    )
    n_ganda <- length(unique(paste(hasil$tahun[ganda], hasil$destinasi[ganda])))
    warning(
      n_ganda, " nama destinasi tercatat ganda dengan nilai berbeda pada tahun ",
      "yang sama (mis. '", hasil$destinasi[ganda][1], "'). Baris kedua diberi ",
      "nomor agar tidak saling menimpa. Periksa file sumber.",
      call. = FALSE
    )
  }
  hasil$urut_ganda <- NULL
  warning("Kolom kategori tidak ditemukan; diisi 'Tidak Dikategorikan'.",
          call. = FALSE)
  warning(
    "Data tahunan tanpa rincian bulan. Total, destinasi, dan wilayah tetap ",
    "dihitung; menu Tren dan analisis per bulan tidak tersedia untuk tahun ini.",
    call. = FALSE
  )
  
  if (length(lain) > 0) {
    warning("Sheet tidak dipakai: ", paste(lain, collapse = ", "),
            " (hanya sheet bertahun yang dibaca).", call. = FALSE)
  }
  hasil
}

# ------------------------------------------------------------
# 4. PEMBERSIHAN DATA
# ------------------------------------------------------------

KUNCI_BARIS <- c("tahun", "kategori", "destinasi", "kapanewon", "asal", "bulan")

# Membuang tanda kutip pembuka/penutup dan merapikan spasi berlebih.
# "Kebon Ndeso" Wonorejo -> Kebon Ndeso Wonorejo
rapikan_teks <- function(x) {
  x <- as.character(x)
  x <- stringr::str_replace_all(x, "[\"\u201C\u201D\u201E\u201F\u00AB\u00BB]", "")
  x <- stringr::str_replace_all(x, "(^|\\s)['\u2018\u2019]+", "\\1")
  x <- stringr::str_replace_all(x, "['\u2018\u2019]+(\\s|$)", "\\1")
  stringr::str_squish(x)
}

# Merapikan hasil baca satu file menjadi format akhir aplikasi.
bersihkan_long <- function(long) {
  long <- dplyr::as_tibble(long)
  
  if (!"status_nilai" %in% names(long)) {
    long$status_nilai <- NA_character_
  }
  
  long <- long |>
    dplyr::mutate(
      tahun = suppressWarnings(as.integer(.data$tahun)),
      kategori = rapikan_teks(ubah_kategori(.data$kategori)),
      destinasi = rapikan_teks(.data$destinasi),
      kapanewon = stringr::str_to_title(rapikan_teks(.data$kapanewon)),
      asal = toupper(rapikan_teks(.data$asal)),
      bulan = as.character(.data$bulan),
      jumlah = suppressWarnings(as.numeric(.data$jumlah))
    )
  
  long$kapanewon[!is.na(long$kapanewon) & long$kapanewon == ""] <- NA_character_
  
  # Peringatkan nama wilayah yang mirip (kemungkinan salah ketik)
  n_dest <- tapply(long$destinasi, long$kapanewon,
                   function(x) length(unique(x)))
  for (w in names(n_dest)[n_dest == 1]) {
    lain <- names(n_dest)[n_dest > 1]
    mirip <- lain[as.vector(utils::adist(w, lain, ignore.case = TRUE)) == 1]
    if (length(mirip) > 0) {
      warning(
        "Wilayah '", w, "' mirip dengan '", mirip[1],
        "' dan hanya punya 1 destinasi. Periksa file sumber.",
        call. = FALSE
      )
    }
  }
  
  # Baris tanpa tahun atau tanpa nama destinasi tidak bisa dipakai.
  tak_lengkap <- is.na(long$tahun) | is.na(long$destinasi) | long$destinasi == ""
  if (any(tak_lengkap)) {
    warning(
      sum(tak_lengkap), " baris tanpa tahun atau nama destinasi dibuang.",
      call. = FALSE
    )
    long <- long[!tak_lengkap, , drop = FALSE]
  }
  
  # Alias nama destinasi (diisi di NAMA_ALIAS pada data_loader.R).
  if (length(NAMA_ALIAS) > 0) {
    posisi <- match(long$destinasi, names(NAMA_ALIAS))
    ada <- !is.na(posisi)
    long$destinasi[ada] <- unname(NAMA_ALIAS[posisi[ada]])
  }
  
  # Nilai negatif tidak valid; status dilengkapi bila belum ada.
  negatif <- !is.na(long$jumlah) & long$jumlah < 0
  long$jumlah[negatif] <- NA_real_
  
  status <- long$status_nilai
  status_kosong <- is.na(status)
  status[status_kosong] <- ifelse(is.na(long$jumlah[status_kosong]),
                                  "kosong", "valid")
  status[negatif] <- "tidak_valid"
  long$status_nilai <- status
  
  # Baris yang sama persis (kunci dan nilai) dibuang; sisanya dibiarkan.
  sama_persis <- duplicated(long[c(KUNCI_BARIS, "jumlah")])
  if (any(sama_persis)) {
    warning(
      sum(sama_persis), " baris duplikat (isi sama persis) dibuang.",
      call. = FALSE
    )
    long <- long[!sama_persis, , drop = FALSE]
  }
  
  bentrok <- sum(duplicated(long[KUNCI_BARIS]))
  if (bentrok > 0) {
    warning(
      bentrok, " baris punya destinasi, wilayah, dan bulan yang sama tetapi ",
      "nilai berbeda. Baris tetap dimuat; periksa file sumber.",
      call. = FALSE
    )
  }
  
  tanpa_wilayah <- sum(is.na(long$kapanewon))
  if (tanpa_wilayah > 0) {
    warning(tanpa_wilayah, " baris tanpa wilayah.", call. = FALSE)
  }
  
  long <- long |>
    dplyr::mutate(
      bulan_num = match(.data$bulan, MONTHS_ID),
      bulan = factor(.data$bulan, levels = MONTHS_ID),
      tanggal = as.Date(dplyr::if_else(
        is.na(.data$bulan_num) | is.na(.data$tahun),
        NA_character_,
        sprintf("%d-%02d-01", .data$tahun, .data$bulan_num)
      ))
    ) |>
    dplyr::select(
      tahun, kategori, destinasi, kapanewon, asal, bulan,
      jumlah, bulan_num, tanggal, status_nilai
    ) |>
    dplyr::arrange(tahun, kategori, destinasi, bulan_num, asal)
  
  long$bulan_num <- as.integer(long$bulan_num)
  long
}

# ------------------------------------------------------------
# 5. PENGGABUNGAN DATA
# ------------------------------------------------------------

# Menggabungkan data yang sudah ada dengan data baru.
# Jika sebuah tahun ada di keduanya, tahun itu diganti oleh data baru.
gabung_data <- function(data_lama, data_baru) {
  if (is.null(data_lama) || nrow(data_lama) == 0) {
    return(data_baru)
  }
  
  lama <- data_lama[!data_lama$tahun %in% unique(data_baru$tahun), ,
                    drop = FALSE]
  
  dplyr::bind_rows(lama, data_baru) |>
    dplyr::arrange(tahun, kategori, destinasi, bulan_num, asal)
}

# Keterangan sumber untuk daftar file di Dashboard:
# CSV, atau nama sheet Excel yang dipakai.
deskripsi_sumber <- function(path, nama) {
  if (tolower(tools::file_ext(nama)) == "csv") {
    return("CSV")
  }
  
  sheet <- tryCatch(
    readxl::excel_sheets(path),
    error = function(e) character()
  )
  
  if (length(sheet) == 0) {
    return("Excel")
  }
  
  paste0('Sheet "', if ("Rekap" %in% sheet) "Rekap" else sheet[1], '"')
}

# ------------------------------------------------------------
# 6. FUNGSI UTAMA (dipanggil dari app.R)
# ------------------------------------------------------------

# Membaca satu atau beberapa file unggahan.
#   paths     : lokasi sementara file (input$file_data$datapath)
#   names     : nama asli file       (input$file_data$name)
#   data_lama : data yang sudah dimuat sebelumnya (boleh NULL).
#               Jika diisi, hasilnya digabung; tahun yang sama diganti.
#
# Setiap file diperiksa sendiri-sendiri: file bermasalah dilewati dan
# dicatat, file yang valid tetap dimuat.
# Hasil: list(data, peringatan, dimuat, gagal, diganti).
# Jika tidak ada satu pun file berhasil, error berkelas "unggahan_gagal"
# dilempar dengan alasan per file di elemen $gagal.
baca_unggahan <- function(paths, names, data_lama = NULL) {
  if (length(paths) == 0) {
    stop("Tidak ada file yang dipilih.", call. = FALSE)
  }
  
  names <- basename(names)
  
  # Salinan sementara dengan nama asli agar nama file tetap bisa dibaca.
  folder <- tempfile("unggah_")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  
  peringatan <- character()
  gagal <- character()
  hasil <- list()
  dimuat <- character()
  tahun_dipakai <- integer()
  rincian <- list()
  
  for (i in seq_along(paths)) {
    nama <- names[i]
    
    alasan <- tryCatch({
      
      tujuan <- file.path(folder, nama)
      if (!file.copy(paths[i], tujuan, overwrite = TRUE)) {
        stop("File gagal diproses. Coba unggah ulang.", call. = FALSE)
      }
      
      data_file <- withCallingHandlers(
        {
          mentah <- tryCatch(
            baca_file_unggahan(tujuan, nama),
            error = function(e) {
              pesan <- conditionMessage(e)
              if (grepl("not found", pesan, fixed = TRUE)) {
                pesan <- "Sheet tidak ditemukan"
              }
              stop(sub("[.]?\\s*$", ".", pesan), call. = FALSE)
            }
          )
          bersihkan_long(mentah)
        },
        warning = function(w) {
          peringatan <<- c(peringatan, paste0(nama, ": ", conditionMessage(w)))
          invokeRestart("muffleWarning")
        }
      )
      
      if (nrow(data_file) == 0) {
        stop("Tidak ada baris destinasi yang berhasil dibaca.", call. = FALSE)
      }
      
      bentrok <- intersect(unique(data_file$tahun), tahun_dipakai)
      if (length(bentrok) > 0) {
        stop(
          "Tahun ", paste(bentrok, collapse = ", "),
          " sudah dimuat dari file lain. ",
          "Unggah satu file untuk setiap tahun.",
          call. = FALSE
        )
      }
      
      hasil[[length(hasil) + 1]] <- data_file
      tahun_dipakai <- c(tahun_dipakai, unique(data_file$tahun))
      dimuat <- c(dimuat, nama)
      rincian[[length(rincian) + 1]] <- list(
        nama = nama,
        tahun = sort(unique(data_file$tahun)),
        sumber = deskripsi_sumber(tujuan, nama)
      )
      NULL
      
    }, error = function(e) conditionMessage(e))
    
    if (!is.null(alasan)) {
      gagal[nama] <- alasan
    }
  }
  
  if (length(hasil) == 0) {
    stop(structure(
      class = c("unggahan_gagal", "error", "condition"),
      list(
        message = paste(paste0(names(gagal), ": ", gagal), collapse = " | "),
        call = NULL,
        gagal = paste0(names(gagal), ": ", gagal)
      )
    ))
  }
  
  data_baru <- dplyr::bind_rows(hasil)
  
  diganti <- if (is.null(data_lama)) {
    integer()
  } else {
    intersect(unique(data_lama$tahun), unique(data_baru$tahun))
  }
  
  if (length(diganti) > 0) {
    peringatan <- c(
      peringatan,
      paste0("Data tahun ", paste(diganti, collapse = ", "),
             " diperbarui dengan file terbaru.")
    )
  }
  
  list(
    data = gabung_data(data_lama, data_baru),
    peringatan = unique(peringatan),
    dimuat = dimuat,
    rincian = rincian,
    gagal = if (length(gagal)) paste0(names(gagal), ": ", gagal) else character(),
    diganti = diganti
  )
}