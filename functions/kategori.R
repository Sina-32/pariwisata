# functions/kategorisasi.R
# ============================================================
# KATEGORISASI OTOMATIS DESTINASI (Anggota 1)
#
# Hanya berisi fungsi (tanpa tampilan). Urutan prioritas kategori:
#   1. Perbaikan manual dari pengguna
#   2. Kategori asli dari file (lewat pemetaan jika ada)
#   3. Klasifikasi kata kunci pada nama (dan deskripsi bila ada)
#   4. "Belum Dikategorikan"
#
# Satu baris pemeriksaan = satu kombinasi
#   destinasi + wilayah + kategori sumber.
# Struktur data utama TIDAK berubah: terapkan_kategori() hanya mengganti
# isi kolom `kategori`, tanpa menambah atau menghapus kolom.
# ============================================================

LABEL_BELUM <- "Belum Dikategorikan"
LABEL_LAMA  <- "Tidak Dikategorikan"   # label lama dari proses unggah
FILE_ATURAN <- file.path("data", "aturan_kategori.rds")


# ------------------------------------------------------------
# 1. ATURAN BAWAAN
# ------------------------------------------------------------

# kategori : daftar kategori -> kata kunci (huruf kecil)
# pemetaan : kategori asli dari file -> kategori aplikasi
aturan_bawaan <- function() {
  list(
    kategori = list(
      "Wisata Alam" = c(
        "pantai", "gunung", "bukit", "air terjun", "curug", "goa", "gua",
        "hutan", "danau", "telaga", "sungai", "embung", "waduk",
        "taman nasional", "alam", "ekologi", "ekowisata", "agrowisata",
        "kebun teh", "kebun buah", "sawah", "savana", "lava", "kawah",
        "tebing", "panorama", "pemandangan", "camping", "perkemahan",
        "sendang", "mata air", "arung jeram", "rafting", "geopark", "hiking",
        "pegunungan", "gardu pandang", "hills", "lagoon", "volcano",
        "ceking", "tegalalang", "sangeh", "monkey forest", "jatiluwih",
        "terasering", "kintamani", "batur", "air panas", "tukad", "tanjung",
        "teluk", "nusa", "pulau", "lembah", "wanara wana", "kebun raya",
        "jati luwih", "water blow", "pancoran solas", "air sanih",
        "tulamben", "yeh malet", "tamblingan", "alas", "menjangan",
        "jemeluk", "amed", "padangbai", "hidden canyon", "bunut bolong",
        "putung", "puncak", "green cliff", "bendungan", "taman edelweis",
        "candi kusuma", "p candi kusuma", "candi dasa", "dasa", "maha gangga",
        "mantu cager", "kubu"
      ),
      "Wisata Budaya" = c(
        "penulisan", "festival", "candi tebing", "tcec",
        "candi", "museum", "keraton", "kraton", "situs", "budaya", "sejarah",
        "monumen", "makam", "petilasan", "benteng", "heritage", "masjid",
        "gereja", "pura", "vihara", "klenteng", "tradisional", "tradisi",
        "batik", "gamelan", "wayang", "joglo", "desa wisata", "kampung",
        "cagar budaya", "pendopo", "arca", "prasasti", "sanggar", "tugu",
        "puri", "besakih", "lempuyang", "taman ayun", "taman ujung",
        "tirta gangga", "tirta empul", "gn kawi", "tampak siring",
        "tanah lot", "pelinggih", "uluwatu", "penglipuran", "ulun danu",
        "pulaki", "tenganan", "rambut siwi", "sekaa", "barong", "keris",
        "mengening", "kirtya", "kertya", "yeh pulu", "truyan", "dukuh",
        "penaban", "penulisan", "festival", "candi tebing"
      ),
      "Wisata Buatan" = c(
        "waterpark", "water park", "waterboom", "waterland", "kolam renang",
        "taman bermain", "playground", "wahana", "taman hiburan",
        "theme park", "mall", "kebun binatang", "zoo", "outbound", "studio",
        "galeri", "spot foto", "kuliner", "cafe", "kafe", "resto",
        "restoran", "taman edukasi", "park", "pasar", "kids", "fun", "farm",
        "resort", "hotel", "rumah hantu", "funtastic", "land", "safari",
        "pelabuhan", "gajah taro", "taman inspirasi", "big garden",
        "taman burung", "orchid garden", "khrisna", "kebon vintage", "ps",
        "taman kupu", "cruise", "kapal", "nirwana garden"
      )
    ),
    pemetaan = character()
  )
}


# ------------------------------------------------------------
# 2. PEMBANTU TEKS
# ------------------------------------------------------------

# Huruf kecil, simbol menjadi spasi, spasi berlebih dirapikan.
normalisasi_teks <- function(x) {
  x <- tolower(as.character(x))
  x <- stringr::str_replace_all(x, "[^a-z0-9]+", " ")
  stringr::str_squish(x)
}

# Kunci destinasi: nama + wilayah (nama sama di wilayah berbeda = beda).
kunci_destinasi <- function(destinasi, wilayah) {
  paste(
    as.character(destinasi),
    dplyr::coalesce(as.character(wilayah), ""),
    sep = "|||"
  )
}

# Kunci baris pemeriksaan: nama + wilayah + kategori sumber.
kunci_baris <- function(destinasi, wilayah, kategori) {
  paste(
    kunci_destinasi(destinasi, wilayah),
    dplyr::coalesce(as.character(kategori), ""),
    sep = "|||"
  )
}

# Apakah kategori dari file bisa dianggap ada isinya?
kategori_sumber_valid <- function(x) {
  x <- stringr::str_squish(as.character(x))
  !is.na(x) & x != "" & !x %in% c(LABEL_BELUM, LABEL_LAMA)
}

# Terapkan pemetaan kategori sumber (tidak peka huruf besar/kecil).
# Kategori yang tidak ada di pemetaan dibiarkan seperti aslinya.
terjemahkan_kategori <- function(x, pemetaan) {
  x <- stringr::str_squish(as.character(x))
  if (length(pemetaan) == 0 || is.null(names(pemetaan))) {
    return(x)
  }
  posisi <- match(tolower(x), tolower(names(pemetaan)))
  hasil <- x
  ada <- !is.na(posisi)
  hasil[ada] <- unname(pemetaan[posisi[ada]])
  hasil
}


# ------------------------------------------------------------
# 3. KLASIFIKASI KATA KUNCI
# ------------------------------------------------------------

# Menghitung berapa kata kunci yang cocok pada setiap teks.
# Kecocokan harus utuh per kata/frasa ("gua" tidak cocok dengan "gunung").
# teks sudah dinormalisasi. Hasil: list(n, kata).
hitung_cocok <- function(teks, kata) {
  n_teks <- length(teks)
  
  if (n_teks == 0) {
    return(list(n = integer(), kata = character()))
  }
  
  kata <- unique(normalisasi_teks(kata))
  kata <- kata[!is.na(kata) & kata != ""]
  
  if (length(kata) == 0) {
    return(list(n = integer(n_teks), kata = rep("", n_teks)))
  }
  
  cocok <- matrix(FALSE, nrow = n_teks, ncol = length(kata))
  
  for (j in seq_along(kata)) {
    cocok[, j] <- stringr::str_detect(
      teks,
      paste0("(^| )", kata[j], "( |$)")
    )
  }
  
  list(
    n = as.integer(rowSums(cocok)),
    kata = vapply(
      seq_len(n_teks),
      function(i) paste(kata[cocok[i, ]], collapse = ", "),
      character(1)
    )
  )
}

# Klasifikasi berdasarkan kata kunci.
# Kata pada NAMA bernilai 2, pada DESKRIPSI bernilai 1.
# Kategori dengan skor tertinggi menang. Skor seri = "Ambigu" dan hasilnya
# tetap "Belum Dikategorikan" agar pengguna yang memutuskan.
# Hasil: data frame (kategori, status, kata_cocok), satu baris per nama.
#   status: "Cocok", "Ambigu", atau "Tidak cocok".
klasifikasi_kata_kunci <- function(nama, deskripsi = NULL,
                                   aturan = aturan_bawaan()) {
  n <- length(nama)
  
  kosong <- tibble::tibble(
    kategori = character(),
    status = character(),
    kata_cocok = character()
  )
  
  if (n == 0) {
    return(kosong)
  }
  
  kat <- names(aturan$kategori)
  
  if (length(kat) == 0) {
    return(tibble::tibble(
      kategori = rep(LABEL_BELUM, n),
      status = rep("Tidak cocok", n),
      kata_cocok = rep("", n)
    ))
  }
  
  nama_n <- normalisasi_teks(nama)
  nama_n[is.na(nama_n)] <- ""
  
  if (is.null(deskripsi)) {
    desk_n <- rep("", n)
  } else {
    desk_n <- normalisasi_teks(deskripsi)
    desk_n[is.na(desk_n)] <- ""
  }
  
  skor <- matrix(0, nrow = n, ncol = length(kat))
  kata_cocok <- matrix("", nrow = n, ncol = length(kat))
  
  for (j in seq_along(kat)) {
    a <- hitung_cocok(nama_n, aturan$kategori[[j]])
    b <- hitung_cocok(desk_n, aturan$kategori[[j]])
    
    skor[, j] <- 2 * a$n + b$n
    
    gabung <- paste(a$kata, b$kata, sep = ", ")
    gabung <- stringr::str_remove_all(gabung, "^, |, $")
    kata_cocok[, j] <- ifelse(gabung == ",", "", gabung)
  }
  
  maks <- apply(skor, 1, max)
  juara <- rowSums(skor == maks & maks > 0)
  posisi <- max.col(skor, ties.method = "first")
  
  status <- ifelse(maks == 0, "Tidak cocok", ifelse(juara > 1, "Ambigu", "Cocok"))
  
  hasil_kategori <- ifelse(status == "Cocok", kat[posisi], LABEL_BELUM)
  
  hasil_kata <- vapply(seq_len(n), function(i) {
    if (status[i] == "Tidak cocok") {
      return("")
    }
    if (status[i] == "Cocok") {
      return(kata_cocok[i, posisi[i]])
    }
    seri <- which(skor[i, ] == maks[i])
    paste(paste0(kat[seri], ": ", kata_cocok[i, seri]), collapse = " | ")
  }, character(1))
  
  tibble::tibble(
    kategori = hasil_kategori,
    status = status,
    kata_cocok = hasil_kata
  )
}


# ------------------------------------------------------------
# 4. TABEL KATEGORISASI (dasar preview dan penerapan)
# ------------------------------------------------------------

# Satu baris per kombinasi destinasi + wilayah + kategori sumber.
#   data      : data panjang aplikasi (kolom destinasi, kapanewon, kategori)
#   aturan    : hasil aturan_bawaan() atau aturan buatan pengguna
#   perbaikan : vektor bernama; nama = kunci_destinasi(), isi = kategori
#   deskripsi : data frame (destinasi, kapanewon, deskripsi), boleh NULL
# Kolom hasil: destinasi, kapanewon, kategori_sumber, kategori, metode,
#   kata_cocok, catatan, kunci, kunci_baris.
#   metode: "Manual", "Sumber", "Kata kunci", atau "Belum".
tabel_kategorisasi <- function(data, aturan = aturan_bawaan(),
                               perbaikan = NULL, deskripsi = NULL) {
  
  kolom_hasil <- tibble::tibble(
    destinasi = character(), kapanewon = character(),
    kategori_sumber = character(), kategori = character(),
    metode = character(), kata_cocok = character(),
    catatan = character(), kunci = character(), kunci_baris = character()
  )
  
  if (is.null(data) || nrow(data) == 0) {
    return(kolom_hasil)
  }
  
  d <- dplyr::as_tibble(data)
  
  dasar <- dplyr::distinct(tibble::tibble(
    destinasi = as.character(d$destinasi),
    kapanewon = as.character(d$kapanewon),
    kategori_sumber = stringr::str_squish(as.character(d$kategori))
  ))
  
  n <- nrow(dasar)
  dasar$kunci <- kunci_destinasi(dasar$destinasi, dasar$kapanewon)
  dasar$kunci_baris <- kunci_baris(
    dasar$destinasi, dasar$kapanewon, dasar$kategori_sumber
  )
  
  # Deskripsi (opsional) dicocokkan lewat nama + wilayah
  desk <- rep("", n)
  if (!is.null(deskripsi) && nrow(deskripsi) > 0) {
    kd <- kunci_destinasi(deskripsi$destinasi, deskripsi$kapanewon)
    desk <- dplyr::coalesce(
      as.character(deskripsi$deskripsi[match(dasar$kunci, kd)]), ""
    )
  }
  
  kk <- klasifikasi_kata_kunci(dasar$destinasi, desk, aturan)
  
  sumber_ok <- kategori_sumber_valid(dasar$kategori_sumber)
  dari_sumber <- terjemahkan_kategori(dasar$kategori_sumber, aturan$pemetaan)
  
  manual <- rep(NA_character_, n)
  if (length(perbaikan) > 0 && !is.null(names(perbaikan))) {
    manual <- unname(perbaikan[dasar$kunci])
  }
  ada_manual <- !is.na(manual) & manual != ""
  
  dasar$metode <- ifelse(
    ada_manual, "Manual",
    ifelse(sumber_ok, "Sumber",
           ifelse(kk$status == "Cocok", "Kata kunci", "Belum"))
  )
  
  dasar$kategori <- ifelse(
    ada_manual, manual,
    ifelse(sumber_ok, dari_sumber, kk$kategori)
  )
  
  dasar$kata_cocok <- ifelse(dasar$metode %in% c("Kata kunci", "Belum"),
                             kk$kata_cocok, "")
  
  dasar$catatan <- ifelse(
    dasar$metode == "Belum" & kk$status == "Ambigu",
    "Cocok dengan lebih dari satu kategori; pilih manual.",
    ifelse(dasar$metode == "Belum", "Tidak ada kata kunci yang cocok.", "")
  )
  
  dplyr::select(
    dasar,
    destinasi, kapanewon, kategori_sumber, kategori,
    metode, kata_cocok, catatan, kunci, kunci_baris
  )
}

# Mengganti kolom `kategori` pada data sesuai tabel kategorisasi.
# Kolom lain dan jumlah baris tidak berubah.
terapkan_kategori <- function(data, aturan = aturan_bawaan(),
                              perbaikan = NULL, deskripsi = NULL) {
  if (is.null(data) || nrow(data) == 0) {
    return(data)
  }
  
  tab <- tabel_kategorisasi(data, aturan, perbaikan, deskripsi)
  
  kunci <- kunci_baris(
    data$destinasi,
    data$kapanewon,
    stringr::str_squish(as.character(data$kategori))
  )
  
  baru <- tab$kategori[match(kunci, tab$kunci_baris)]
  baru[is.na(baru)] <- LABEL_BELUM
  
  data$kategori <- baru
  data
}


# ------------------------------------------------------------
# 5. VALIDASI HASIL KATEGORISASI
# ------------------------------------------------------------

# Hasil: list(ringkasan, pesan, belum)
#   ringkasan : jumlah baris per metode
#   pesan     : tabel (tingkat, pesan); tingkat "peringatan" atau "info"
#   belum     : baris yang masih Belum Dikategorikan
validasi_kategorisasi <- function(tab, aturan = aturan_bawaan()) {
  
  pesan <- tibble::tibble(tingkat = character(), pesan = character())
  
  tambah <- function(tingkat, teks) {
    pesan <<- dplyr::bind_rows(
      pesan, tibble::tibble(tingkat = tingkat, pesan = teks)
    )
  }
  
  if (is.null(tab) || nrow(tab) == 0) {
    return(list(
      ringkasan = tibble::tibble(metode = character(), jumlah = integer()),
      pesan = pesan,
      belum = tab
    ))
  }
  
  ringkasan <- dplyr::count(tab, metode, name = "jumlah")
  belum <- tab[tab$metode == "Belum", , drop = FALSE]
  
  if (nrow(belum) > 0) {
    tambah(
      "peringatan",
      paste0(
        nrow(belum), " dari ", nrow(tab),
        " destinasi masih \"", LABEL_BELUM,
        "\". Tambahkan kata kunci atau pilih kategori secara manual."
      )
    )
  }
  
  kat_app <- names(aturan$kategori)
  
  asing <- sort(unique(tab$kategori[
    !tab$kategori %in% c(kat_app, LABEL_BELUM)
  ]))
  
  if (length(asing) > 0) {
    tambah(
      "info",
      paste0(
        "Kategori dari file yang belum ada di daftar kategori aplikasi ",
        "(dipertahankan apa adanya): ",
        paste(asing, collapse = ", "),
        ". Buat kategori baru atau pemetaan jika ingin menyatukannya."
      )
    )
  }
  
  tanpa_kata <- kat_app[vapply(
    aturan$kategori, function(k) length(k) == 0, logical(1)
  )]
  
  if (length(tanpa_kata) > 0) {
    tambah(
      "peringatan",
      paste0(
        "Kategori tanpa kata kunci: ", paste(tanpa_kata, collapse = ", "),
        ". Kategori ini hanya bisa diisi dari file atau secara manual."
      )
    )
  }
  
  # Satu destinasi dengan kategori berbeda pada beberapa baris
  ganda <- tab |>
    dplyr::group_by(.data$kunci) |>
    dplyr::summarise(
      n_kategori = dplyr::n_distinct(.data$kategori),
      .groups = "drop"
    ) |>
    dplyr::filter(.data$n_kategori > 1)
  
  if (nrow(ganda) > 0) {
    tambah(
      "info",
      paste0(
        nrow(ganda), " destinasi tercatat dengan lebih dari satu kategori. ",
        "Datanya tetap dijumlahkan per destinasi."
      )
    )
  }
  
  list(ringkasan = ringkasan, pesan = pesan, belum = belum)
}


# ------------------------------------------------------------
# 6. MERAPIKAN, MENYIMPAN, DAN MEMUAT ATURAN
# ------------------------------------------------------------

# Membuang nama kategori kosong atau ganda, merapikan kata kunci,
# dan membuang pemetaan yang tidak lengkap.
rapikan_aturan <- function(aturan) {
  kat <- aturan$kategori
  
  if (length(kat) == 0 || is.null(names(kat))) {
    kat <- list()
  } else {
    nama <- stringr::str_squish(names(kat))
    simpan <- !is.na(nama) & nama != "" & !duplicated(tolower(nama))
    kat <- kat[simpan]
    names(kat) <- nama[simpan]
    kat <- lapply(kat, function(k) {
      k <- normalisasi_teks(k)
      unique(k[!is.na(k) & k != ""])
    })
  }
  
  pem <- aturan$pemetaan
  
  if (length(pem) == 0 || is.null(names(pem))) {
    pem <- character()
  } else {
    asal <- stringr::str_squish(names(pem))
    tujuan <- stringr::str_squish(as.character(pem))
    simpan <- !is.na(asal) & asal != "" & !is.na(tujuan) & tujuan != ""
    pem <- stats::setNames(tujuan[simpan], asal[simpan])
  }
  
  list(kategori = kat, pemetaan = pem)
}

simpan_aturan <- function(aturan, perbaikan = character(),
                          file = FILE_ATURAN) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  
  saveRDS(
    list(aturan = rapikan_aturan(aturan), perbaikan = perbaikan),
    file
  )
  
  invisible(TRUE)
}

# Memuat aturan tersimpan. Jika file tidak ada atau rusak, dipakai aturan bawaan.
muat_aturan <- function(file = FILE_ATURAN) {
  bawaan <- list(aturan = aturan_bawaan(), perbaikan = character())
  
  if (!file.exists(file)) {
    return(bawaan)
  }
  
  x <- tryCatch(readRDS(file), error = function(e) NULL)
  
  if (!is.list(x) || is.null(x$aturan) || is.null(x$aturan$kategori)) {
    return(bawaan)
  }
  
  perbaikan <- x$perbaikan
  
  if (is.null(perbaikan)) {
    perbaikan <- character()
  }
  
  list(aturan = rapikan_aturan(x$aturan), perbaikan = perbaikan)
}