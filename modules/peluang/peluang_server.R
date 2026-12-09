# ============================================================
# PELUANG PENGEMBANGAN - SERVER (Anggota 3)
# Seluruh perhitungan menggunakan semua tahun yang diunggah.
# Tahun tidak mengikuti filter global pada header.
# ============================================================


# ------------------------------------------------------------
# Pembentukan unit data tahunan
# ------------------------------------------------------------

# Satu unit destinasi-kategori-tahun harus memiliki 12 bulan x WNI/WNA.
# Tahun yang tidak lengkap tidak dipakai pada ringkasan kumulatif.
pel_unit_tahun <- function(data) {
  d <- normalisasi_data_wilayah(data)
  
  kosong_kategori <- tibble::tibble(
    tahun = integer(),
    destinasi = character(),
    wilayah = character(),
    kategori = character(),
    n_baris = integer(),
    n_kombinasi = integer(),
    n_kosong = integer(),
    kombinasi_valid = logical(),
    total_raw = double(),
    wni_raw = double(),
    wna_raw = double(),
    lengkap = logical(),
    total = double(),
    wni = double(),
    wna = double(),
    key = character(),
    key_year = character()
  )
  
  kosong_destinasi <- tibble::tibble(
    tahun = integer(), destinasi = character(), wilayah = character(),
    kategori = character(), key = character(), key_year = character(),
    n_kategori = integer(), n_kosong = integer(), lengkap = logical(),
    total = double(), wni = double(), wna = double()
  )
  
  if (is.null(d) || nrow(d) == 0L) {
    return(list(kategori = kosong_kategori, destinasi = kosong_destinasi))
  }
  
  d$tahun <- as.integer(d$tahun)
  d$bulan_num <- as.integer(d$bulan_num)
  d$asal <- toupper(trimws(as.character(d$asal)))
  d$kategori <- as.character(d$kategori)
  d$wilayah <- trimws(as.character(d$wilayah))
  d$destinasi <- trimws(as.character(d$destinasi))
  d$asal <- toupper(trimws(as.character(d$asal)))
  
  d <- d[
    !is.na(d$tahun) &
      !is.na(d$destinasi) & nzchar(d$destinasi) &
      !is.na(d$wilayah) & nzchar(d$wilayah) &
      tolower(d$wilayah) != "tidak tercatat",
    ,
    drop = FALSE
  ]
  
  if (nrow(d) == 0L) {
    return(list(kategori = kosong_kategori, destinasi = kosong_destinasi))
  }
  
  per_kategori <- d |>
    dplyr::group_by(
      .data$tahun, .data$destinasi, .data$wilayah, .data$kategori
    ) |>
    dplyr::summarise(
      n_baris = dplyr::n(),
      n_kombinasi = dplyr::n_distinct(
        paste(.data$bulan_num, .data$asal, sep = "|||")
      ),
      n_kosong = sum(is.na(.data$jumlah) | !is.finite(.data$jumlah)),
      kombinasi_valid = all(
        !is.na(.data$kategori) & trimws(as.character(.data$kategori)) != "" &
          !is.na(.data$bulan_num) & .data$bulan_num %in% 1:12 &
          !is.na(.data$asal) & .data$asal %in% c("WNI", "WNA")
      ),
      total_raw = sum(.data$jumlah, na.rm = TRUE),
      wni_raw = sum(.data$jumlah[.data$asal == "WNI"], na.rm = TRUE),
      wna_raw = sum(.data$jumlah[.data$asal == "WNA"], na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      lengkap = .data$n_baris == 24L &
        .data$n_kombinasi == 24L &
        .data$n_kosong == 0L &
        .data$kombinasi_valid,
      total = ifelse(.data$lengkap, .data$total_raw, NA_real_),
      wni = ifelse(.data$lengkap, .data$wni_raw, NA_real_),
      wna = ifelse(.data$lengkap, .data$wna_raw, NA_real_),
      key = paste(.data$destinasi, .data$wilayah, sep = "|||"),
      key_year = paste(
        .data$tahun, .data$destinasi, .data$wilayah,
        .data$kategori, sep = "|||"
      )
    )
  
  per_destinasi <- per_kategori |>
    dplyr::group_by(.data$tahun, .data$destinasi, .data$wilayah) |>
    dplyr::summarise(
      n_kategori = dplyr::n(),
      kategori = paste(
        sort(unique(stats::na.omit(as.character(.data$kategori)))),
        collapse = " / "
      ),
      lengkap = dplyr::n() > 0L && all(.data$lengkap),
      n_kosong = sum(.data$n_kosong),
      total = if (all(.data$lengkap)) sum(.data$total) else NA_real_,
      wni = if (all(.data$lengkap)) sum(.data$wni) else NA_real_,
      wna = if (all(.data$lengkap)) sum(.data$wna) else NA_real_,
      .groups = "drop"
    ) |>
    dplyr::mutate(
      key = paste(.data$destinasi, .data$wilayah, sep = "|||"),
      key_year = paste(.data$tahun, .data$key, sep = "|||")
    )
  
  list(kategori = per_kategori, destinasi = per_destinasi)
}


# ------------------------------------------------------------
# Ringkasan semua tahun untuk objek analisis
# ------------------------------------------------------------

# Membentuk satu baris per tahun untuk setiap objek yang dipilih.
# "lengkap" bernilai TRUE hanya jika seluruh unit dalam objek-tahun lengkap.
pel_group_years <- function(units, group) {
  if (group == "kategori") {
    x <- units$kategori
    x$obj <- as.character(x$kategori)
    x$unit_key <- paste(x$destinasi, x$wilayah, sep = "|||")
    x$nilai <- x$total
  } else {
    x <- units$destinasi
    x$unit_key <- x$key
    x$nilai <- x$total
    
    if (group == "wilayah") {
      x$obj <- as.character(x$wilayah)
    } else {
      x$obj <- paste(x$destinasi, "\u2014", x$wilayah)
    }
  }
  
  x <- x[
    !is.na(x$obj) & trimws(x$obj) != "",
    ,
    drop = FALSE
  ]
  
  if (nrow(x) == 0L) {
    return(tibble::tibble(
      tahun = integer(), obj = character(), n_destinasi = integer(),
      lengkap = logical(), total = double(), n_kosong = integer(),
      dest_keys = list()
    ))
  }
  
  x |>
    dplyr::group_by(.data$tahun, .data$obj) |>
    dplyr::summarise(
      n_destinasi = dplyr::n_distinct(.data$unit_key),
      lengkap = all(.data$lengkap),
      total = if (all(.data$lengkap)) sum(.data$nilai) else NA_real_,
      n_kosong = sum(.data$n_kosong),
      dest_keys = list(sort(unique(.data$unit_key))),
      .groups = "drop"
    ) |>
    dplyr::arrange(.data$obj, .data$tahun)
}


# Rekapitulasi kumulatif. Rata-rata = total / jumlah observasi destinasi-tahun.
pel_ringkas_semua_tahun <- function(data, group, exclude_key = NULL) {
  # Untuk usulan pengembangan destinasi lama, objek yang dipilih
  # dikeluarkan agar benchmark wilayah/kategori benar-benar berasal
  # dari destinasi lain.
  d <- normalisasi_data_wilayah(data)
  if (!is.null(exclude_key) && length(exclude_key) == 1L &&
      !is.na(exclude_key) && nzchar(exclude_key) &&
      !is.null(d) && nrow(d) > 0L) {
    key_data <- paste(d$destinasi, d$wilayah, sep = "|||")
    d <- d[key_data != exclude_key, , drop = FALSE]
  }
  units <- pel_unit_tahun(d)
  per_tahun <- pel_group_years(units, group)
  
  if (nrow(per_tahun) == 0L) {
    return(list(
      tabel = tibble::tibble(),
      per_tahun = per_tahun,
      catatan = "Belum ada data yang dapat dianalisis."
    ))
  }
  
  objek <- unique(per_tahun$obj)
  
  rows <- lapply(objek, function(nama) {
    semua <- per_tahun[per_tahun$obj == nama, , drop = FALSE]
    valid <- semua[
      semua$lengkap & !is.na(semua$total) & is.finite(semua$total),
      ,
      drop = FALSE
    ]
    
    tahun_pakai <- sort(unique(valid$tahun))
    total <- if (nrow(valid) > 0L) sum(valid$total) else NA_real_
    jumlah_destinasi_tahun <- if (nrow(valid) > 0L) {
      sum(valid$n_destinasi)
    } else {
      0L
    }
    keys <- if (nrow(semua) > 0L) unique(unlist(semua$dest_keys)) else character()
    jumlah_destinasi <- length(keys)
    
    tren <- NA_real_
    if (length(tahun_pakai) >= 2L) {
      awal <- valid[which.min(valid$tahun), , drop = FALSE]
      akhir <- valid[which.max(valid$tahun), , drop = FALSE]
      if (is.finite(awal$total[1]) && awal$total[1] > 0 &&
          is.finite(akhir$total[1])) {
        tren <- 100 * (akhir$total[1] - awal$total[1]) / awal$total[1]
      }
    }
    
    tren_text <- if (is.na(tren)) {
      "Belum tersedia"
    } else if (tren > 0) {
      "Meningkat"
    } else if (tren < 0) {
      "Menurun"
    } else {
      "Stabil"
    }
    
    tibble::tibble(
      obj = nama,
      n_destinasi = jumlah_destinasi,
      n_destinasi_tahun = jumlah_destinasi_tahun,
      total = total,
      rata_per_destinasi_tahun = if (
        jumlah_destinasi_tahun > 0L && !is.na(total)
      ) total / jumlah_destinasi_tahun else NA_real_,
      tahun_dipakai = length(tahun_pakai),
      daftar_tahun = paste(tahun_pakai, collapse = ", "),
      tahun_diamati = nrow(semua),
      tahun_tidak_lengkap = sum(!semua$lengkap),
      tren_pct = tren,
      tren = tren_text,
      status = if (length(tahun_pakai) == 0L) {
        "Tidak ada tahun lengkap"
      } else if (sum(!semua$lengkap) > 0L) {
        "Sebagian tahun tidak lengkap; tahun tersebut dikecualikan"
      } else {
        "Semua tahun yang tercatat lengkap"
      }
    )
  })
  
  tabel <- dplyr::bind_rows(rows)
  total_semua <- sum(tabel$total, na.rm = TRUE)
  
  # Kontribusi hanya dihitung bila setiap objek memiliki setidaknya
  # satu tahun lengkap. Kolom tahun_dipakai memperlihatkan perbedaan cakupan.
  if (total_semua > 0) {
    tabel$kontribusi <- ifelse(
      !is.na(tabel$total),
      100 * tabel$total / total_semua,
      NA_real_
    )
  } else {
    tabel$kontribusi <- NA_real_
  }
  
  tabel <- tabel |>
    dplyr::arrange(dplyr::desc(.data$total), .data$obj)
  
  list(
    tabel = tabel,
    per_tahun = per_tahun,
    catatan = paste(
      "Total dan kontribusi dihitung dari tahun lengkap yang tersedia pada setiap objek.",
      "Jumlah tahun yang dipakai ditampilkan karena cakupan antarobjek dapat berbeda."
    )
  )
}


# ------------------------------------------------------------
# Fungsi tren dan pembanding usulan
# ------------------------------------------------------------

pel_riwayat_kombinasi <- function(units_kategori, wilayah, kategori,
                                  target_key = NULL) {
  x <- units_kategori[
    !is.na(units_kategori$wilayah) &
      units_kategori$wilayah == wilayah &
      !is.na(units_kategori$kategori) &
      units_kategori$kategori == kategori,
    ,
    drop = FALSE
  ]
  
  if (!is.null(target_key) && length(target_key) == 1L &&
      !is.na(target_key) && nzchar(target_key)) {
    x <- x[x$key != target_key, , drop = FALSE]
  }
  
  if (nrow(x) == 0L) {
    return(tibble::tibble(
      tahun = integer(), n_destinasi = integer(),
      lengkap = logical(), total = double(), rata = double(),
      n_kosong = integer(), dest_keys = list()
    ))
  }
  
  x |>
    dplyr::group_by(.data$tahun) |>
    dplyr::summarise(
      n_destinasi = dplyr::n_distinct(.data$key),
      lengkap = all(.data$lengkap),
      total = if (all(.data$lengkap)) sum(.data$total) else NA_real_,
      rata = if (all(.data$lengkap) && dplyr::n() > 0L) {
        sum(.data$total) / dplyr::n_distinct(.data$key)
      } else {
        NA_real_
      },
      n_kosong = sum(.data$n_kosong),
      dest_keys = list(sort(unique(.data$key))),
      .groups = "drop"
    ) |>
    dplyr::arrange(.data$tahun)
}


pel_riwayat_destinasi <- function(units_destinasi, target_key,
                                  kategori = NULL) {
  x <- units_destinasi[units_destinasi$key == target_key, , drop = FALSE]
  
  if (!is.null(kategori) && length(kategori) == 1L && nzchar(kategori)) {
    # Untuk destinasi berkategori lebih dari satu, riwayat per kategori
    # dihitung dari unit kategori di fungsi pemanggil.
    return(x)
  }
  
  x[order(x$tahun), , drop = FALSE]
}


pel_ringkas_riwayat <- function(history) {
  valid <- history[
    history$lengkap & !is.na(history$total) & is.finite(history$total),
    ,
    drop = FALSE
  ]
  
  keys_semua <- if (nrow(history) > 0L) unique(unlist(history$dest_keys)) else character()
  jumlah_destinasi_semua <- length(keys_semua)
  
  if (nrow(valid) == 0L) {
    return(list(
      n_destinasi = jumlah_destinasi_semua, total = NA_real_, rata = NA_real_,
      tahun_dipakai = 0L, daftar_tahun = "",
      tren_pct = NA_real_, tren = "Belum tersedia"
    ))
  }
  
  total <- sum(valid$total)
  n_destinasi_tahun <- sum(valid$n_destinasi)
  tahun <- sort(unique(valid$tahun))
  tren <- NA_real_
  
  if (length(tahun) >= 2L) {
    awal <- valid[which.min(valid$tahun), , drop = FALSE]
    akhir <- valid[which.max(valid$tahun), , drop = FALSE]
    if (awal$total[1] > 0) {
      tren <- 100 * (akhir$total[1] - awal$total[1]) / awal$total[1]
    }
  }
  
  list(
    n_destinasi = jumlah_destinasi_semua,
    total = total,
    rata = if (n_destinasi_tahun > 0L) total / n_destinasi_tahun else NA_real_,
    tahun_dipakai = length(tahun),
    daftar_tahun = paste(tahun, collapse = ", "),
    tren_pct = tren,
    tren = if (is.na(tren)) "Belum tersedia" else if (tren > 0) "Meningkat" else if (tren < 0) "Menurun" else "Stabil"
  )
}


pel_sampel_pembanding <- function(units_kategori, wilayah, kategori,
                                  exclude_key = NULL) {
  x <- units_kategori[
    !is.na(units_kategori$kategori) &
      units_kategori$kategori == kategori &
      units_kategori$lengkap,
    ,
    drop = FALSE
  ]
  
  if (!is.null(exclude_key) && length(exclude_key) == 1L &&
      !is.na(exclude_key) && nzchar(exclude_key)) {
    x <- x[x$key != exclude_key, , drop = FALSE]
  }
  
  lokal <- x[x$wilayah == wilayah, , drop = FALSE]
  n_lokal <- length(unique(lokal$key))
  
  if (n_lokal >= 3L) {
    return(list(
      units = lokal,
      cakupan = paste("Wilayah dan kategori terpilih"),
      fallback = FALSE
    ))
  }
  
  list(
    units = x,
    cakupan = "Kategori yang sama pada seluruh wilayah",
    fallback = TRUE
  )
}


pel_distribusi_pembanding <- function(units) {
  if (is.null(units) || nrow(units) == 0L) {
    return(list(
      n = 0L, q1 = NA_real_, median = NA_real_, q3 = NA_real_,
      rata_per_destinasi = NA_real_
    ))
  }
  
  peers <- units |>
    dplyr::group_by(.data$key, .data$destinasi, .data$wilayah) |>
    dplyr::summarise(
      rata_tahunan = mean(.data$total),
      tahun = dplyr::n(),
      .groups = "drop"
    )
  
  vals <- peers$rata_tahunan[
    !is.na(peers$rata_tahunan) & is.finite(peers$rata_tahunan)
  ]
  
  if (length(vals) == 0L) {
    return(list(
      n = 0L, q1 = NA_real_, median = NA_real_, q3 = NA_real_,
      rata_per_destinasi = NA_real_
    ))
  }
  
  q <- stats::quantile(vals, probs = c(0.25, 0.5, 0.75),
                       na.rm = TRUE, names = FALSE, type = 7)
  
  list(
    n = length(vals),
    q1 = unname(q[1]),
    median = unname(q[2]),
    q3 = unname(q[3]),
    rata_per_destinasi = mean(vals)
  )
}


pel_profil_kunjungan <- function(data, units_kategori) {
  if (is.null(units_kategori) || nrow(units_kategori) == 0L) {
    return(list(
      ramai = "Tidak tersedia", sepi = "Tidak tersedia",
      wni = NA_real_, wna = NA_real_,
      persen_wni = NA_real_, persen_wna = NA_real_
    ))
  }
  
  d <- normalisasi_data_wilayah(data)
  if (is.null(d) || nrow(d) == 0L) {
    return(list(
      ramai = "Tidak tersedia", sepi = "Tidak tersedia",
      wni = NA_real_, wna = NA_real_,
      persen_wni = NA_real_, persen_wna = NA_real_
    ))
  }
  
  key_raw <- paste(
    d$tahun, d$destinasi, d$wilayah, d$kategori, sep = "|||"
  )
  d <- d[key_raw %in% units_kategori$key_year, , drop = FALSE]
  
  if (nrow(d) == 0L) {
    return(list(
      ramai = "Tidak tersedia", sepi = "Tidak tersedia",
      wni = NA_real_, wna = NA_real_,
      persen_wni = NA_real_, persen_wna = NA_real_
    ))
  }
  
  bulanan <- d |>
    dplyr::group_by(
      .data$tahun, .data$destinasi, .data$wilayah,
      .data$kategori, .data$bulan_num
    ) |>
    dplyr::summarise(
      total = sum(.data$jumlah),
      .groups = "drop"
    ) |>
    dplyr::group_by(.data$bulan_num) |>
    dplyr::summarise(
      rata_kunjungan = mean(.data$total),
      .groups = "drop"
    )
  
  ramai <- "Tidak tersedia"
  sepi <- "Tidak tersedia"
  
  if (nrow(bulanan) > 0L && all(is.finite(bulanan$rata_kunjungan))) {
    bulan_ram <- bulanan$bulan_num[bulanan$rata_kunjungan == max(bulanan$rata_kunjungan)]
    bulan_sep <- bulanan$bulan_num[bulanan$rata_kunjungan == min(bulanan$rata_kunjungan)]
    ramai <- paste(unname(MONTH_LABELS[MONTHS_ID[bulan_ram]]), collapse = ", ")
    sepi <- paste(unname(MONTH_LABELS[MONTHS_ID[bulan_sep]]), collapse = ", ")
  }
  
  wni <- sum(d$jumlah[d$asal == "WNI"], na.rm = TRUE)
  wna <- sum(d$jumlah[d$asal == "WNA"], na.rm = TRUE)
  semua <- wni + wna
  
  list(
    ramai = ramai,
    sepi = sepi,
    wni = wni,
    wna = wna,
    persen_wni = if (semua > 0) 100 * wni / semua else NA_real_,
    persen_wna = if (semua > 0) 100 * wna / semua else NA_real_
  )
}


pel_trend_pct <- function(df) {
  if (is.null(df) || nrow(df) < 2L) return(rep(NA_real_, nrow(df)))
  
  df <- df[order(df$tahun), , drop = FALSE]
  out <- rep(NA_real_, nrow(df))
  
  for (i in seq_len(nrow(df))) {
    if (i == 1L) next
    sebelumnya <- df$total[i - 1L]
    sekarang <- df$total[i]
    if (is.finite(sebelumnya) && sebelumnya > 0 && is.finite(sekarang)) {
      out[i] <- 100 * (sekarang - sebelumnya) / sebelumnya
    }
  }
  
  out
}


pel_grafik_garis <- function(df) {
  if (is.null(df) || nrow(df) == 0L) {
    return(grafik_kosong("Data tren belum tersedia"))
  }
  
  warna <- c(
    "Kombinasi wilayah-kategori" = WARNA$primary,
    "Destinasi terkait" = WARNA$primary,
    "Wilayah" = WARNA$secondary,
    "Kategori" = WARNA$gold
  )
  
  p <- plotly::plot_ly()
  
  for (seri in unique(df$seri)) {
    x <- df[df$seri == seri, , drop = FALSE]
    x <- x[order(x$tahun), , drop = FALSE]
    perkembangan <- pel_trend_pct(x)
    
    hover <- paste0(
      "Tahun ", x$tahun,
      "<br>", angka_id(x$total), " kunjungan",
      "<br>Perkembangan dari tahun lengkap sebelumnya: ",
      ifelse(is.na(perkembangan), "Belum tersedia", fmt_perubahan(perkembangan))
    )
    
    w <- if (seri %in% names(warna)) unname(warna[seri]) else WARNA$brown
    
    p <- plotly::add_trace(
      p,
      x = as.character(x$tahun),
      y = x$total,
      type = "scatter",
      mode = "lines+markers",
      name = seri,
      line = list(color = w, width = UKURAN$line_width),
      marker = list(color = w, size = UKURAN$point_size),
      hovertext = hover,
      hoverinfo = "text"
    )
  }
  
  tata_grafik(p, xaxis = list(type = "category"))
}


pel_persen_posisi <- function(nilai, pembanding) {
  if (length(nilai) == 0L || length(pembanding) == 0L ||
      is.na(nilai[1]) || is.na(pembanding[1]) ||
      !is.finite(nilai[1]) || !is.finite(pembanding[1]) ||
      pembanding[1] <= 0) {
    return(NA_real_)
  }
  
  100 * (nilai[1] - pembanding[1]) / pembanding[1]
}


# ------------------------------------------------------------
# Server
# ------------------------------------------------------------

peluang_server <- function(id, data, selected_year = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    # Semua tahun diambil dari dataset, bukan dari filter tahun global.
    data_all <- shiny::reactive(normalisasi_data_wilayah(data()))
    units <- shiny::reactive(pel_unit_tahun(data_all()))
    
    years_all <- shiny::reactive({
      d <- data_all()
      if (is.null(d) || nrow(d) == 0L) return(integer())
      sort(unique(as.integer(stats::na.omit(d$tahun))))
    })
    
    period_text <- shiny::reactive({
      y <- years_all()
      if (length(y) == 0L) return("Belum ada dataset yang diunggah.")
      
      if (length(y) > 1L && all(diff(y) == 1L)) {
        paste0("Berdasarkan seluruh data ", min(y), "\u2013", max(y))
      } else {
        paste0("Berdasarkan seluruh data tahun ", paste(y, collapse = ", "))
      }
    })
    
    output$period_note <- shiny::renderUI({
      shiny::div(
        class = "kj-catatan",
        shiny::strong(period_text())
      )
    })
    
    
    # ----------------------------------------------------------
    # A. ANALISIS PELUANG SELURUH TAHUN
    # ----------------------------------------------------------
    
    ringkasan_grup <- shiny::reactive({
      shiny::req(input$group)
      pel_ringkas_semua_tahun(data_all(), input$group)
    })
    
    tabel_ind <- shiny::reactive({
      r <- ringkasan_grup()
      t <- r$tabel
      if (nrow(t) == 0L) return(t)
      
      valid_total <- t$total[!is.na(t$total) & is.finite(t$total)]
      median_dest <- if (length(valid_total) > 0L) {
        stats::median(t$n_destinasi, na.rm = TRUE)
      } else {
        NA_real_
      }
      median_rata <- if (length(valid_total) > 0L) {
        stats::median(t$rata_per_destinasi_tahun, na.rm = TRUE)
      } else {
        NA_real_
      }
      
      t$indikasi <- vapply(seq_len(nrow(t)), function(i) {
        z <- c(
          if (!is.na(t$tren_pct[i]) && t$tren_pct[i] > 0) "Tren akumulasi meningkat",
          if (!is.na(t$tren_pct[i]) && t$tren_pct[i] < 0) "Tren akumulasi menurun",
          if (!is.na(median_dest) && t$n_destinasi[i] < median_dest) "Jumlah destinasi di bawah median kelompok",
          if (!is.na(median_rata) && !is.na(t$rata_per_destinasi_tahun[i]) &&
              t$rata_per_destinasi_tahun[i] > median_rata) "Rata-rata kunjungan per destinasi-tahun di atas median",
          if (t$tahun_tidak_lengkap[i] > 0L) "Sebagian tahun dikecualikan karena data tidak lengkap"
        )
        if (length(z) == 0L) "Belum ada indikasi khusus" else paste(z, collapse = "; ")
      }, character(1))
      
      t
    })
    
    output$overview <- shiny::renderUI({
      t <- tabel_ind()
      valid <- t[!is.na(t$total), , drop = FALSE]
      total_all <- if (nrow(valid) > 0L) sum(valid$total) else NA_real_
      n_trend <- sum(!is.na(t$tren_pct))
      
      shiny::div(
        class = "kj-kartu-baris tiga",
        kartu_angka(
          "Objek dianalisis",
          fmt_number(nrow(t)),
          "Wilayah, kategori, atau destinasi", ikon = "layer-group"
        ),
        kartu_angka(
          "Akumulasi kunjungan",
          fmt_number(total_all),
          "Dari tahun lengkap yang tersedia", ikon = "users"
        ),
        kartu_angka(
          "Objek dengan tren",
          fmt_number(n_trend),
          "Memiliki minimal dua tahun lengkap", ikon = "chart-line"
        )
      )
    })
    
    
    output$grafik <- plotly::renderPlotly({
      t <- tabel_ind()
      if (nrow(t) == 0L) {
        return(grafik_kosong("Data untuk analisis peluang belum tersedia"))
      }
      
      if (input$group == "destinasi") {
        valid <- t[!is.na(t$total), , drop = FALSE]
        if (nrow(valid) == 0L) {
          return(grafik_kosong("Belum ada destinasi dengan tahun lengkap"))
        }
        
        top <- utils::head(valid[order(-valid$total), , drop = FALSE], 10)
        
        return(
          grafik_batang(
            label = factor(top$obj, levels = rev(top$obj)),
            total = top$total,
            mendatar = TRUE,
            hovertext = paste0(
              top$obj,
              "<br>Akumulasi: ", vapply(top$total, fmt_number, character(1)),
              "<br>Rata-rata per destinasi-tahun: ",
              vapply(top$rata_per_destinasi_tahun, fmt_number, character(1)),
              "<br>Tahun lengkap dipakai: ", top$tahun_dipakai,
              "<br>Tren antar tahun: ",
              ifelse(is.na(top$tren_pct), "Belum tersedia", fmt_perubahan(top$tren_pct))
            ),
            yaxis = list(automargin = TRUE)
          )
        )
      }
      
      valid <- t[
        !is.na(t$total) &
          !is.na(t$n_destinasi) &
          is.finite(t$total),
        ,
        drop = FALSE
      ]
      
      if (nrow(valid) == 0L) {
        return(grafik_kosong("Belum ada kelompok dengan tahun lengkap"))
      }
      
      valid$hover_label <- paste0(
        valid$obj,
        "<br>Destinasi unik: ", valid$n_destinasi,
        "<br>Akumulasi kunjungan: ", vapply(valid$total, fmt_number, character(1)),
        "<br>Rata-rata per destinasi-tahun: ",
        vapply(valid$rata_per_destinasi_tahun, fmt_number, character(1)),
        "<br>Tahun lengkap dipakai: ", valid$tahun_dipakai,
        "<br>Tren antar tahun: ",
        ifelse(is.na(valid$tren_pct), "Belum tersedia", fmt_perubahan(valid$tren_pct))
      )
      
      # Gunakan vektor langsung agar mapping tidak bergantung pada
      # evaluasi formula Plotly saat trace tambahan dibuat.
      p <- plotly::plot_ly(
        x = valid[["n_destinasi"]],
        y = valid[["total"]],
        type = "scatter",
        mode = "markers",
        text = valid[["obj"]],
        hovertext = valid[["hover_label"]],
        hoverinfo = "text",
        marker = list(
          color = WARNA$primary,
          size = UKURAN$point_size + 4,
          line = list(color = WARNA$card, width = 1)
        )
      )
      
      # Garis regresi ditampilkan bila jumlah objek dan variasi X memadai.
      if (nrow(valid) >= 3L && length(unique(valid$n_destinasi)) >= 2L) {
        model <- stats::lm(total ~ n_destinasi, data = valid)
        x_pred <- seq(
          min(valid$n_destinasi),
          max(valid$n_destinasi),
          length.out = 60
        )
        pred <- data.frame(
          n_destinasi = x_pred,
          total = as.numeric(stats::predict(
            model, newdata = data.frame(n_destinasi = x_pred)
          ))
        )
        
        # inherit = FALSE mencegah trace regresi mewarisi mapping
        # text = ~obj dari scatterplot (obj tidak ada di data prediksi).
        p <- plotly::add_trace(
          p,
          x = pred[["n_destinasi"]],
          y = pred[["total"]],
          type = "scatter",
          mode = "lines",
          name = "Garis tren linear",
          line = list(color = WARNA$gold, width = 2),
          hoverinfo = "skip",
          inherit = FALSE
        )
      }
      
      tata_grafik(
        p,
        xaxis = list(
          title = list(
            text = "Jumlah destinasi unik",
            font = list(size = UKURAN$chart_axis),
            standoff = 18
          ),
          rangemode = "tozero"
        ),
        yaxis = list(
          title = list(
            text = "Akumulasi kunjungan tahun lengkap",
            font = list(size = UKURAN$chart_axis),
            standoff = 18
          ),
          rangemode = "tozero"
        )
      )
    })
    
    
    output$opportunities <- DT::renderDT({
      t <- tabel_ind()
      
      if (nrow(t) == 0L) {
        return(
          tabel_interaktif(
            data.frame(Keterangan = "Belum ada data yang dapat dianalisis."),
            options = list(dom = "t")
          )
        )
      }
      
      # Gabungkan periode dan status kelengkapan menjadi satu kolom.
      cakupan_data <- vapply(seq_len(nrow(t)), function(i) {
        dipakai <- if (t$tahun_dipakai[i] > 0L) {
          paste0(t$tahun_dipakai[i], " tahun (", t$daftar_tahun[i], ")")
        } else {
          "Belum ada tahun lengkap"
        }
        
        dikecualikan <- if (t$tahun_tidak_lengkap[i] > 0L) {
          paste0(t$tahun_tidak_lengkap[i], " tahun tidak lengkap")
        } else {
          "Tidak ada tahun yang dikecualikan"
        }
        
        paste(dipakai, dikecualikan, sep = "\n")
      }, character(1))
      
      df <- data.frame(
        `Objek analisis` = t$obj,
        `Destinasi unik` = t$n_destinasi,
        `Akumulasi kunjungan` = t$total,
        `Rata-rata / destinasi-tahun` = t$rata_per_destinasi_tahun,
        `Kontribusi (%)` = t$kontribusi,
        `Tren antar tahun (%)` = t$tren_pct,
        `Cakupan data` = cakupan_data,
        Indikasi = t$indikasi,
        check.names = FALSE
      )
      
      tabel_pilih(
        df,
        int = c(
          "Destinasi unik", "Akumulasi kunjungan",
          "Rata-rata / destinasi-tahun"
        ),
        pct = "Tren antar tahun (%)",
        share = "Kontribusi (%)",
        # PAGINATION_DEFAULT dari config.R dipakai sebagai standar global:
        # pageLength, pagingType, info, serta tombol panah ‹ dan ›.
        # Di sini hanya opsi khusus lebar tabel yang dioverride.
        options = list(
          scrollX = TRUE,
          scrollXInner = "1335px",
          autoWidth = FALSE,
          ordering = FALSE,
          language = list(
            zeroRecords = "Tidak ada data",
            info = "Menampilkan _START_–_END_ dari _TOTAL_ objek",
            infoEmpty = "Belum ada objek"
          )
        )
      )
    })
    
    
    output$group_detail <- shiny::renderUI({
      t <- tabel_ind()
      i <- input$opportunities_rows_selected
      
      if (nrow(t) == 0L || length(i) != 1L || i > nrow(t)) {
        return(
          shiny::p(
            class = "kj-catatan",
            style = "margin-top: 12px;",
            "Pilih satu baris pada tabel untuk melihat ringkasan objek."
          )
        )
      }
      x <- t[i, , drop = FALSE]
      shiny::tagList(
        shiny::p(
          style = "margin: 16px 0 8px; font-weight: 600;",
          paste("Ringkasan:", x$obj[1])
        ),
        shiny::div(
          class = "kj-kartu-baris tiga",
          kartu_angka("Destinasi unik", fmt_number(x$n_destinasi), NULL, ikon = "map-marker-alt"),
          kartu_angka("Total akumulasi", fmt_number(x$total), "Dari tahun lengkap", ikon = "users"),
          kartu_angka("Rata-rata per destinasi-tahun", fmt_number(x$rata_per_destinasi_tahun), NULL, ikon = "chart-bar")
        ),
        shiny::div(
          class = "kj-kartu-baris dua",
          kartu_angka(
            "Tren antar tahun",
            if (is.na(x$tren_pct[1])) "Belum tersedia" else fmt_perubahan(x$tren_pct[1]),
            paste("Tahun digunakan:", x$daftar_tahun[1]),
            ikon = "chart-line"
          ),
          kartu_angka(
            "Kontribusi",
            if (is.na(x$kontribusi[1])) "Tidak tersedia" else fmt_percent(x$kontribusi[1], 2),
            "Terhadap akumulasi objek yang dapat dianalisis",
            ikon = "chart-pie"
          )
        )
      )
    })
    
    
    output$catatan_peluang <- shiny::renderText({
      t <- tabel_ind()
      if (nrow(t) == 0L) {
        return("Belum ada data yang dapat dianalisis.")
      }
      
      paste(
        "Tahun dengan kombinasi bulan dan asal wisatawan yang tidak lengkap dikecualikan per objek.",
        "Rata-rata dihitung dari total kunjungan dibagi jumlah observasi destinasi-tahun yang lengkap.",
        "Tren adalah perubahan kumulatif dari tahun lengkap pertama ke tahun lengkap terakhir, bukan perubahan satu tahun ke tahun berikutnya.",
        "Jumlah tahun yang dipakai dapat berbeda antarobjek dan ditampilkan pada tabel.",
        "Kontribusi dihitung terhadap akumulasi objek yang memiliki tahun lengkap; perhatikan perbedaan cakupan tahun."
      )
    })
    
    
    # ----------------------------------------------------------
    # B. ANALISIS POTENSI USULAN
    # ----------------------------------------------------------
    
    destination_choices <- shiny::reactive({
      a <- dest_annual(data_all())
      if (nrow(a) == 0L) return(stats::setNames(character(), character()))
      
      a <- a[order(a$tahun, decreasing = TRUE), , drop = FALSE]
      a <- a[!duplicated(a$key), , drop = FALSE]
      stats::setNames(a$key, dest_label(a))
    })
    
    
    output$proposal_fields <- shiny::renderUI({
      d <- data_all()
      if (is.null(d) || nrow(d) == 0L) {
        return(shiny::p(class = "kj-catatan", "Unggah dataset terlebih dahulu."))
      }
      
      if (identical(input$proposal_type, "lama")) {
        choices <- destination_choices()
        if (length(choices) == 0L) {
          return(shiny::p(
            class = "kj-catatan",
            "Belum ada destinasi yang dapat dipilih dari dataset."
          ))
        }
        
        shiny::tagList(
          shiny::selectInput(
            ns("proposal_target"),
            "Destinasi terkait",
            choices = choices,
            width = "100%"
          ),
          shiny::uiOutput(ns("proposal_target_info"))
        )
      } else {
        wilayah <- sort(unique(stats::na.omit(d$wilayah)))
        wilayah <- wilayah[trimws(wilayah) != "" & tolower(wilayah) != "tidak tercatat"]
        kategori <- sort(unique(stats::na.omit(as.character(d$kategori))))
        kategori <- kategori[nzchar(trimws(kategori))]
        
        if (length(wilayah) == 0L || length(kategori) == 0L) {
          return(shiny::p(
            class = "kj-catatan",
            "Pilihan wilayah atau kategori belum tersedia pada dataset."
          ))
        }
        
        shiny::fluidRow(
          shiny::column(
            6,
            shiny::selectInput(
              ns("proposal_area"),
              "Wilayah",
              choices = wilayah,
              width = "100%"
            )
          ),
          shiny::column(
            6,
            shiny::selectInput(
              ns("proposal_category"),
              "Kategori wisata",
              choices = kategori,
              width = "100%"
            )
          )
        )
      }
    })
    
    
    output$proposal_target_info <- shiny::renderUI({
      shiny::req(input$proposal_target)
      
      a <- dest_annual(data_all())
      x <- a[a$key == input$proposal_target, , drop = FALSE]
      shiny::req(nrow(x) > 0L)
      
      x <- x[order(x$tahun, decreasing = TRUE), , drop = FALSE]
      kategori <- strsplit(x$kategori[1], " / ", fixed = TRUE)[[1]]
      kategori <- kategori[!is.na(kategori) & nzchar(kategori)]
      if (length(kategori) == 0L) {
        return(shiny::p(
          class = "kj-catatan",
          "Kategori destinasi tidak tersedia pada data yang dipilih."
        ))
      }
      
      shiny::tagList(
        shiny::p(
          class = "kj-sub",
          paste("Wilayah destinasi:", x$wilayah[1])
        ),
        shiny::selectInput(
          ns("proposal_category_old"),
          "Kategori wisata yang dianalisis",
          choices = kategori,
          selected = kategori[1],
          width = "100%"
        )
      )
    })
    
    
    hasil_usulan <- shiny::reactiveVal(NULL)
    
    shiny::observeEvent(input$analyze_proposal, {
      hasil_usulan(NULL)
      
      d <- data_all()
      shiny::req(!is.null(d), nrow(d) > 0L)
      
      nama <- trimws(input$proposal_name)
      deskripsi <- trimws(input$proposal_description)
      jenis <- input$proposal_type
      
      if (length(nama) != 1L || !nzchar(nama)) {
        shiny::showNotification("Isi judul usulan terlebih dahulu.", type = "error")
        return()
      }
      
      if (length(deskripsi) != 1L || !nzchar(deskripsi)) {
        shiny::showNotification("Isi deskripsi usulan terlebih dahulu.", type = "error")
        return()
      }
      
      if (identical(jenis, "lama")) {
        target <- input$proposal_target
        a <- dest_annual(d)
        x <- a[a$key == target, , drop = FALSE]
        
        if (nrow(x) == 0L) {
          shiny::showNotification("Pilih destinasi terkait.", type = "error")
          return()
        }
        
        x <- x[order(x$tahun, decreasing = TRUE), , drop = FALSE]
        area <- x$wilayah[1]
        kategori <- input$proposal_category_old
        target_key <- target
      } else {
        area <- input$proposal_area
        kategori <- input$proposal_category
        target_key <- NULL
      }
      
      if (length(area) != 1L || is.na(area) || !nzchar(area) ||
          length(kategori) != 1L || is.na(kategori) || !nzchar(kategori)) {
        shiny::showNotification("Pilih wilayah dan kategori wisata.", type = "error")
        return()
      }
      
      unit <- pel_unit_tahun(d)
      cat_units <- unit$kategori
      
      if (identical(jenis, "baru")) {
        current_history <- pel_riwayat_kombinasi(
          cat_units, area, kategori
        )
      } else {
        # Untuk destinasi lama, riwayat yang ditampilkan adalah destinasi
        # terpilih, bukan seluruh kombinasi wilayah-kategori.
        target_units <- cat_units[
          cat_units$key == target_key &
            !is.na(cat_units$kategori) &
            cat_units$kategori == kategori,
          ,
          drop = FALSE
        ]
        
        current_history <- target_units |>
          dplyr::group_by(.data$tahun) |>
          dplyr::summarise(
            n_destinasi = dplyr::n_distinct(.data$key),
            lengkap = all(.data$lengkap),
            total = if (all(.data$lengkap)) sum(.data$total) else NA_real_,
            rata = if (all(.data$lengkap)) sum(.data$total) / dplyr::n_distinct(.data$key) else NA_real_,
            n_kosong = sum(.data$n_kosong),
            dest_keys = list(sort(unique(.data$key))),
            .groups = "drop"
          ) |>
          dplyr::arrange(.data$tahun)
      }
      
      current <- pel_ringkas_riwayat(current_history)
      
      exclude_benchmark <- if (identical(jenis, "lama")) target_key else NULL
      summary_area <- pel_ringkas_semua_tahun(
        d, "wilayah", exclude_key = exclude_benchmark
      )$tabel
      summary_category <- pel_ringkas_semua_tahun(
        d, "kategori", exclude_key = exclude_benchmark
      )$tabel
      
      area_row <- summary_area[summary_area$obj == area, , drop = FALSE]
      category_row <- summary_category[
        summary_category$obj == kategori,
        ,
        drop = FALSE
      ]
      
      rata_area <- if (nrow(area_row) == 1L) area_row$rata_per_destinasi_tahun[1] else NA_real_
      rata_category <- if (nrow(category_row) == 1L) category_row$rata_per_destinasi_tahun[1] else NA_real_
      
      posisi_area <- pel_persen_posisi(current$rata, rata_area)
      posisi_category <- pel_persen_posisi(current$rata, rata_category)
      
      peers <- pel_sampel_pembanding(
        cat_units,
        area,
        kategori,
        exclude_key = if (identical(jenis, "lama")) target_key else NULL
      )
      distribusi <- pel_distribusi_pembanding(peers$units)
      
      profil_units <- if (identical(jenis, "lama")) {
        cat_units[
          cat_units$key == target_key &
            cat_units$kategori == kategori &
            cat_units$lengkap,
          ,
          drop = FALSE
        ]
      } else {
        peers$units
      }
      
      profil <- pel_profil_kunjungan(d, profil_units)
      
      hasil_usulan(list(
        jenis = jenis,
        nama = nama,
        deskripsi = deskripsi,
        wilayah = area,
        kategori = kategori,
        target_key = target_key,
        history = current_history,
        current = current,
        rata_wilayah = rata_area,
        rata_kategori = rata_category,
        posisi_wilayah = posisi_area,
        posisi_kategori = posisi_category,
        peers = peers,
        distribusi = distribusi,
        profil = profil
      ))
    }, ignoreInit = TRUE)
    
    
    output$proposal_result <- shiny::renderUI({
      r <- hasil_usulan()
      
      if (is.null(r)) {
        return(
          shiny::div(
            class = "kj-panel potensi-result-empty",
            shiny::h4("Hasil Analisis Potensi"),
            shiny::p(
              class = "kj-catatan",
              "Isi informasi usulan, lalu pilih Analisis Potensi untuk membaca seluruh data historis."
            )
          )
        )
      }
      
      c <- r$current
      p <- r$profil
      q <- r$distribusi
      
      # Format ringkas untuk menunjukkan posisi terhadap pembanding.
      posisi_text <- function(x) {
        if (length(x) == 0L || is.na(x) || !is.finite(x)) {
          "Belum dapat dibandingkan"
        } else if (x > 0) {
          paste(fmt_percent(x, 1), "di atas rata-rata")
        } else if (x < 0) {
          paste(fmt_percent(abs(x), 1), "di bawah rata-rata")
        } else {
          "Sama dengan rata-rata"
        }
      }
      
      tahun_text <- if (c$tahun_dipakai == 0L) {
        "Belum ada tahun lengkap"
      } else {
        paste0(c$tahun_dipakai, " tahun (", c$daftar_tahun, ")")
      }
      
      tren_text <- if (length(c$tren_pct) == 0L || is.na(c$tren_pct)) {
        "Belum tersedia"
      } else {
        paste0(c$tren, " · ", fmt_perubahan(c$tren_pct))
      }
      
      tren_class <- if (length(c$tren_pct) == 0L || is.na(c$tren_pct)) {
        "netral"
      } else if (c$tren_pct > 0) {
        "naik"
      } else if (c$tren_pct < 0) {
        "turun"
      } else {
        "netral"
      }
      
      jenis_text <- if (identical(r$jenis, "baru")) {
        "USULAN DESTINASI BARU"
      } else {
        "PENGEMBANGAN DESTINASI LAMA"
      }
      
      rentang_title <- if (identical(r$jenis, "baru")) {
        "Rentang acuan destinasi sejenis"
      } else {
        "Sebaran destinasi pembanding"
      }
      
      rentang_note <- if (identical(r$jenis, "baru")) {
        "Q1–median–Q3 merangkum rata-rata tahunan destinasi sejenis yang sudah tercatat. Ini acuan historis, bukan prediksi kunjungan destinasi baru."
      } else {
        "Pembanding berasal dari destinasi lain dalam kategori yang sama. Destinasi yang sedang dianalisis tidak dimasukkan ke sampel."
      }
      
      sampel_note <- paste0(
        "Sampel: ", fmt_number(q$n), " destinasi. ",
        if (!is.null(r$peers$cakupan)) r$peers$cakupan else "Cakupan pembanding tidak tersedia.",
        if (q$n < 3L) {
          " Sampel kurang dari 3 destinasi; tafsirkan rentang dengan hati-hati."
        } else {
          ""
        }
      )
      
      komposisi_tersedia <- isTRUE(is.finite(p$persen_wni)) &&
        isTRUE(is.finite(p$persen_wna))
      wni_width <- if (komposisi_tersedia) {
        max(0, min(100, as.numeric(p$persen_wni)))
      } else {
        0
      }
      wna_width <- if (komposisi_tersedia) {
        max(0, min(100, as.numeric(p$persen_wna)))
      } else {
        0
      }
      
      komposisi_ui <- if (komposisi_tersedia) {
        shiny::tagList(
          shiny::div(
            class = "potensi-composition-bar",
            shiny::div(
              class = "potensi-composition-wni",
              style = paste0("width:", wni_width, "%")
            ),
            shiny::div(
              class = "potensi-composition-wna",
              style = paste0("width:", wna_width, "%")
            )
          ),
          shiny::div(
            class = "potensi-composition-legend",
            shiny::span(
              shiny::span(class = "potensi-dot wni"),
              paste0("WNI ", fmt_percent(p$persen_wni, 1),
                     " (", fmt_number(p$wni), ")")
            ),
            shiny::span(
              shiny::span(class = "potensi-dot wna"),
              paste0("WNA ", fmt_percent(p$persen_wna, 1),
                     " (", fmt_number(p$wna), ")")
            )
          )
        )
      } else {
        shiny::p(
          class = "potensi-muted",
          "Komposisi WNI/WNA belum tersedia dari data lengkap yang digunakan."
        )
      }
      
      shiny::tagList(
        shiny::tags$style(shiny::HTML("
          .potensi-result {
            display: grid;
            gap: 14px;
            color: #2B170F;
          }
          .potensi-result * { box-sizing: border-box; }
          .potensi-result-head {
            display: flex;
            align-items: flex-start;
            justify-content: space-between;
            gap: 18px;
            padding: 18px 20px;
            background: #FFFFFF;
            border: 1px solid #E8E3DE;
            border-radius: 12px;
          }
          .potensi-result-head h3 {
            margin: 7px 0 5px;
            color: #2B170F;
            font-size: 21px;
            font-weight: 700;
          }
          .potensi-result-head p {
            margin: 0 0 10px;
            color: #716B66;
            line-height: 1.55;
            font-size: 13px;
          }
          .potensi-kind {
            display: inline-block;
            color: #6A351D;
            background: #F7F1EC;
            border: 1px solid #E8D9CF;
            border-radius: 20px;
            padding: 4px 10px;
            font-size: 10px;
            font-weight: 700;
            letter-spacing: .7px;
          }
          .potensi-meta {
            display: flex;
            flex-wrap: wrap;
            gap: 7px;
          }
          .potensi-meta span {
            color: #5F5149;
            background: #F7F6F4;
            border-radius: 5px;
            padding: 4px 8px;
            font-size: 11px;
          }
          .potensi-period {
            flex: 0 0 auto;
            text-align: right;
            color: #716B66;
            font-size: 11px;
            line-height: 1.5;
          }
          .potensi-period strong {
            display: block;
            color: #2B170F;
            font-size: 13px;
          }
          .potensi-section {
            min-width: 0;
            padding: 16px 18px;
            background: #FFFFFF;
            border: 1px solid #E8E3DE;
            border-radius: 12px;
          }
          .potensi-section h4 {
            margin: 0 0 12px;
            color: #2B170F;
            font-size: 15px;
            font-weight: 700;
          }
          .potensi-section-sub {
            margin: -6px 0 12px;
            color: #716B66;
            font-size: 12px;
            line-height: 1.5;
          }
          .potensi-metrics {
            display: grid;
            grid-template-columns: repeat(3, minmax(0, 1fr));
            border: 1px solid #E8E3DE;
            border-radius: 10px;
            overflow: hidden;
            background: #FFFFFF;
          }
          .potensi-metric {
            min-width: 0;
            padding: 14px 16px;
            border-right: 1px solid #E8E3DE;
          }
          .potensi-metric:last-child { border-right: 0; }
          .potensi-metric-label {
            display: block;
            color: #716B66;
            font-size: 11px;
            line-height: 1.4;
          }
          .potensi-metric-value {
            display: block;
            margin: 5px 0 2px;
            color: #2B170F;
            font-size: 22px;
            font-weight: 700;
            line-height: 1.2;
            overflow-wrap: anywhere;
          }
          .potensi-metric-note {
            color: #716B66;
            font-size: 10px;
          }
          .potensi-trend-line {
            display: flex;
            align-items: center;
            justify-content: space-between;
            flex-wrap: wrap;
            gap: 8px;
            padding: 10px 2px 0;
            color: #716B66;
            font-size: 12px;
          }
          .potensi-trend-badge {
            display: inline-block;
            padding: 4px 9px;
            border-radius: 20px;
            font-weight: 700;
            font-size: 11px;
          }
          .potensi-trend-badge.naik {
            color: #315E43;
            background: #EDF5EF;
          }
          .potensi-trend-badge.turun {
            color: #8A3F32;
            background: #F9EFED;
          }
          .potensi-trend-badge.netral {
            color: #65594F;
            background: #F3F0ED;
          }
          .potensi-two-col {
            display: grid;
            grid-template-columns: minmax(0, 1.15fr) minmax(0, .85fr);
            gap: 14px;
            min-width: 0;
          }
          .potensi-benchmark {
            width: 100%;
            border-collapse: collapse;
            font-size: 12px;
          }
          .potensi-benchmark th {
            padding: 8px 10px;
            color: #716B66;
            background: #F7F6F4;
            text-align: left;
            font-weight: 600;
          }
          .potensi-benchmark td {
            padding: 10px;
            color: #432619;
            border-bottom: 1px solid #EEE9E4;
            vertical-align: top;
          }
          .potensi-benchmark tr:last-child td { border-bottom: 0; }
          .potensi-benchmark td:nth-child(2) {
            font-weight: 700;
            white-space: nowrap;
          }
          .potensi-range-row {
            display: grid;
            grid-template-columns: repeat(3, minmax(0, 1fr));
            border: 1px solid #E8E3DE;
            border-radius: 9px;
            overflow: hidden;
          }
          .potensi-range-item {
            padding: 12px 10px;
            text-align: center;
            background: #FAF8F6;
            border-right: 1px solid #E8E3DE;
          }
          .potensi-range-item:last-child { border-right: 0; }
          .potensi-range-label {
            display: block;
            color: #716B66;
            font-size: 10px;
          }
          .potensi-range-value {
            display: block;
            margin-top: 4px;
            color: #2B170F;
            font-size: 17px;
            font-weight: 700;
            overflow-wrap: anywhere;
          }
          .potensi-range-note, .potensi-muted {
            margin: 9px 0 0;
            color: #716B66;
            font-size: 11px;
            line-height: 1.5;
          }
          .potensi-season-grid {
            display: grid;
            grid-template-columns: minmax(0, .85fr) minmax(0, 1.15fr);
            gap: 18px;
          }
          .potensi-season-item {
            display: flex;
            justify-content: space-between;
            gap: 12px;
            padding: 9px 0;
            border-bottom: 1px solid #EEE9E4;
            font-size: 12px;
          }
          .potensi-season-item:last-child { border-bottom: 0; }
          .potensi-season-item span:first-child { color: #716B66; }
          .potensi-season-item strong {
            color: #2B170F;
            text-align: right;
          }
          .potensi-composition-bar {
            display: flex;
            width: 100%;
            height: 13px;
            margin: 8px 0 11px;
            overflow: hidden;
            background: #EEE9E4;
            border-radius: 20px;
          }
          .potensi-composition-wni { background: #432619; }
          .potensi-composition-wna { background: #B99070; }
          .potensi-composition-legend {
            display: flex;
            flex-wrap: wrap;
            gap: 8px 14px;
            color: #5F5149;
            font-size: 11px;
          }
          .potensi-composition-legend > span {
            display: inline-flex;
            align-items: center;
            gap: 6px;
          }
          .potensi-dot {
            display: inline-block;
            width: 8px;
            height: 8px;
            border-radius: 50%;
          }
          .potensi-dot.wni { background: #432619; }
          .potensi-dot.wna { background: #B99070; }
          .potensi-disclaimer {
            margin: 0;
            padding: 11px 14px;
            color: #716B66;
            background: #F7F6F4;
            border-left: 3px solid #8A634B;
            border-radius: 4px;
            font-size: 11px;
            line-height: 1.55;
          }
          @media (max-width: 850px) {
            .potensi-two-col, .potensi-season-grid {
              grid-template-columns: 1fr;
            }
          }
          @media (max-width: 600px) {
            .potensi-result-head { flex-direction: column; }
            .potensi-period { text-align: left; }
            .potensi-metrics { grid-template-columns: 1fr; }
            .potensi-metric {
              border-right: 0;
              border-bottom: 1px solid #E8E3DE;
            }
            .potensi-metric:last-child { border-bottom: 0; }
            .potensi-range-value { font-size: 14px; }
          }
        ")),
        
        shiny::div(
          class = "potensi-result",
          
          # Identitas usulan dan konteks data.
          shiny::div(
            class = "potensi-result-head",
            shiny::div(
              shiny::span(class = "potensi-kind", jenis_text),
              shiny::h3(r$nama),
              shiny::p(r$deskripsi),
              shiny::div(
                class = "potensi-meta",
                shiny::tags$span(paste("Wilayah:", r$wilayah)),
                shiny::tags$span(paste("Kategori:", r$kategori))
              )
            ),
            shiny::div(
              class = "potensi-period",
              "CAKUPAN DATA",
              shiny::tags$strong(tahun_text)
            )
          ),
          
          # Tiga angka inti dalam satu strip, bukan tiga kartu terpisah.
          shiny::div(
            class = "potensi-section",
            shiny::h4("Ringkasan kondisi historis"),
            shiny::div(
              class = "potensi-metrics",
              shiny::div(
                class = "potensi-metric",
                shiny::span(class = "potensi-metric-label", "Destinasi tercatat"),
                shiny::strong(class = "potensi-metric-value", fmt_number(c$n_destinasi)),
                shiny::span(class = "potensi-metric-note", "Jumlah objek unik dalam cakupan analisis")
              ),
              shiny::div(
                class = "potensi-metric",
                shiny::span(class = "potensi-metric-label", "Akumulasi kunjungan"),
                shiny::strong(class = "potensi-metric-value", fmt_number(c$total)),
                shiny::span(class = "potensi-metric-note", "Hanya dari tahun yang lengkap")
              ),
              shiny::div(
                class = "potensi-metric",
                shiny::span(class = "potensi-metric-label", "Rata-rata per destinasi-tahun"),
                shiny::strong(class = "potensi-metric-value", fmt_number(c$rata)),
                shiny::span(class = "potensi-metric-note", "Total dibagi observasi destinasi-tahun lengkap")
              )
            ),
            shiny::div(
              class = "potensi-trend-line",
              shiny::span(paste("Tahun lengkap yang digunakan:", tahun_text)),
              shiny::span(
                class = paste("potensi-trend-badge", tren_class),
                paste("Tren:", tren_text)
              )
            )
          ),
          
          # Benchmark ditampilkan sebagai tabel ringkas agar mudah dibandingkan.
          shiny::div(
            class = "potensi-two-col",
            shiny::div(
              class = "potensi-section",
              shiny::h4("Posisi terhadap pembanding"),
              shiny::p(
                class = "potensi-section-sub",
                "Rata-rata kunjungan per destinasi-tahun dibandingkan dengan data wilayah dan kategori yang dipilih."
              ),
              shiny::tags$table(
                class = "potensi-benchmark",
                shiny::tags$thead(
                  shiny::tags$tr(
                    shiny::tags$th("Kelompok pembanding"),
                    shiny::tags$th("Rata-rata"),
                    shiny::tags$th("Posisi")
                  )
                ),
                shiny::tags$tbody(
                  shiny::tags$tr(
                    shiny::tags$td("Wilayah terpilih"),
                    shiny::tags$td(fmt_number(r$rata_wilayah)),
                    shiny::tags$td(posisi_text(r$posisi_wilayah))
                  ),
                  shiny::tags$tr(
                    shiny::tags$td("Kategori terpilih"),
                    shiny::tags$td(fmt_number(r$rata_kategori)),
                    shiny::tags$td(posisi_text(r$posisi_kategori))
                  )
                )
              )
            ),
            
            # Rentang kuartil hanya satu strip tiga nilai.
            shiny::div(
              class = "potensi-section",
              shiny::h4(rentang_title),
              shiny::p(class = "potensi-section-sub", rentang_note),
              shiny::div(
                class = "potensi-range-row",
                shiny::div(
                  class = "potensi-range-item",
                  shiny::span(class = "potensi-range-label", "Q1 · Batas bawah"),
                  shiny::strong(class = "potensi-range-value", fmt_number(q$q1))
                ),
                shiny::div(
                  class = "potensi-range-item",
                  shiny::span(class = "potensi-range-label", "Median"),
                  shiny::strong(class = "potensi-range-value", fmt_number(q$median))
                ),
                shiny::div(
                  class = "potensi-range-item",
                  shiny::span(class = "potensi-range-label", "Q3 · Batas atas"),
                  shiny::strong(class = "potensi-range-value", fmt_number(q$q3))
                )
              ),
              shiny::p(class = "potensi-range-note", sampel_note)
            )
          ),
          
          # Pola musim dan komposisi diringkas dalam satu panel.
          shiny::div(
            class = "potensi-section",
            shiny::h4("Pola kunjungan dan asal wisatawan"),
            shiny::div(
              class = "potensi-season-grid",
              shiny::div(
                shiny::div(
                  class = "potensi-season-item",
                  shiny::span("Bulan relatif ramai"),
                  shiny::strong(p$ramai)
                ),
                shiny::div(
                  class = "potensi-season-item",
                  shiny::span("Bulan relatif sepi"),
                  shiny::strong(p$sepi)
                )
              ),
              shiny::div(
                shiny::span(
                  class = "potensi-metric-label",
                  "Komposisi kunjungan WNI dan WNA"
                ),
                komposisi_ui
              )
            )
          ),
          
          shiny::p(
            class = "potensi-disclaimer",
            paste(
              "Interpretasi ini merupakan analisis awal berdasarkan pola historis, bukan prediksi pasti atau penilaian kelayakan pembangunan.",
              "Keputusan pengembangan tetap memerlukan kajian aksesibilitas, lingkungan, biaya, daya dukung, dan faktor lain di luar data kunjungan."
            )
          )
        )
      )
    })
    
    
    output$proposal_trend <- plotly::renderPlotly({
      r <- hasil_usulan()
      if (is.null(r)) {
        return(grafik_kosong("Isi usulan dan pilih Analisis Potensi untuk melihat tren"))
      }
      
      d <- data_all()
      units <- pel_unit_tahun(d)
      group_area <- pel_group_years(units, "wilayah")
      group_category <- pel_group_years(units, "kategori")
      
      area_hist <- group_area[
        group_area$obj == r$wilayah &
          group_area$lengkap & !is.na(group_area$total),
        ,
        drop = FALSE
      ]
      category_hist <- group_category[
        group_category$obj == r$kategori &
          group_category$lengkap & !is.na(group_category$total),
        ,
        drop = FALSE
      ]
      
      current_hist <- r$history
      current_hist <- current_hist[
        current_hist$lengkap & !is.na(current_hist$total),
        ,
        drop = FALSE
      ]
      
      nama_current <- if (r$jenis == "baru") {
        "Kombinasi wilayah-kategori"
      } else {
        "Destinasi terkait"
      }
      
      df <- dplyr::bind_rows(
        if (nrow(current_hist) > 0L) {
          tibble::tibble(
            tahun = current_hist$tahun,
            seri = nama_current,
            total = current_hist$total
          )
        },
        if (nrow(area_hist) > 0L) {
          tibble::tibble(
            tahun = area_hist$tahun,
            seri = "Wilayah",
            total = area_hist$total
          )
        },
        if (nrow(category_hist) > 0L) {
          tibble::tibble(
            tahun = category_hist$tahun,
            seri = "Kategori",
            total = category_hist$total
          )
        }
      )
      
      if (nrow(df) == 0L || length(unique(df$tahun)) < 2L) {
        return(grafik_kosong("Tren belum tersedia karena belum ada minimal dua tahun lengkap"))
      }
      
      pel_grafik_garis(df)
    })
  })
}