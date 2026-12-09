# Fungsi bersama untuk Analisis Kunjungan.
# Dipakai oleh Tren, Profil Wisatawan, Kategori Wisata, dan Wilayah.
# Kolom yang dibutuhkan: tahun, bulan_num, destinasi, kapanewon,
# kategori, asal, jumlah.

# 1. Ringkasan per kelompok: total, destinasi unik, dan kontribusi (%).
#    kelompok = nama kolom, mis. "kategori", "kapanewon", atau "asal".
ringkas_kelompok <- function(data, kelompok) {
  data |>
    dplyr::group_by(dplyr::across(dplyr::all_of(kelompok))) |>
    dplyr::summarise(
      total = safe_sum(.data$jumlah),
      # destinasi dibedakan dari nama + wilayah
      n_destinasi = dplyr::n_distinct(paste(.data$destinasi, .data$kapanewon)),
      n_kosong = sum(is.na(.data$jumlah)),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      persen = 100 * .data$total / sum(.data$total, na.rm = TRUE)
    ) |>
    dplyr::arrange(dplyr::desc(.data$total))
}

# 2. Bulan yang punya data (jumlah tidak kosong) pada satu tahun.
bulan_ada <- function(data, th) {
  d <- data[!is.na(data$tahun) & data$tahun == th & !is.na(data$jumlah), ]
  sort(unique(d$bulan_num))
}

# 3. Apakah tahun th dan tahun sebelumnya sebanding?
#    Syarat: kedua tahun punya data, dan bulan yang tercatat sama.
cek_sebanding <- function(data, th) {
  ini  <- bulan_ada(data, th)
  lalu <- bulan_ada(data, th - 1L)
  
  if (length(ini) == 0) {
    return(list(ok = FALSE, catatan = "Data tahun terpilih belum tersedia."))
  }
  if (length(lalu) == 0) {
    return(list(ok = FALSE, catatan = "Data tahun sebelumnya belum tersedia."))
  }
  if (!setequal(ini, lalu)) {
    return(list(
      ok = FALSE,
      catatan = "Perubahan tidak dihitung karena bulan yang tercatat pada kedua tahun berbeda."
    ))
  }
  
  catatan <- if (length(ini) < 12) {
    paste0("Perubahan dihitung pada ", length(ini), " bulan yang sama.")
  } else {
    ""
  }
  list(ok = TRUE, catatan = catatan)
}

# 4. Perubahan (%) tahun th dibanding tahun sebelumnya, per kelompok.
#    Hasil: list(tabel, sebanding, catatan).
hitung_perubahan <- function(data, kelompok, th) {
  th <- as.integer(th)
  
  total_tahun <- function(tahun_ini) {
    data |>
      dplyr::filter(.data$tahun == tahun_ini) |>
      dplyr::group_by(dplyr::across(dplyr::all_of(kelompok))) |>
      dplyr::summarise(total = safe_sum(.data$jumlah), .groups = "drop")
  }
  
  hasil  <- total_tahun(th)
  syarat <- cek_sebanding(data, th)
  
  if (!syarat$ok) {
    hasil$perubahan <- NA_real_
    return(list(tabel = hasil, sebanding = FALSE, catatan = syarat$catatan))
  }
  
  lalu <- total_tahun(th - 1L) |>
    dplyr::rename(total_lalu = "total")
  
  hasil <- hasil |>
    dplyr::left_join(lalu, by = kelompok) |>
    dplyr::mutate(
      perubahan = dplyr::if_else(
        !is.na(.data$total_lalu) & .data$total_lalu > 0,
        100 * (.data$total - .data$total_lalu) / .data$total_lalu,
        NA_real_
      )
    )
  
  list(tabel = hasil, sebanding = TRUE, catatan = syarat$catatan)
}

# 5. Total per tahun beserta perubahan terhadap tahun sebelumnya.
total_per_tahun <- function(data) {
  d <- data |>
    dplyr::group_by(.data$tahun) |>
    dplyr::summarise(
      total = safe_sum(.data$jumlah),
      n_bulan = dplyr::n_distinct(
        .data$bulan_num[!is.na(.data$jumlah) & !is.na(.data$bulan_num)]
      ),
      .groups = "drop"
    ) |>
    dplyr::arrange(.data$tahun)
  
  d$perubahan <- NA_real_
  for (i in seq_len(nrow(d))) {
    th <- d$tahun[i]
    if (cek_sebanding(data, th)$ok) {
      lalu <- d$total[d$tahun == th - 1L]
      if (length(lalu) == 1 && !is.na(lalu) && lalu > 0) {
        d$perubahan[i] <- 100 * (d$total[i] - lalu) / lalu
      }
    }
  }
  d
}

# 6. Persentase perubahan kunjungan bulanan
hitung_perubahan_bulanan <- function(b) {
  
  sebelumnya <- dplyr::lag(b$total)
  
  dplyr::if_else(
    is.finite(b$total) &
      is.finite(sebelumnya) &
      sebelumnya > 0,
    
    100 * (b$total - sebelumnya) / sebelumnya,
    
    NA_real_
  )
}

# 7. Klasifikasi periode kunjungan berdasarkan kuartil
klasifikasi_periode <- function(b) {
  
  valid <- is.finite(b$total)
  nilai <- b$total[valid]
  
  hasil <- rep(NA_character_, nrow(b))
  
  if (length(nilai) < 4) {
    return(hasil)
  }
  
  q <- stats::quantile(
    nilai,
    probs = c(0.25, 0.75),
    names = FALSE
  )
  
  hasil[valid] <- "Normal"
  
  if (q[1] < q[2]) {
    hasil[valid & b$total <= q[1]] <- "Relatif sepi"
    hasil[valid & b$total >= q[2]] <- "Relatif ramai"
  }
  
  hasil
}

# Ringkasan bulanan berdasarkan asal wisatawan
ringkas_asal_bulanan <- function(data) {
  
  data |>
    dplyr::filter(.data$asal %in% c("WNI", "WNA")) |>
    dplyr::group_by(.data$bulan_num, .data$asal) |>
    dplyr::summarise(
      total = safe_sum(.data$jumlah),
      .groups = "drop"
    ) |>
    tidyr::complete(
      bulan_num = 1:12,
      asal = c("WNI", "WNA")
    ) |>
    dplyr::arrange(.data$bulan_num)
}

# Destinasi tertinggi berdasarkan asal wisatawan
destinasi_tertinggi_asal <- function(data, asal_pilih) {
  
  data |>
    dplyr::filter(.data$asal == asal_pilih) |>
    dplyr::group_by(
      .data$destinasi,
      .data$kapanewon
    ) |>
    dplyr::summarise(
      total = safe_sum(.data$jumlah),
      lengkap = dplyr::n() == 12 &&
        dplyr::n_distinct(.data$bulan_num) == 12 &&
        all(is.finite(.data$jumlah)),
      .groups = "drop"
    ) |>
    dplyr::filter(
      .data$lengkap,
      is.finite(.data$total)
    ) |>
    dplyr::slice_max(
      order_by = .data$total,
      n = 1,
      with_ties = TRUE
    )
}

# Ringkasan kunjungan bulanan berdasarkan kategori
ringkas_kategori_bulanan <- function(data) {
  
  data |>
    dplyr::filter(!is.na(.data$kategori)) |>
    dplyr::group_by(
      .data$bulan_num,
      .data$kategori
    ) |>
    dplyr::summarise(
      total = safe_sum(.data$jumlah),
      .groups = "drop"
    ) |>
    tidyr::complete(
      bulan_num = 1:12,
      kategori
    ) |>
    dplyr::arrange(.data$kategori, .data$bulan_num)
}

# Komposisi kunjungan kategori per wilayah
ringkas_komposisi_wilayah <- function(data) {
  
  data |>
    dplyr::rename(wilayah = kapanewon) |>
    dplyr::filter(
      !is.na(.data$wilayah),
      !is.na(.data$kategori)
    ) |>
    dplyr::group_by(
      .data$wilayah,
      .data$kategori
    ) |>
    dplyr::summarise(
      total = safe_sum(.data$jumlah),
      .groups = "drop"
    ) |>
    dplyr::group_by(.data$wilayah) |>
    dplyr::mutate(
      total_wilayah = sum(.data$total),
      
      persen = dplyr::if_else(
        is.finite(.data$total_wilayah) &
          .data$total_wilayah > 0,
        
        100 * .data$total / .data$total_wilayah,
        
        NA_real_
      )
    ) |>
    dplyr::ungroup()
}