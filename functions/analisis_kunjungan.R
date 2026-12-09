# ============================================================
# PENGOLAHAN DATA ANALISIS KUNJUNGAN
# ============================================================

# 1. Ringkasan per kelompok
ringkas_kelompok <- function(data, kelompok) {
  data |>
    dplyr::group_by(
      dplyr::across(dplyr::all_of(kelompok))
    ) |>
    dplyr::summarise(
      total = safe_sum(.data$jumlah),
      
      n_destinasi = dplyr::n_distinct(
        paste(.data$destinasi, .data$kapanewon)
      ),
      
      n_kosong = sum(is.na(.data$jumlah)),
      
      .groups = "drop"
    ) |>
    dplyr::mutate(
      persen = hitung_persentase(.data$total)
    ) |>
    dplyr::arrange(dplyr::desc(.data$total))
}

# 2. Bulan yang memiliki data pada tahun tertentu

bulan_ada <- function(data, th) {
  d <- data[
    !is.na(data$tahun) &
      data$tahun == th &
      !is.na(data$jumlah),
    ,
    drop = FALSE
  ]
  sort(unique(d$bulan_num))
}

# 3. Pemeriksaan kesebandingan tahun
cek_sebanding <- function(data, th) {
  ini <- bulan_ada(data, th)
  lalu <- bulan_ada(data, th - 1L)
  if (length(ini) == 0) {
    return(list(
      ok = FALSE,
      catatan = "Data tahun terpilih belum tersedia."
    ))
  }
  if (length(lalu) == 0) {
    return(list(
      ok = FALSE,
      catatan = "Data tahun sebelumnya belum tersedia."
    ))
  }
  
  if (!setequal(ini, lalu)) {
    return(list(
      ok = FALSE,
      catatan = paste(
        "Perubahan tidak dihitung karena",
        "bulan yang tercatat pada kedua tahun berbeda."
      )
    ))
  }
  catatan <- if (length(ini) < 12) {
    paste0(
      "Perubahan dihitung pada ",
      length(ini),
      " bulan yang sama."
    )
  } else {
    ""
  }
  list(
    ok = TRUE,
    catatan = catatan
  )
}

# 4. Perubahan tahunan per kelompok
hitung_perubahan <- function(data, kelompok, th) {
  th <- as.integer(th)
  total_tahun <- function(tahun_ini) {
    data |>
      dplyr::filter(.data$tahun == tahun_ini) |>
      dplyr::group_by(
        dplyr::across(dplyr::all_of(kelompok))
      ) |>
      dplyr::summarise(
        total = safe_sum(.data$jumlah),
        .groups = "drop"
      )
  }
  
  hasil <- total_tahun(th)
  syarat <- cek_sebanding(data, th)
  if (!syarat$ok) {
    hasil$perubahan <- rep(
      NA_real_,
      nrow(hasil)
    )
    return(list(
      tabel = hasil,
      sebanding = FALSE,
      catatan = syarat$catatan
    ))
  }
  
  lalu <- total_tahun(th - 1L) |>
    dplyr::rename(total_lalu = total)
  
  hasil <- hasil |>
    dplyr::left_join(lalu, by = kelompok) |>
    dplyr::mutate(
      perubahan = hitung_persen_perubahan(
        .data$total,
        .data$total_lalu
      )
    )
  
  list(
    tabel = hasil,
    sebanding = TRUE,
    catatan = syarat$catatan
  )
}

# 5. Ringkasan kelompok beserta perubahan tahunan
ringkas_dengan_perubahan <- function(data, kelompok, th) {
  d <- filter_year_data(data, th)
  
  if (nrow(d) == 0) return(NULL)
  
  r <- ringkas_kelompok(d, kelompok)
  p <- hitung_perubahan(data, kelompok, th)
  r$perubahan <- p$tabel$perubahan[
    match(
      r[[kelompok]],
      p$tabel[[kelompok]]
    )
  ]
  
  list(
    tabel = r,
    catatan = p$catatan
  )
}

# 6. Total dan perubahan kunjungan per tahun
total_per_tahun <- function(data) {
  
  d <- data |>
    dplyr::group_by(.data$tahun) |>
    dplyr::summarise(
      total = safe_sum(.data$jumlah),
      
      n_bulan = dplyr::n_distinct(
        .data$bulan_num[
          !is.na(.data$jumlah) &
            !is.na(.data$bulan_num)
        ]
      ),
      
      .groups = "drop"
    ) |>
    dplyr::arrange(.data$tahun)
  
  d$perubahan <- rep(NA_real_, nrow(d))
  for (i in seq_len(nrow(d))) {
    th <- d$tahun[i]
    
    if (cek_sebanding(data, th)$ok) {
      lalu <- d$total[d$tahun == th - 1L]
      if (length(lalu) == 1) {
        d$perubahan[i] <- hitung_persen_perubahan(
          d$total[i],
          lalu
        )
      }
    }
  }
  d
}

# 7. Perubahan kunjungan bulanan
hitung_perubahan_bulanan <- function(b) {
  hitung_persen_perubahan(
    b$total,
    dplyr::lag(b$total)
  )
}

# 8. Klasifikasi periode kunjungan
klasifikasi_periode <- function(b) {
  
  valid <- is.finite(b$total)
  nilai <- b$total[valid]
  hasil <- rep(
    NA_character_,
    nrow(b)
  )
  
  if (length(nilai) < 4) {
    return(hasil)
  }
  
  q <- hitung_kuartil(nilai)
  
  hasil[valid] <- "Normal"
  
  if (q[1] < q[2]) {
    
    hasil[valid & b$total <= q[1]] <-
      "Relatif sepi"
    
    hasil[valid & b$total >= q[2]] <-
      "Relatif ramai"
  }
  hasil
}

# 9. Ringkasan bulanan berdasarkan kelompok
ringkas_bulanan <- function(
    data,
    kelompok,
    nilai_kelompok = NULL
) {
  
  d <- data |>
    dplyr::filter(
      !is.na(.data[[kelompok]])
    )
  
  if (!is.null(nilai_kelompok)) {
    
    d <- d |>
      dplyr::filter(
        .data[[kelompok]] %in% nilai_kelompok
      )
  }
  
  hasil <- d |>
    dplyr::group_by(
      .data$bulan_num,
      dplyr::across(
        dplyr::all_of(kelompok)
      )
    ) |>
    dplyr::summarise(
      total = safe_sum(.data$jumlah),
      .groups = "drop"
    )
  
  if (is.null(nilai_kelompok)) {
    hasil <- hasil |>
      tidyr::complete(
        bulan_num = 1:12,
        !!rlang::sym(kelompok)
      )
  } else {
    hasil <- hasil |>
      tidyr::complete(
        bulan_num = 1:12,
        !!rlang::sym(kelompok) := nilai_kelompok
      )
  }
  hasil
}

# 10. Ringkasan bulanan WNI dan WNA
ringkas_asal_bulanan <- function(data) {
  ringkas_bulanan(
    data,
    "asal",
    c("WNI", "WNA")
  ) |>
    dplyr::group_by(.data$bulan_num) |>
    dplyr::mutate(
      persen = hitung_persentase(
        .data$total,
        na.rm = FALSE
      )
    ) |>
    dplyr::ungroup() |>
    dplyr::arrange(.data$bulan_num)
}

# 11. Ringkasan bulanan kategori wisata

ringkas_kategori_bulanan <- function(data) {
  ringkas_bulanan(data, "kategori") |>
    dplyr::arrange(
      .data$kategori,
      .data$bulan_num
    )
}

# 12. Destinasi tertinggi berdasarkan asal wisatawan

destinasi_tertinggi_asal <- function(data, asal_pilih) {
  
  data |>
    dplyr::filter(
      .data$asal == asal_pilih
    ) |>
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

# 13. Komposisi wisatawan per kategori
ringkas_komposisi_wisatawan <- function(data) {
  
  data |>
    dplyr::filter(
      !is.na(.data$kategori),
      .data$asal %in% c("WNI", "WNA")
    ) |>
    dplyr::group_by(.data$kategori) |>
    dplyr::group_modify(
      ~ ringkas_kelompok(.x, "asal")
    ) |>
    dplyr::filter(
      dplyr::n() == 2,
      all(is.finite(.data$persen)),
      all(.data$persen >= 0),
      abs(sum(.data$persen) - 100) < 0.01
    ) |>
    dplyr::ungroup()
}

# 14. Komposisi kategori wisata per wilayah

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
      
      persen = hitung_persentase(
        .data$total,
        na.rm = FALSE
      )
    ) |>
    dplyr::ungroup()
}