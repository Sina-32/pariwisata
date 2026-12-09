
# ============================================================
# VISUALISASI KHUSUS ANALISIS KUNJUNGAN
# ============================================================


# Grafik garis total bulanan

# Grafik garis total bulanan
grafik_garis_bulanan <- function(b) {
  
  info <- paste0(
    b$bulan,
    "<br>",
    angka_id(b$total),
    " kunjungan"
  )
  
  rata <- calc_descriptive(b$total)$mean
  
  p <- grafik_garis(
    x = b$bulan_num,
    y = b$total,
    hovertext = info,
    
    xaxis = list(
      tickmode = "array",
      tickvals = 1:12,
      ticktext = substr(MONTHS_ID, 1, 3)
    )
  )
  
  if (is.finite(rata)) {
    p <- p |>
      plotly::layout(
        shapes = list(list(
          type = "line",
          xref = "paper",
          x0 = 0,
          x1 = 1,
          y0 = rata,
          y1 = rata,
          line = list(
            color = WARNA$dark_gold,
            width = UKURAN$line_width,
            dash = "dash"
          )
        ))
      )
  }
  
  p
}

# Grafik batang total per tahun

grafik_batang_tahunan <- function(t, tahun_pilih = NA) {
  
  tahun_txt <- as.character(t$tahun)
  
  terpilih <- !is.na(tahun_pilih) &
    tahun_txt == as.character(tahun_pilih)
  
  grafik_batang(
    label = tahun_txt,
    total = t$total,
    
    warna = ifelse(
      terpilih,
      WARNA$primary,
      WARNA$beige
    ),
    
    hovertext = paste0(
      "Tahun ",
      tahun_txt,
      "<br>",
      angka_id(t$total),
      " kunjungan"
    ),
    
    xaxis = list(type = "category")
  )
}


# Grafik batang WNI dan WNA per bulan
grafik_batang_asal <- function(df) {
  
  df <- df |>
    dplyr::group_by(.data$bulan_num) |>
    dplyr::mutate(
      total_bulan = sum(.data$total),
      
      persen = dplyr::if_else(
        is.finite(.data$total_bulan) &
          .data$total_bulan > 0,
        
        100 * .data$total / .data$total_bulan,
        
        NA_real_
      )
    ) |>
    dplyr::ungroup()
  
  info <- paste0(
    MONTHS_ID[df$bulan_num],
    " - ",
    df$asal,
    "<br>",
    angka_id(df$total),
    " kunjungan",
    "<br>Proporsi: ",
    vapply(
      df$persen,
      fmt_percent,
      character(1),
      digits = 2
    )
  )
  
  grafik_batang_berkelompok(
    x = df$bulan_num,
    y = df$total,
    kelompok = df$asal,
    
    warna = c(
      "WNI" = WARNA$primary,
      "WNA" = WARNA$gold
    ),
    
    hovertext = info,
    
    xaxis = list(
      tickmode = "array",
      tickvals = 1:12,
      ticktext = substr(MONTHS_ID, 1, 3)
    )
  )
}

# Grafik batang total per kelompok

grafik_batang_total <- function(label, total) {
  
  label <- factor(label, levels = label)
  
  grafik_batang(
    label = label,
    total = total,
    
    hovertext = paste0(
      label,
      "<br>",
      angka_id(total),
      " kunjungan"
    ),
    
    xaxis = list(
      type = "category",
      automargin = TRUE
    )
  )
}


# Grafik batang horizontal

grafik_batang_mendatar <- function(label, total) {
  
  label <- factor(
    label,
    levels = rev(label)
  )
  
  grafik_batang(
    label = label,
    total = total,
    mendatar = TRUE,
    
    hovertext = paste0(
      label,
      "<br>",
      angka_id(total),
      " kunjungan"
    ),
    
    yaxis = list(
      automargin = TRUE
    )
  )
}

# Warna kategori wisata
warna_kategori_wisata <- function(kategori) {
  
  kategori <- sort(unique(as.character(kategori)))
  
  warna <- stats::setNames(
    rep(PALET_UTAMA, length.out = length(kategori)),
    kategori
  )
  
  warna_tetap <- c(
    "Wisata Alam" = WARNA$primary,
    "Wisata Buatan" = WARNA$gold,
    "Wisata Budaya" = WARNA$success
  )
  
  cocok <- intersect(names(warna), names(warna_tetap))
  
  warna[cocok] <- warna_tetap[cocok]
  
  warna
}

# Grafik garis kunjungan bulanan per kategori
grafik_garis_kategori <- function(df) {
  
  info <- paste0(
    MONTH_LABELS[MONTHS_ID[df$bulan_num]],
    " - ",
    df$kategori,
    "<br>",
    angka_id(df$total),
    " kunjungan"
  )
  
  grafik_garis_berkelompok(
    x = df$bulan_num,
    y = df$total,
    kelompok = df$kategori,
    
    warna = warna_kategori_wisata(df$kategori),
    
    hovertext = info,
    
    xaxis = list(
      tickmode = "array",
      tickvals = 1:12,
      ticktext = MONTHS_ID
    )
  )
}

# Grafik komposisi kategori wisata per wilayah
grafik_komposisi_wilayah <- function(df) {
  
  df <- df |>
    dplyr::filter(is.finite(.data$persen))
  
  if (nrow(df) == 0) {
    return(
      grafik_kosong(
        "Komposisi kategori per wilayah belum tersedia"
      )
    )
  }
  
  df$wilayah <- factor(
    df$wilayah,
    levels = rev(sort(unique(df$wilayah)))
  )
  
  kategori <- sort(unique(as.character(df$kategori)))
  
  df$kategori <- factor(
    df$kategori,
    levels = kategori
  )
  
  warna_kategori <- warna_kategori_wisata(kategori)
  
  info <- paste0(
    df$wilayah,
    "<br>",
    df$kategori,
    "<br>",
    angka_id(df$total),
    " kunjungan",
    "<br>Proporsi: ",
    vapply(
      df$persen,
      fmt_percent,
      character(1),
      digits = 2
    )
  )
  
  grafik_batang_bertumpuk(
    label = df$wilayah,
    persen = df$persen,
    kelompok = df$kategori,
    warna = warna_kategori,
    hovertext = info
  )
}

# Grafik komposisi wisatawan per kategori
grafik_komposisi_wisatawan <- function(df) {
  
  if (nrow(df) == 0) {
    return(
      grafik_kosong(
        "Komposisi wisatawan per kategori belum tersedia"
      )
    )
  }
  
  df$kategori <- factor(
    df$kategori,
    levels = rev(sort(unique(df$kategori)))
  )
  
  df$asal <- factor(
    df$asal,
    levels = c("WNI", "WNA")
  )
  
  info <- paste0(
    df$kategori,
    "<br>",
    df$asal,
    "<br>",
    angka_id(df$total),
    " kunjungan",
    "<br>Proporsi: ",
    vapply(
      df$persen,
      fmt_percent,
      character(1),
      digits = 2
    )
  )
  
  grafik_batang_bertumpuk(
    label = df$kategori,
    persen = df$persen,
    kelompok = df$asal,
    
    warna = c(
      "WNI" = WARNA$primary,
      "WNA" = WARNA$gold
    ),
    
    hovertext = info
  ) |>
    plotly::layout(bargap = 0.45)
}