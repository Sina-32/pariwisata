# ============================================================
# VISUALISASI KHUSUS ANALISIS KUNJUNGAN
# ============================================================


# 1. Grafik garis total bulanan
grafik_garis_bulanan <- function(
    b,
    rata = calc_descriptive(b$total)$mean,
    perubahan = NULL
) {
  
  info <- paste0(
    b$bulan,
    "<br>",
    angka_id(b$total),
    " kunjungan"
  )
  
  # Tambahan informasi perubahan bulanan
  if (!is.null(perubahan)) {
    
    info <- paste0(
      info,
      "<br>Perubahan: ",
      ifelse(
        is.na(perubahan),
        "Tidak tersedia",
        fmt_perubahan(perubahan)
      )
    )
  }
  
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
  
  # Garis rata-rata bulanan
  if (is.finite(rata)) {
    
    x_rata <- seq(1, 12, length.out = 221)
    
    p <- p |>
      plotly::add_trace(
        x = x_rata,
        y = rep(rata, length(x_rata)),
        
        type = "scatter",
        mode = "lines",
        
        line = list(
          color = WARNA$dark_gold,
          width = UKURAN$line_width,
          dash = "dash"
        ),
        
        hovertext = rep(
          paste0(
            "Rata-rata bulanan",
            "<br>",
            fmt_number(rata),
            " kunjungan"
          ),
          length(x_rata)
        ),
        
        hoverinfo = "text",
        showlegend = FALSE,
        inherit = FALSE
      )
  }
  
  p
}

# 2. Grafik batang total tahunan
# Grafik batang total tahunan

grafik_batang_tahunan <- function(
    t,
    tahun_pilih = NA,
    perubahan = NULL,
    catatan = NULL
) {
  
  tahun_txt <- as.character(t$tahun)
  
  terpilih <- !is.na(tahun_pilih) &
    tahun_txt == as.character(tahun_pilih)
  
  info <- paste0(
    "Tahun ", tahun_txt,
    "<br>",
    angka_id(t$total),
    " kunjungan"
  )
  
  # Tambahan informasi perubahan tahunan
  if (!is.null(perubahan)) {
    
    info <- paste0(
      info,
      "<br>Perubahan dibanding ",
      t$tahun - 1L,
      ": ",
      ifelse(
        is.na(perubahan),
        "Tidak tersedia",
        fmt_perubahan(perubahan)
      )
    )
  }
  
  # Keterangan kesebandingan data
  if (!is.null(catatan)) {
    
    info <- paste0(
      info,
      ifelse(
        nzchar(catatan),
        paste0("<br>", catatan),
        ""
      )
    )
  }
  
  grafik_batang(
    label = tahun_txt,
    total = t$total,
    
    warna = ifelse(
      terpilih,
      WARNA$primary,
      WARNA$beige
    ),
    
    hovertext = info,
    
    xaxis = list(type = "category")
  )
}

# 3. Grafik batang WNI dan WNA per bulan

# Grafik batang WNI dan WNA per bulan

grafik_batang_asal <- function(df) {
  
  df$asal <- factor(
    df$asal,
    levels = c("WNI", "WNA")
  )
  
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

# 4. Grafik batang horizontal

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


# 5. Warna kategori wisata

warna_kategori_wisata <- function(kategori) {
  
  kategori <- sort(
    unique(as.character(kategori))
  )
  
  warna <- stats::setNames(
    rep(
      PALET_UTAMA,
      length.out = length(kategori)
    ),
    kategori
  )
  
  warna_tetap <- c(
    "Wisata Alam" = WARNA$primary,
    "Wisata Buatan" = WARNA$gold,
    "Wisata Budaya" = WARNA$success
  )
  
  cocok <- intersect(
    names(warna),
    names(warna_tetap)
  )
  
  warna[cocok] <- warna_tetap[cocok]
  
  warna
}


# 6. Grafik garis bulanan per kategori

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


# 7. Tooltip komposisi kunjungan

tooltip_komposisi <- function(label, kelompok, total, persen) {
  
  paste0(
    label,
    "<br>",
    kelompok,
    "<br>",
    angka_id(total),
    " kunjungan",
    "<br>Proporsi: ",
    vapply(
      persen,
      fmt_percent,
      character(1),
      digits = 2
    )
  )
}


# 8. Grafik komposisi kategori per wilayah

grafik_komposisi_wilayah <- function(df) {
  
  df <- df |>
    dplyr::filter(
      is.finite(.data$persen)
    )
  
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
  
  kategori <- sort(
    unique(as.character(df$kategori))
  )
  
  df$kategori <- factor(
    df$kategori,
    levels = kategori
  )
  
  grafik_batang_bertumpuk(
    label = df$wilayah,
    persen = df$persen,
    kelompok = df$kategori,
    
    warna = warna_kategori_wisata(kategori),
    
    hovertext = tooltip_komposisi(
      df$wilayah,
      df$kategori,
      df$total,
      df$persen
    )
  )
}


# 9. Grafik komposisi wisatawan per kategori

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
  
  grafik_batang_bertumpuk(
    label = df$kategori,
    persen = df$persen,
    kelompok = df$asal,
    
    warna = c(
      "WNI" = WARNA$primary,
      "WNA" = WARNA$gold
    ),
    
    hovertext = tooltip_komposisi(
      df$kategori,
      df$asal,
      df$total,
      df$persen
    )
  ) |>
    plotly::layout(bargap = 0.45)
}