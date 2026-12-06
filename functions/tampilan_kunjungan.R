
# ============================================================
# VISUALISASI KHUSUS ANALISIS KUNJUNGAN
# ============================================================


# Grafik garis total bulanan

grafik_garis_bulanan <- function(b) {
  
  info <- paste0(
    b$bulan,
    "<br>",
    angka_id(b$total),
    " kunjungan"
  )
  
  grafik_garis(
    x = b$bulan_num,
    y = b$total,
    hovertext = info,
    
    xaxis = list(
      tickmode = "array",
      tickvals = 1:12,
      ticktext = substr(MONTHS_ID, 1, 3)
    )
  )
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
  
  info <- paste0(
    MONTHS_ID[df$bulan_num],
    " - ",
    df$asal,
    "<br>",
    angka_id(df$total),
    " kunjungan"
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
