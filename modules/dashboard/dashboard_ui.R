# ============================================================
# DASHBOARD - sesuai rancangan "Penyajian"
#   1. Pilihan tahun/periode      -> selectInput "tahun_global" (app.R)
#   2. Kartu angka (3 kartu)      -> total kunjungan, destinasi, wilayah
#   4. Area unggah file           -> upload_area_ui()
#   5. Tabel data yang diunggah   -> panel_data
# Grafik, insight, dan destinasi unggulan sengaja tidak dipasang.
# ============================================================

# Area unggah. ID sengaja TANPA namespace (file_data, panel_berkas,
# banner_gagal, unduh_data) karena diproses di server utama app.R.
upload_area_ui <- function() {
  shiny::div(
    class = "dash-upload-card",
    
    # fileInput asli Shiny: disembunyikan total oleh upload.css
    shiny::div(
      class = "dash-upload-asli",
      shiny::fileInput(
        "file_data",
        label = NULL,
        multiple = TRUE,
        accept = c(".xlsx", ".xls", ".csv")
      )
    ),
    
    # Satu-satunya yang terlihat: area klik / seret-lepas
    shiny::tags$label(
      class = "dash-upload-zone",
      `for` = "file_data",
      shiny::span(class = "dash-upload-ikon", shiny::icon("cloud-arrow-up")),
      shiny::span(
        class = "dash-upload-isi",
        shiny::span(class = "dash-upload-judul", "Tambah atau perbarui data"),
        shiny::span(
          class = "dash-upload-teks",
          "Seret file Excel atau CSV ke sini, atau klik untuk memilih."
        ),
        shiny::span(
          class = "dash-upload-petunjuk",
          "Satu file untuk setiap tahun. File dengan tahun yang sama ",
          "akan menggantikan data lama."
        )
      ),
      shiny::span(class = "dash-upload-tombol", "Pilih file")
    ),
    
    # Daftar file yang sudah dimuat + tombol unduh
    shiny::uiOutput("panel_berkas"),
    
    # Pesan bila ada file gagal dimuat
    shiny::uiOutput("banner_gagal")
  )
}

# Hero banner dashboard (dipanggil di dashboard_ui, tepat di bawah judul).
# Gambar: www/img/hero-borobudur.jpg (ganti file ini untuk foto lain).
dashboard_hero_ui <- function() {
  shiny::div(
    class = "dash-hero",
    
    shiny::div(
      class = "dash-hero-teks",
      shiny::div(class = "dash-hero-eyebrow", "Pariwisata Analytics"),
      shiny::h2(class = "dash-hero-judul", "Jelajahi Keindahan Indonesia"),
      shiny::p(
        class = "dash-hero-deskripsi",
        paste(
          "Temukan destinasi wisata terbaik, pengalaman budaya yang",
          "autentik, dan petualangan tak terlupakan di berbagai penjuru",
          "nusantara."
        )
      )
    ),
    
    shiny::div(
      class = "dash-hero-foto",
      role = "img",
      `aria-label` = "Stupa Candi Borobudur"
    )
  )
}

dashboard_ui <- function(id) {
  ns <- shiny::NS(id)
  
  kartu_kpi <- function(judul, ikon, keluaran) {
    shiny::div(
      class = "dash-kpi",
      shiny::div(
        class = "dash-kpi-head",
        shiny::span(class = "dash-kpi-title", judul),
        shiny::span(class = "dash-kpi-ikon", shiny::icon(ikon))
      ),
      shiny::uiOutput(ns(keluaran))
    )
  }
  
  shiny::tagList(
    
    # Hero banner (di bawah judul "Dashboard", di atas kartu angka)
    dashboard_hero_ui(),
    
    # 2. Kartu angka
    shiny::div(
      class = "dash-kpi-row",
      kartu_kpi("Total Kunjungan", "users", "total_visits"),
      kartu_kpi("Jumlah Destinasi", "location-dot", "destination_count"),
      kartu_kpi("Jumlah Wilayah", "map-location-dot", "region_count")
    ),
    
    # 4. Area unggah
    upload_area_ui(),
    
    # 5. Tabel data yang diunggah
    shiny::div(
      class = "dash-section",
      shiny::h4("Data yang Diunggah"),
      shiny::textOutput(
        ns("ket_tabel"),
        container = function(...) shiny::p(class = "dash-panel-desc", ...)
      )
    ),
    shiny::uiOutput(ns("panel_data"))
  )
}