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

# Pilihan terkunci (tidak bisa diklik) sampai ada data yang diunggah.
FILTER_SEMUA_KATEGORI <- "Semua Kategori"
FILTER_SEMUA_BULAN <- "Semua"

pilihan_terkunci <- function(id, label, pilihan, terpilih = pilihan[1]) {
  htmltools::tagQuery(
    shiny::selectInput(
      id, label,
      choices = pilihan, selected = terpilih,
      selectize = FALSE, width = "100%"
    )
  )$find("select")$addAttrs(disabled = NA)$allTags()
}

# Bar filter: Kategori Wisata, Tahun, dan Bulan.
# "tahun_dash" tanpa namespace karena disinkronkan di server utama (app.R).
filter_dashboard_ui <- function(ns) {
  shiny::div(
    class = "dash-filter-bar",
    
    shiny::div(
      class = "dash-filter",
      pilihan_terkunci(ns("kategori"), "Kategori Wisata", FILTER_SEMUA_KATEGORI)
    ),
    
    shiny::div(
      class = "dash-filter",
      pilihan_terkunci("tahun_dash", "Tahun", "Tidak tersedia")
    ),
    
    shiny::div(
      class = "dash-filter",
      pilihan_terkunci(
        ns("bulan"), "Bulan",
        c(
          stats::setNames(FILTER_SEMUA_BULAN, "Semua Bulan"),
          stats::setNames(MONTHS_ID, unname(MONTH_LABELS[MONTHS_ID]))
        ),
        FILTER_SEMUA_BULAN
      )
    ),
    
    shiny::textOutput(
      ns("ket_filter"),
      container = function(...) shiny::p(class = "dash-ket-filter", ...)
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
    
    # 2. Area unggah
    upload_area_ui(),
    
    # 3. Filter Kategori Wisata, Tahun, dan Bulan
    filter_dashboard_ui(ns),
    
    # 4. Kartu angka
    shiny::div(
      class = "dash-kpi-row",
      kartu_kpi("Total Kunjungan", "users", "total_visits"),
      kartu_kpi("Jumlah Destinasi", "location-dot", "destination_count"),
      kartu_kpi("Jumlah Wilayah", "map-location-dot", "region_count")
    ),
    
    # 5. Tabel rekapitulasi per destinasi
    shiny::div(
      class = "dash-section dash-section-aksi",
      shiny::div(
        shiny::h4("Rekapitulasi per Destinasi"),
        shiny::textOutput(
          ns("ket_rekap"),
          container = function(...) shiny::p(class = "dash-panel-desc", ...)
        )
      ),
      shiny::uiOutput(ns("aksi_rekap"))
    ),
    shiny::uiOutput(ns("panel_rekap")),
    
    # 6. Tabel data yang diunggah (lengkap, per bulan)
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