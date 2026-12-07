dashboard_ui <- function(id) {
  ns <- shiny::NS(id)
  
  # Kartu indikator: judul, ikon, dan isi (diisi oleh server)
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
    
    # Judul halaman
    shiny::div(
      class = "dash-heading",
      shiny::h3("Ringkasan Pariwisata"),
      shiny::textOutput(ns("subjudul"), container = shiny::p)
    ),
    
    # Kartu indikator
    shiny::div(
      class = "dash-kpi-row",
      kartu_kpi("Total Kunjungan", "users", "total_visits"),
      kartu_kpi("Jumlah Destinasi", "location-dot", "destination_count"),
      kartu_kpi("Jumlah Wilayah", "map-location-dot", "region_count"),
      kartu_kpi("Rata-rata Bulanan", "chart-column", "monthly_average"),
      kartu_kpi("Bulan Tertinggi", "calendar-check", "highest_month")
    ),
    
    # Insight otomatis
    shiny::uiOutput(ns("insight")),
    
    # Grafik utama
    shiny::div(
      class = "dash-grid",
      
      shiny::div(
        class = "dash-panel",
        shiny::h4("Tren Kunjungan Wisatawan"),
        shiny::p(
          class = "dash-panel-desc",
          "Perkembangan jumlah kunjungan setiap bulan"
        ),
        shiny::uiOutput(ns("panel_tren"))
      ),
      
      shiny::div(
        class = "dash-panel",
        shiny::h4("Komposisi Kategori"),
        shiny::p(
          class = "dash-panel-desc",
          "Kontribusi masing-masing kategori wisata"
        ),
        shiny::uiOutput(ns("panel_kategori"))
      )
    ),
    
    # TAMBAHAN 1: 5 destinasi unggulan (isinya sudah dibuat di dashboard_server.R)
    shiny::div(
      class = "dash-section",
      shiny::h4("5 Destinasi Unggulan"),
      shiny::p(
        class = "dash-panel-desc",
        "Destinasi dengan jumlah kunjungan tertinggi berdasarkan data lengkap."
      )
    ),
    shiny::uiOutput(ns("panel_tabel")),
    
    # TAMBAHAN 2: tabel data yang diunggah (sesuai rancangan fitur)
    shiny::div(
      class = "dash-section",
      shiny::h4("Data yang Diunggah"),
      shiny::p(
        class = "dash-panel-desc",
        paste(
          "Data setelah pembersihan dan penyesuaian format,",
          "yang dipakai oleh seluruh menu."
        )
      )
    ),
    shiny::uiOutput(ns("panel_data")),
    
    # Informasi sumber data dan kualitas
    shiny::div(
      class = "dash-grid sama dash-info",
      
      shiny::div(
        class = "dash-panel",
        shiny::h4("Periode dan Sumber Data"),
        shiny::textOutput(ns("period")),
        shiny::p(SOURCE_DESCRIPTION)
      ),
      
      shiny::div(
        class = "dash-panel",
        shiny::h4("Kualitas Data"),
        shiny::textOutput(ns("quality_note"))
      )
    )
  )
}