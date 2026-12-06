# ============================================================
# ANALISIS DESTINASI - TAMPILAN (Anggota 3)
# Memakai komponen global: kj-halaman, kj-panel, kj-sub,
# kj-kartu-baris, kj-rincian, app-pagination, dan fungsi plotly.
# ============================================================

destinasi_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::div(
    class = "kj-halaman",
    
    shiny::h3("Analisis Destinasi"),
    
    shiny::p(
      class = "kj-sub",
      paste(
        "Bandingkan jumlah kunjungan antar destinasi dan telusuri",
        "perkembangan satu destinasi pada tahun terpilih."
      )
    ),
    
    # ----------------------------------------------------------
    # Filter daftar destinasi
    # ----------------------------------------------------------
    shiny::div(
      class = "kj-panel",
      
      shiny::h4("Filter Destinasi"),
      
      shiny::p(
        class = "kj-sub",
        "Saring destinasi berdasarkan kategori wisata dan wilayah."
      ),
      
      shiny::fluidRow(
        shiny::column(
          6,
          shiny::selectInput(
            ns("category_filter"),
            "Kategori wisata",
            choices = "Semua",
            width = "100%"
          )
        ),
        shiny::column(
          6,
          shiny::selectInput(
            ns("area_filter"),
            "Wilayah",
            choices = "Semua",
            width = "100%"
          )
        )
      )
    ),
    
    # Kartu ringkasan daftar destinasi
    shiny::uiOutput(ns("kartu")),
    
    # ----------------------------------------------------------
    # A. Perbandingan destinasi
    # ----------------------------------------------------------
    shiny::div(
      class = "kj-panel",
      
      shiny::h4("10 Destinasi dengan Kunjungan Tertinggi"),
      
      shiny::p(
        class = "kj-sub",
        "Total kunjungan destinasi pada tahun terpilih dan filter aktif."
      ),
      
      plotly::plotlyOutput(ns("top_plot"), height = "420px")
    ),
    
    shiny::div(
      class = "kj-panel",
      
      shiny::h4("Perbandingan Destinasi"),
      
      shiny::p(
        class = "kj-sub",
        paste(
          "Daftar seluruh destinasi beserta peringkat dan perubahan kunjungan.",
          "Klik satu baris untuk membuka detail destinasi."
        )
      ),
      
      shiny::textOutput(
        ns("overview"),
        container = function(...) shiny::p(class = "kj-catatan", ...)
      ),
      
      shiny::div(
        class = "app-pagination",
        DT::DTOutput(ns("destination_table"))
      )
    ),
    
    # ----------------------------------------------------------
    # B. Detail dan perkembangan destinasi
    # ----------------------------------------------------------
    shiny::div(
      class = "kj-panel",
      
      shiny::h4("Detail dan Perkembangan Destinasi"),
      
      shiny::p(
        class = "kj-sub",
        paste(
          "Pilih satu destinasi untuk melihat statistik, tren bulanan,",
          "dan komposisi wisatawan."
        )
      ),
      
      shiny::div(
        style = "max-width: 650px; width: 100%;",
        shiny::selectInput(
          ns("destination_detail"),
          "Pilih destinasi",
          choices = character(0),
          width = "100%"
        )
      ),
      
      shiny::uiOutput(ns("detail_cards")),
      
      shiny::textOutput(
        ns("detail_note"),
        container = function(...) shiny::p(class = "kj-catatan", ...)
      )
    ),
    
    shiny::div(
      class = "kj-panel",
      
      shiny::h4("Tren Kunjungan Bulanan"),
      
      shiny::p(
        class = "kj-sub",
        "Perkembangan jumlah kunjungan destinasi dari Januari hingga Desember."
      ),
      
      plotly::plotlyOutput(ns("detail_plot"), height = "340px"),
      
      shiny::tags$details(
        class = "kj-rincian",
        
        shiny::tags$summary("Lihat rincian data bulanan"),
        
        shiny::uiOutput(ns("detail_table"))
      )
    ),
    
    shiny::div(
      class = "kj-panel",
      
      shiny::h4("Perbandingan Kunjungan WNI dan WNA"),
      
      shiny::p(
        class = "kj-sub",
        "Jumlah kunjungan wisatawan nusantara dan mancanegara setiap bulan."
      ),
      
      plotly::plotlyOutput(ns("detail_origin_plot"), height = "340px"),
      
      shiny::div(
        class = "kj-catatan-grafik",
        shiny::textOutput(ns("origin_summary"))
      )
    ),
    
    shiny::div(
      class = "kj-panel",
      
      shiny::h4("Perkembangan Antar Tahun"),
      
      shiny::p(
        class = "kj-sub",
        "Perbandingan total kunjungan tahunan untuk destinasi yang sama."
      ),
      
      plotly::plotlyOutput(ns("annual_plot"), height = "300px"),
      
      shiny::uiOutput(ns("annual_table"))
    ),
    
    shiny::textOutput(
      ns("catatan_data"),
      container = function(...) shiny::p(class = "kj-catatan", ...)
    )
  )
}
