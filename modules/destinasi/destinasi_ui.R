# ============================================================
# ANALISIS DESTINASI - TAMPILAN (Anggota 3)
# Memakai komponen global: kj-halaman, kj-panel, kj-sub,
# kj-kartu-baris, kj-rincian, app-pagination, dan fungsi plotly.
# ============================================================

# Gaya bilah filter tabel destinasi (dipakai hanya di halaman ini)
destinasi_filter_css <- "
.kj-filter-bar {
  display: flex;
  flex-wrap: nowrap;
  align-items: center;
  justify-content: space-between;
  gap: 10px;
  margin: 4px 0 12px;
}
.kj-filter-bar .kj-filter-kiri {
  display: flex;
  flex-wrap: nowrap;
  align-items: center;
  gap: 8px;
  min-width: 0;
}
.kj-filter-bar .kj-filter-label {
  display: inline-flex;
  align-items: center;
  gap: 6px;
  margin: 0 2px 0 0;
  font-size: 12.5px;
  font-weight: 700;
  color: #3E1E0C;
  white-space: nowrap;
}
.kj-filter-bar .kj-filter-label svg,
.kj-filter-bar .kj-filter-label i {
  font-size: 11px;
  color: #5B2C12;
}
.kj-filter-bar .shiny-input-container,
.kj-filter-bar .form-group {
  width: auto !important;
  min-width: 0;
  margin: 0 !important;
}
.kj-filter-bar select,
.kj-filter-bar select.form-select,
.kj-filter-bar input[type='text'],
.kj-filter-bar input.form-control {
  box-sizing: border-box;
  height: 32px !important;
  min-height: 0;
  padding-top: 0;
  padding-bottom: 0;
  font-size: 12.5px !important;
  line-height: 30px;
  color: #2B1A10;
  background-color: #FFFFFF;
  border: 1px solid #E5E5E5;
  border-radius: 8px;
  box-shadow: none;
}
.kj-filter-bar select,
.kj-filter-bar select.form-select {
  width: auto !important;
  min-width: 130px;
  max-width: 180px;
  padding-left: 10px;
  padding-right: 28px;
  cursor: pointer;
}
.kj-filter-bar select:focus,
.kj-filter-bar input[type='text']:focus {
  border-color: #8E5B3A;
  box-shadow: 0 0 0 3px rgba(91, 44, 18, 0.12);
  outline: none;
}
.kj-filter-bar .kj-filter-reset {
  font-size: 12.5px;
  font-weight: 700;
  color: #5B2C12;
  text-decoration: none;
  white-space: nowrap;
}
.kj-filter-bar .kj-filter-reset:hover { text-decoration: underline; }
.kj-filter-bar .kj-filter-cari {
  position: relative;
  flex: 0 1 230px;
  min-width: 150px;
}
.kj-filter-bar .kj-filter-cari .shiny-input-container {
  width: 100% !important;
}
.kj-filter-bar .kj-filter-cari > svg,
.kj-filter-bar .kj-filter-cari > i {
  position: absolute;
  left: 10px;
  top: 50%;
  transform: translateY(-50%);
  z-index: 2;
  font-size: 12px;
  color: #77706B;
  pointer-events: none;
}
.kj-filter-bar .kj-filter-cari input[type='text'] {
  width: 100% !important;
  padding-left: 30px;
  padding-right: 10px;
}
@media (max-width: 700px) {
  .kj-filter-bar,
  .kj-filter-bar .kj-filter-kiri { flex-wrap: wrap; }
  .kj-filter-bar .kj-filter-cari { flex: 1 1 100%; }
}
.kj-pilih-destinasi {
  width: 100%;
  margin-bottom: 16px;
}
.kj-pilih-destinasi .shiny-input-container {
  width: 100% !important;
  margin: 0;
}
.kj-pilih-destinasi label.control-label {
  display: block;
  margin: 0 0 6px;
  font-size: 13px;
  font-weight: 700;
  color: #3E1E0C;
}
.kj-pilih-destinasi .selectize-input {
  display: flex;
  align-items: center;
  min-height: 40px;
  padding: 0 36px 0 14px;
  font-size: 14px;
  color: #3E1E0C;
  border: 1px solid #E5E5E5;
  border-radius: 10px;
  box-shadow: none;
}
.kj-pilih-destinasi .selectize-input.focus {
  border-color: #8E5B3A;
  box-shadow: 0 0 0 3px rgba(169, 130, 98, 0.18);
}
"

destinasi_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::div(
    class = "kj-halaman",
    
    shiny::tags$style(shiny::HTML(destinasi_filter_css)),
    
    shiny::h3("Analisis Destinasi"),
    
    shiny::p(
      class = "kj-sub",
      paste(
        "Bandingkan jumlah kunjungan antar destinasi dan telusuri",
        "perkembangan satu destinasi pada tahun terpilih."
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
      
      # Bilah filter: kategori dan wilayah di kiri, pencarian di kanan
      shiny::div(
        class = "kj-filter-bar",
        
        shiny::div(
          class = "kj-filter-kiri",
          
          shiny::span(
            class = "kj-filter-label",
            shiny::icon("filter"),
            "Filter:"
          ),
          
          shiny::selectInput(
            ns("category_filter"),
            label = NULL,
            choices = c("Semua kategori" = "Semua"),
            selectize = FALSE,
            width = "auto"
          ),
          
          shiny::selectInput(
            ns("area_filter"),
            label = NULL,
            choices = c("Semua wilayah" = "Semua"),
            selectize = FALSE,
            width = "auto"
          ),
          
          # Tautan atur ulang hanya muncul saat ada filter aktif
          shiny::conditionalPanel(
            condition = "input.category_filter != 'Semua' || input.area_filter != 'Semua'",
            ns = ns,
            shiny::actionLink(
              ns("reset_filter"),
              "Atur ulang",
              class = "kj-filter-reset"
            )
          )
        ),
        
        shiny::div(
          class = "kj-filter-cari",
          shiny::icon("magnifying-glass"),
          shiny::textInput(
            ns("table_search"),
            label = NULL,
            placeholder = "Cari destinasi...",
            width = "100%"
          )
        )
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
        class = "kj-pilih-destinasi",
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