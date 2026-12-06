wilayah_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(

    shiny::div(
      class = "kj-halaman",
      
      shiny::h3("Analisis Wilayah"),
      shiny::p(class = "kj-sub", "Persebaran kunjungan dan jumlah destinasi per wilayah."),
      
      shiny::uiOutput(ns("kartu")),
        
      shiny::div(
        class = "kj-panel",
        shiny::h4("Total kunjungan per wilayah"),
        shiny::p(
          class = "kj-sub",
          "Perbandingan jumlah kunjungan pada setiap wilayah pada tahun terpilih."
        ),
        plotly::plotlyOutput(ns("grafik"), height = "460px")
      ),
        
      shiny::div(
        class = "kj-panel",
        shiny::h4("Rincian analisis wilayah"),
        shiny::p(
          class = "kj-sub",
          "Rincian jumlah destinasi, kunjungan, kontribusi, peringkat, serta perubahan kunjungan jika tersedia data pembanding."
        ),
        shiny::uiOutput(ns("tabel"))
      ),
      
      shiny::textOutput(
        ns("catatan_data"),
        container = function(...) shiny::p(class = "kj-catatan", ...)
      )
    )
  )
}