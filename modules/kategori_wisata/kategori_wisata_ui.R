kategori_wisata_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(

    shiny::div(
      class = "kj-halaman",
      
      shiny::h3("Kategori Wisata"),
      shiny::p(class = "kj-sub", "Perbandingan kunjungan berdasarkan kategori wisata."),
      
      shiny::uiOutput(ns("kartu")),
      
      
      shiny::div(
        class = "kj-dua-kolom sama",
        
        shiny::div(
          class = "kj-panel",
          shiny::h4("Total kunjungan per kategori"),
          
          shiny::p(
            class = "kj-sub",
            "Perbandingan jumlah kunjungan pada setiap kategori wisata pada tahun terpilih."
          ),
          plotly::plotlyOutput(ns("grafik"), height = "300px")
        ),
        
        shiny::div(
          class = "kj-panel",
          shiny::h4("Rincian kategori wisata"),
          
          shiny::p(
            class = "kj-sub",
            "Rincian jumlah kunjungan, kontribusi, dan perubahan kunjungan dibandingkan tahun sebelumnya."
          ),
          
          shiny::uiOutput(ns("tabel"))
        )
      ),
      
      shiny::textOutput(
        ns("catatan_data"),
        container = function(...) shiny::p(class = "kj-catatan", ...)
      )
    )
  )
}