
profil_wisatawan_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    shiny::div(
      class = "kj-halaman kj-profil",
      
      shiny::h3("Profil Wisatawan"),
      
      shiny::p(
        class = "kj-sub",
        "Perbandingan kunjungan wisatawan nusantara (WNI) dan mancanegara (WNA)."
      ),
      
      # Kartu statistik
      shiny::uiOutput(ns("kartu")),
      
      # Perbandingan kunjungan bulanan
      shiny::div(
        class = "kj-panel",
        
        shiny::h4("Perbandingan kunjungan setiap bulan"),
        
        shiny::p(
          class = "kj-sub",
          "Perbandingan jumlah kunjungan WNI dan WNA pada tahun terpilih."
        ),
        
        plotly::plotlyOutput(
          ns("grafik_bulanan"),
          height = "340px"
        ),
        
        shiny::div(
          class = "kj-catatan-grafik",
          "Grafik menampilkan perbandingan WNI dan WNA berdasarkan data bulan yang tersedia."
        )
      ),
      
      # Komposisi wisatawan
      shiny::div(
        class = "kj-panel",
        
        shiny::h4("Komposisi Wisatawan"),
        
        shiny::uiOutput(ns("komposisi"))
      ),
      
      # Catatan kualitas data
      shiny::textOutput(
        ns("catatan_data"),
        container = function(...) {
          shiny::p(class = "kj-catatan", ...)
        }
      )
    )
  )
}