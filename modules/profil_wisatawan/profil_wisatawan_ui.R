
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
            paste(
              "Arahkan kursor pada batang untuk melihat",
              "jumlah dan persentase kunjungan.",
              "Persentase tidak tersedia jika data salah satu",
              "kelompok kosong atau total bulanan bernilai nol."
            )
          )
        ),
        
        # Komposisi wisatawan
      
      # Komposisi wisatawan
      shiny::div(
        class = "kj-panel",
        
        shiny::h4("Komposisi Wisatawan"),
        
        shiny::uiOutput(ns("komposisi"))
      ),
      
      # Komposisi wisatawan berdasarkan kategori
      shiny::div(
        class = "kj-panel",
        
        shiny::h4(
          "Komposisi Wisatawan per Kategori"
        ),
        
        shiny::p(
          class = "kj-sub",
          paste(
            "Perbandingan proporsi kunjungan WNI",
            "dan WNA pada setiap kategori wisata."
          )
        ),
        
        shiny::uiOutput(ns("komposisi_kategori")),
        
        shiny::p(
          class = "kj-catatan",
          paste(
            "Persentase dihitung berdasarkan",
            "total kunjungan masing-masing kategori."
          )
        )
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