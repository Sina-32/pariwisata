kategori_wisata_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    
    shiny::div(
      class = "kj-halaman",
      
      # Judul halaman
      shiny::h3("Kategori Wisata"),
      
      shiny::p(
        class = "kj-sub",
        paste(
          "Analisis jumlah dan perkembangan",
          "kunjungan berdasarkan kategori wisata."
        )
      ),
      
      # Kartu statistik
      shiny::uiOutput(ns("kartu")),
      
      # Perkembangan kunjungan per kategori
      shiny::div(
        class = "kj-panel",
        
        shiny::h4(
          "Perkembangan Kunjungan per Kategori"
        ),
        
        shiny::p(
          class = "kj-sub",
          paste(
            "Perbandingan perkembangan kunjungan",
            "bulanan setiap kategori wisata",
            "pada tahun terpilih."
          )
        ),
        
        plotly::plotlyOutput(
          ns("grafik"),
          height = "340px"
        ),
        
        # Keterangan grafik
        shiny::div(
          class = "kj-catatan-grafik",
          paste(
            "Arahkan kursor pada titik grafik untuk",
            "melihat jumlah kunjungan setiap kategori.",
            "Garis terputus menunjukkan data",
            "bulan yang tidak tersedia."
          )
        ),
        
        # Rincian kategori wisata
        shiny::tags$details(
          class = "kj-rincian",
          
          shiny::tags$summary(
            "Lihat rincian kategori wisata"
          ),
          
          shiny::uiOutput(ns("tabel")),
          
          shiny::p(
            class = "kj-catatan",
            paste(
              "Perubahan dihitung dibandingkan",
              "tahun sebelumnya.",
              "Tanda (-) berarti perubahan tidak dapat",
              "dihitung karena data pembanding",
              "tidak tersedia, tidak sebanding,",
              "atau bernilai nol."
            )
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