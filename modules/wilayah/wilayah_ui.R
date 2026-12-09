wilayah_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    
    shiny::div(
      class = "kj-halaman",
      
      # Judul halaman
      shiny::h3("Analisis Wilayah"),
      
      shiny::p(
        class = "kj-sub",
        "Persebaran kunjungan dan jumlah destinasi per wilayah."
      ),
      
      # Kartu statistik
      shiny::uiOutput(ns("kartu")),
      
      # Total kunjungan per wilayah
      shiny::div(
        class = "kj-panel",
        
        shiny::h4("Total kunjungan per wilayah"),
        
        shiny::p(
          class = "kj-sub",
          paste(
            "Perbandingan jumlah kunjungan",
            "pada setiap wilayah pada tahun terpilih."
          )
        ),
        
        plotly::plotlyOutput(
          ns("grafik"),
          height = "460px"
        )
      ),
      
      # Komposisi kategori wisata per wilayah
      shiny::div(
        class = "kj-panel",
        
        shiny::h4(
          "Komposisi Kategori Wisata per Wilayah"
        ),
        
        shiny::p(
          class = "kj-sub",
          paste(
            "Perbandingan proporsi kunjungan",
            "berdasarkan kategori wisata",
            "pada setiap wilayah."
          )
        ),
        
        shiny::div(
          class = "kj-grafik-scroll",
          
          shiny::uiOutput(
            ns("komposisi_ui")
          )
        ),
        
        shiny::div(
          class = "kj-catatan-grafik",
          paste(
            "Arahkan kursor pada batang untuk melihat",
            "kategori, jumlah, dan persentase kunjungan.",
            "Persentase dihitung dari kunjungan tercatat",
            "pada masing-masing wilayah.",
            "Wilayah dengan total kategori yang tidak tersedia",
            "atau total kunjungan nol tidak ditampilkan."
          )
        )
      ),
      
      # Rincian analisis wilayah
      shiny::div(
        class = "kj-panel",
        
        shiny::h4("Rincian analisis wilayah"),
        
        shiny::p(
          class = "kj-sub",
          paste(
            "Rincian jumlah destinasi, kunjungan,",
            "kontribusi, peringkat, serta perubahan",
            "kunjungan jika tersedia data pembanding."
          )
        ),
        
        shiny::uiOutput(ns("tabel")),
        
        shiny::p(
          class = "kj-catatan",
          paste(
            "Perubahan dihitung dibandingkan tahun sebelumnya.",
            "Tanda (-) menunjukkan perubahan tidak dapat dihitung.",
            "Kolom perubahan tidak ditampilkan apabila",
            "seluruh wilayah tidak memiliki hasil perhitungan",
            "perubahan yang tersedia."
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