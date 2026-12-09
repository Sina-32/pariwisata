
tren_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(

    shiny::div(
      class = "kj-halaman kj-tren",
      
      # Judul halaman
      shiny::h3("Tren Kunjungan"),
      
      shiny::p(
        class = "kj-sub",
        paste(
          "Analisis perkembangan jumlah kunjungan",
          "wisatawan berdasarkan bulan dan tahun."
        )
      ),
      
      # Kartu statistik
      shiny::uiOutput(ns("kartu")),
      
      # Perkembangan kunjungan bulanan
      shiny::div(
        class = "kj-panel",
        
        shiny::h4("Perkembangan Kunjungan Bulanan"),
        
        shiny::p(
          class = "kj-sub",
          "Perubahan jumlah kunjungan wisatawan pada tahun terpilih."
        ),
        
        plotly::plotlyOutput(
          ns("grafik_bulanan"),
          height = "340px"
        ),
        
        # Keterangan statistik bulanan
        shiny::div(
          class = "kj-catatan-grafik",
          shiny::textOutput(ns("statistik_bulanan"))
        ),
        
        # Rincian data bulanan
        shiny::tags$details(
          class = "kj-rincian",
          
          shiny::tags$summary(
            "Lihat rincian data bulanan"
          ),
          
          shiny::div(
            class = "app-pagination",
            
            DT::DTOutput(ns("tabel_bulanan"))
          ),
          
          shiny::p(
            class = "kj-catatan",
            paste(
              "Tanda (-) berarti perubahan tidak dapat dihitung",
              "karena tidak terdapat bulan pembanding dalam tahun terpilih,",
              "data bulan berjalan atau sebelumnya tidak tersedia,",
              "atau jumlah kunjungan bulan sebelumnya bernilai nol."
            )
          )
        )  
      ),
      
      # Periode ramai dan sepi
      shiny::div(
        class = "kj-panel",
        
        shiny::h4("Pola Keramaian Kunjungan"),
        
        shiny::p(
          class = "kj-sub",
          "Klasifikasi tingkat kunjungan bulanan berdasarkan data historis tahun terpilih."
        ),
        
        shiny::uiOutput(ns("rekomendasi")),
        
        shiny::p(
          class = "kj-catatan",
          paste(
            "Klasifikasi berdasarkan kuartil jumlah kunjungan bulanan.",
            "Hasil menggambarkan kondisi historis,",
            "bukan prediksi keramaian aktual."
          )
        )
      ),
      
      # Perbandingan kunjungan tahunan
      shiny::div(
        class = "kj-panel",
        
        shiny::h4("Perbandingan Kunjungan Tahunan"),
        
        shiny::p(
          class = "kj-sub",
          paste(
            "Perbandingan total kunjungan wisatawan",
            "berdasarkan tahun yang tersedia."
          )
        ),
        
        plotly::plotlyOutput(
          ns("grafik_tahunan"),
          height = "300px"
        ),
        
        shiny::uiOutput(ns("perubahan"))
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