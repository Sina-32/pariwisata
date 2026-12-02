
destinasi_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    shiny::h3("Analisis Destinasi"),
    shiny::p(
      "Membandingkan kunjungan objek wisata dan mengeksplorasi detail destinasi."
    ),
    
    shiny::wellPanel(
      shiny::h4("Filter destinasi"),
      shiny::fluidRow(
        shiny::column(
          6,
          shiny::selectInput(
            ns("category_filter"),
            "Kategori wisata",
            choices = "Semua"
          )
        ),
        shiny::column(
          6,
          shiny::selectInput(
            ns("area_filter"),
            "Kapanewon",
            choices = "Semua"
          )
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(
        7,
        shiny::wellPanel(
          shiny::h4("10 destinasi dengan kunjungan tertinggi"),
          shiny::plotOutput(
            ns("top_plot"),
            height = "370px"
          )
        )
      ),
      
      shiny::column(
        5,
        shiny::wellPanel(
          shiny::h4("Kunjungan terendah"),
          shiny::uiOutput(ns("lowest_destination")),
          shiny::p(
            "Hanya destinasi dengan data 12 bulan WNI/WNA lengkap dan tanpa duplikasi yang dibandingkan."
          )
        )
      )
    ),
    
    shiny::wellPanel(
      shiny::h4("Daftar seluruh destinasi"),
      shiny::p(
        "Gunakan fitur pencarian dan pengurutan pada tabel untuk menemukan destinasi."
      ),
      DT::DTOutput(ns("destination_table"))
    ),
    
    
    
    shiny::wellPanel(
      shiny::h4("Detail kunjungan destinasi"),
      
      shiny::selectInput(
        ns("destination_detail"),
        "Pilih destinasi",
        choices = character(0)
      ),
      
      # SECTION 1: KARTU STATISTIK
      shiny::div(
        style = "margin-top: 18px; margin-bottom: 30px;",
        shiny::h5("Ringkasan Statistik"),
        shiny::uiOutput(ns("detail_stats"))
      ),
      
      # SECTION 2: TREN BULANAN
      shiny::div(
        style = "
          margin-top: 20px;
          margin-bottom: 32px;
          padding-top: 22px;
          border-top: 1px solid #D8CEC5;
        ",
        shiny::h5("Tren Kunjungan Bulanan"),
        shiny::p(
          style = "color: #8A7A6E; margin-bottom: 16px;",
          "Perkembangan jumlah kunjungan destinasi dari Januari hingga Desember."
        ),
        shiny::plotOutput(
          ns("detail_plot"),
          height = "330px"
        )
      ),
      
      # SECTION 3: PERBANDINGAN WNI DAN WNA
      shiny::div(
        style = "
          margin-top: 20px;
          margin-bottom: 32px;
          padding-top: 22px;
          border-top: 1px solid #D8CEC5;
        ",
        shiny::h5("Perbandingan Kunjungan WNI dan WNA"),
        shiny::p(
          style = "color: #8A7A6E; margin-bottom: 16px;",
          "Perbandingan jumlah kunjungan wisatawan domestik dan mancanegara setiap bulan."
        ),
        shiny::plotOutput(
          ns("detail_origin_plot"),
          height = "330px"
        )
      ),
      
      # SECTION 4: TABEL BULANAN
      shiny::div(
        style = "
          margin-top: 20px;
          padding-top: 22px;
          border-top: 1px solid #D8CEC5;
        ",
        shiny::h5("Rincian Kunjungan Bulanan"),
        DT::DTOutput(ns("detail_table")),
        shiny::div(
          style = "margin-top: 12px;",
          shiny::textOutput(ns("detail_note"))
        )
      )
    ),

    
    shiny::wellPanel(
      shiny::h4("Catatan kualitas data"),
      shiny::textOutput(ns("quality_note"))
    )
  )
}
