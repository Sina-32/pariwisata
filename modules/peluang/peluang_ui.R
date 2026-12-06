# ============================================================
# PELUANG PENGEMBANGAN - TAMPILAN (Anggota 3)
# Memakai komponen global: kj-halaman, kj-panel, kj-sub,
# kj-kartu-baris, kj-catatan, app-pagination, dan fungsi plotly.
# ============================================================

peluang_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::div(
    class = "kj-halaman",
    
    shiny::h3("Peluang Pengembangan"),
    
    shiny::p(
      class = "kj-sub",
      "Kajian awal berdasarkan data kunjungan dan pencatatan usulan pengembangan."
    ),
    
    shiny::tabsetPanel(
      id = ns("tabs"),
      
      # --------------------------------------------------------
      # A. Analisis peluang
      # --------------------------------------------------------
      shiny::tabPanel(
        "Analisis Peluang",
        
        shiny::div(
          class = "kj-panel",
          
          shiny::h4("Objek Analisis"),
          
          shiny::p(
            class = "kj-sub",
            "Pilih objek yang ingin dibandingkan pada tahun analisis."
          ),
          
          shiny::radioButtons(
            ns("group"),
            label = NULL,
            choices = c(
              "Wilayah" = "kapanewon",
              "Kategori wisata" = "kategori",
              "Destinasi" = "destinasi"
            ),
            inline = TRUE
          )
        ),
        
        shiny::uiOutput(ns("overview")),
        
        shiny::div(
          class = "kj-panel",
          
          shiny::h4("Perbandingan Jumlah Destinasi dan Kunjungan"),
          
          shiny::p(
            class = "kj-sub",
            paste(
              "Wilayah dan kategori: jumlah destinasi terhadap total kunjungan.",
              "Destinasi: 10 destinasi dengan kunjungan tertinggi."
            )
          ),
          
          plotly::plotlyOutput(ns("grafik"), height = "380px")
        ),
        
        shiny::div(
          class = "kj-panel",
          
          shiny::h4("Tabel Indikasi Peluang"),
          
          shiny::p(
            class = "kj-sub",
            "Pilih satu baris untuk melihat angka dasar yang digunakan pada indikasi."
          ),
          
          shiny::div(
            class = "app-pagination",
            DT::DTOutput(ns("opportunities"))
          ),
          
          shiny::uiOutput(ns("group_detail"))
        ),
        
        shiny::textOutput(
          ns("catatan_peluang"),
          container = function(...) shiny::p(class = "kj-catatan", ...)
        ),
        
        shiny::p(
          class = "kj-catatan",
          paste(
            "Indikasi statistik bukan penilaian kelayakan pembangunan.",
            "Jumlah destinasi yang sedikit tidak otomatis berarti kekurangan destinasi,",
            "dan kunjungan yang tinggi tidak otomatis membuktikan perlunya destinasi baru."
          )
        )
      ),
      
      # --------------------------------------------------------
      # B. Usulan pengembangan
      # --------------------------------------------------------
      shiny::tabPanel(
        "Usulan Pengembangan",
        
        shiny::div(
          class = "kj-panel",
          
          shiny::h4("Tambah Usulan"),
          
          shiny::p(
            class = "kj-sub",
            "Catat usulan destinasi baru atau pengembangan destinasi yang sudah ada."
          ),
          
          shiny::textInput(
            ns("name"),
            "Nama usulan",
            width = "100%",
            placeholder = "Masukkan nama usulan"
          ),
          
          shiny::radioButtons(
            ns("type"),
            "Jenis usulan",
            choices = c(
              "Destinasi baru" = "baru",
              "Pengembangan destinasi lama" = "lama"
            ),
            inline = TRUE
          ),
          
          shiny::uiOutput(ns("proposal_fields")),
          
          shiny::textAreaInput(
            ns("description"),
            "Deskripsi usulan",
            width = "100%",
            rows = 3,
            placeholder = "Jelaskan ide atau tujuan pengembangan secara singkat"
          ),
          
          shiny::actionButton(
            ns("save"),
            "Simpan usulan",
            class = "btn-primary"
          )
        ),
        
        shiny::div(
          class = "kj-panel",
          
          shiny::h4("Daftar Usulan"),
          
          shiny::p(
            class = "kj-sub",
            "Pilih satu baris untuk membuka detail dan statistik pembanding."
          ),
          
          shiny::div(
            class = "app-pagination",
            DT::DTOutput(ns("proposals"))
          )
        ),
        
        shiny::div(
          class = "kj-panel",
          
          shiny::h4("Detail Usulan"),
          
          shiny::uiOutput(ns("proposal_detail"))
        ),
        
        shiny::div(
          class = "kj-panel",
          
          shiny::h4("Perkembangan Kunjungan"),
          
          shiny::p(
            class = "kj-sub",
            "Total kunjungan tahunan wilayah, kategori, atau destinasi yang terkait dengan usulan."
          ),
          
          plotly::plotlyOutput(ns("history_plot"), height = "320px")
        )
      )
    )
  )
}
