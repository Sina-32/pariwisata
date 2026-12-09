# ============================================================
# PELUANG PENGEMBANGAN - TAMPILAN (Anggota 3)
# Memakai komponen global: kj-halaman, kj-panel, kj-sub,
# kj-kartu-baris, kj-catatan, app-pagination, dan fungsi plotly.
# ============================================================

peluang_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::div(
    class = "kj-halaman",

    # Styling khusus tabel Indikasi Peluang agar kolom tidak terjepit.
    shiny::tags$style(shiny::HTML("
      .peluang-table-wrap {
        width: 100%;
        max-width: 100%;
        min-width: 0;
        overflow: hidden;
      }

      .peluang-table-wrap .dataTables_wrapper,
      .peluang-table-wrap .dataTables_scroll {
        width: 100%;
        max-width: 100%;
        min-width: 0;
      }

      .peluang-table-wrap .dataTables_scrollBody {
        overflow-x: auto !important;
      }

      .peluang-table-wrap table.kj-tabel.dataTable {
        width: 1335px !important;
        min-width: 1335px !important;
        table-layout: fixed !important;
      }

      .peluang-table-wrap table.kj-tabel.dataTable th,
      .peluang-table-wrap table.kj-tabel.dataTable td {
        padding: 11px 12px;
        vertical-align: top;
        line-height: 1.45;
      }

      .peluang-table-wrap table.kj-tabel.dataTable th {
        white-space: normal !important;
        vertical-align: middle;
      }

      .peluang-table-wrap table.kj-tabel.dataTable th:nth-child(1),
      .peluang-table-wrap table.kj-tabel.dataTable td:nth-child(1) {
        width: 190px !important;
        min-width: 190px !important;
        white-space: normal !important;
        text-align: left !important;
      }

      .peluang-table-wrap table.kj-tabel.dataTable th:nth-child(2),
      .peluang-table-wrap table.kj-tabel.dataTable td:nth-child(2) {
        width: 105px !important;
        min-width: 105px !important;
        white-space: nowrap !important;
      }

      .peluang-table-wrap table.kj-tabel.dataTable th:nth-child(3),
      .peluang-table-wrap table.kj-tabel.dataTable td:nth-child(3) {
        width: 135px !important;
        min-width: 135px !important;
        white-space: nowrap !important;
      }

      .peluang-table-wrap table.kj-tabel.dataTable th:nth-child(4),
      .peluang-table-wrap table.kj-tabel.dataTable td:nth-child(4) {
        width: 160px !important;
        min-width: 160px !important;
        white-space: nowrap !important;
      }

      .peluang-table-wrap table.kj-tabel.dataTable th:nth-child(5),
      .peluang-table-wrap table.kj-tabel.dataTable td:nth-child(5) {
        width: 110px !important;
        min-width: 110px !important;
        white-space: nowrap !important;
      }

      .peluang-table-wrap table.kj-tabel.dataTable th:nth-child(6),
      .peluang-table-wrap table.kj-tabel.dataTable td:nth-child(6) {
        width: 125px !important;
        min-width: 125px !important;
        white-space: nowrap !important;
      }

      .peluang-table-wrap table.kj-tabel.dataTable th:nth-child(7),
      .peluang-table-wrap table.kj-tabel.dataTable td:nth-child(7) {
        width: 190px !important;
        min-width: 190px !important;
        white-space: pre-line !important;
        text-align: left !important;
      }

      .peluang-table-wrap table.kj-tabel.dataTable th:nth-child(8),
      .peluang-table-wrap table.kj-tabel.dataTable td:nth-child(8) {
        width: 320px !important;
        min-width: 320px !important;
        white-space: normal !important;
        overflow-wrap: anywhere;
        text-align: left !important;
      }

      @media (max-width: 768px) {
        .peluang-table-wrap table.kj-tabel.dataTable {
          width: 1335px !important;
          min-width: 1335px !important;
        }
      }
    ")),
    
    shiny::h3("Peluang Pengembangan"),
    
    shiny::p(
      class = "kj-sub",
      "Analisis potensi pengembangan berdasarkan seluruh riwayat data pariwisata yang telah diunggah."
    ),

    # Periode otomatis dari seluruh dataset; tidak mengikuti filter tahun global.
    shiny::uiOutput(ns("period_note")),
    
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
            "Pilih sudut pandang analisis. Seluruh tahun dengan data lengkap akan digunakan."
          ),
          
          shiny::radioButtons(
            ns("group"),
            label = NULL,
            choices = c(
              "Wilayah" = "wilayah",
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
              "Wilayah dan kategori: jumlah destinasi dibandingkan dengan akumulasi kunjungan.",
              "Destinasi: 10 destinasi dengan akumulasi kunjungan tertinggi."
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
            class = "app-pagination peluang-table-wrap",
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

          shiny::h4("Analisis Potensi Pengembangan"),

          shiny::p(
            class = "kj-sub",
            paste(
              "Masukkan informasi rencana pengembangan. Aplikasi akan membaca seluruh data historis",
              "untuk menampilkan kondisi, pembanding, rentang destinasi sejenis, dan pola wisatawan."
            )
          ),

          shiny::textInput(
            ns("proposal_name"),
            "Judul usulan",
            width = "100%",
            placeholder = "Contoh: Pengembangan kawasan wisata alam"
          ),

          shiny::radioButtons(
            ns("proposal_type"),
            "Jenis usulan",
            choices = c(
              "Destinasi baru" = "baru",
              "Pengembangan destinasi lama" = "lama"
            ),
            inline = TRUE
          ),

          shiny::uiOutput(ns("proposal_fields")),

          shiny::textAreaInput(
            ns("proposal_description"),
            "Deskripsi usulan",
            width = "100%",
            rows = 3,
            placeholder = "Jelaskan rencana atau tujuan pengembangan secara singkat"
          ),

          shiny::actionButton(
            ns("analyze_proposal"),
            "Analisis Potensi",
            class = "btn-primary",
            icon = shiny::icon("chart-line")
          )
        ),

        # Hasil analisis ringkas dan terstruktur; tidak menyimpan usulan ke RDS.
        shiny::uiOutput(ns("proposal_result")),

        shiny::div(
          class = "kj-panel",
          shiny::h4("Perkembangan Historis"),
          shiny::p(
            class = "kj-sub",
            "Perbandingan perkembangan data kombinasi wilayah-kategori atau destinasi terkait dengan wilayah dan kategori."
          ),
          plotly::plotlyOutput(ns("proposal_trend"), height = "320px")
        )
      )
    )
  )
}
