destinasi_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::tags$style(shiny::HTML(" 
      .dest-page {
        color: #403329;
        font-family: Arial, sans-serif;
      }

      .dest-page .dest-header { margin: 4px 0 22px; }
      .dest-page .dest-eyebrow {
        color: #967653;
        font-size: 12px;
        font-weight: 700;
        letter-spacing: .08em;
        text-transform: uppercase;
        margin-bottom: 7px;
      }
      .dest-page .dest-title {
        color: #403329;
        font-size: 26px;
        font-weight: 750;
        margin: 0 0 8px;
      }
      .dest-page .dest-subtitle {
        color: #897969;
        font-size: 14px;
        margin: 0;
      }

      .dest-page .dest-panel {
        background: #FFFEFC;
        border: 1px solid #E7DDD2;
        border-radius: 12px;
        padding: 20px;
        margin-bottom: 18px;
        box-shadow: 0 2px 7px rgba(65,45,30,.035);
      }
      .dest-page .dest-section-title {
        font-size: var(--sti-panel-title, 18px);
        font-weight: 600;
        color: #49382B;
        margin: 0 0 4px;
        line-height: 1.4;
      }
      .dest-page .dest-section-desc {
          color: #8A7869;
          font-size: var(--sti-panel-description, 14px);
          margin: 0 0 14px;
          line-height: 1.5;
      }
      .dest-page .dest-filter {
        background: #F7F1EA;
        border: 1px solid #E7DDD2;
        border-radius: 12px;
        padding: 18px 20px 5px;
        margin-bottom: 19px;
      }

      .dest-page .control-label {
        color: #594737;
        font-size: 13px;
        font-weight: 600;
      }
      .dest-page .form-control {
        border: 1px solid #D8C9B9;
        border-radius: 8px;
        color: #49382B;
        background: #FFFEFC;
        box-shadow: none;
        min-height: 42px;
      }
      .dest-page .form-control:focus {
        border-color: #A8896D;
        box-shadow: 0 0 0 3px rgba(168,137,109,.12);
      }

      .dest-page .selectize-control { width: 100% !important; }
      .dest-page .selectize-control.single .selectize-input {
        min-height: 48px;
        padding: 13px 38px 13px 14px;
        border: 1px solid #D8C9B9;
        border-radius: 8px;
        background: #FFFEFC;
        box-shadow: none;
        color: #49382B;
        font-size: 14px;
        line-height: 1.5;
        white-space: normal;
      }
      .dest-page .selectize-control.single .selectize-input.focus {
        border-color: #A8896D;
        box-shadow: 0 0 0 3px rgba(168,137,109,.12);
      }
      .dest-page .selectize-dropdown {
        border: 1px solid #D8C9B9;
        border-radius: 8px;
        color: #49382B;
      }
      .dest-page .selectize-dropdown .active {
        background: #F1E7DC;
        color: #49382B;
      }

      .dest-page .stat-card {
        min-height: 124px;
        display: flex;
        flex-direction: column;
        justify-content: space-between;
        background: #FAF6F1;
        border: 1px solid #E4D8CC;
        border-radius: 9px;
        padding: 15px;
        box-sizing: border-box;
        width: 100%;
      }
      .dest-page .stat-card.is-compact { min-height: 118px; }
      .dest-page .stat-label {
        color: #715B48;
        font-size: 13px;
        font-weight: 600;
        margin-bottom: 8px;
      }
      .dest-page .stat-value {
        color: #49382B;
        font-size: 24px;
        font-weight: 700;
        line-height: 1.15;
        word-break: break-word;
      }
      .dest-page .stat-card.is-text .stat-value {
        font-size: 20px;
        line-height: 1.15;
      }
      .dest-page .stat-subtitle {
        color: #9A8572;
        font-size: 12px;
        margin-top: 6px;
        line-height: 1.35;
        word-break: break-word;
      }
      .dest-page .dest-stats-row {
        display: flex;
        flex-wrap: wrap;
        align-items: stretch;
      }
      .dest-page .dest-stats-row > div {
        display: flex;
        margin-bottom: 12px;
      }

      .dest-page .lowest-value {
        color: #79583E;
        font-size: 34px;
        font-weight: 750;
        line-height: 1.2;
        margin: 4px 0 8px;
      }
      .dest-page .lowest-meta {
        color: #8A7869;
        font-size: 12px;
        margin-bottom: 10px;
      }
      .dest-page .lowest-names {
        color: #49382B;
        font-size: 13px;
        line-height: 1.55;
      }

      .dest-page .dest-note {
        background: #F7F1EA;
        border: 1px solid #EAE0D5;
        border-radius: 8px;
        padding: 10px 12px;
        color: #746354;
        font-size: 12px;
        line-height: 1.5;
        margin-top: 13px;
      }
      .dest-page .dest-divider {
        border-top: 1px solid #E7DDD2;
        margin: 24px 0;
      }
      .dest-page h5 {
        font-size: 15px;
        font-weight: 700;
        color: #49382B;
        margin-bottom: 6px;
      }
      .dest-page .dest-overview {
        color: #5f4d3d;
        font-size: 13px;
        font-weight: 600;
        margin-bottom: 12px;
      }

      .dest-page .dataTables_wrapper {
        width: 100%;
        color: #49382B;
        font-size: 12px;
      }
      .dest-page .dataTables_length,
      .dest-page .dataTables_filter {
        color: #715B48;
        font-size: 12px;
        margin-bottom: 8px;
      }
      .dest-page .dataTables_filter { margin-left: auto; }
      .dest-page .dataTables_filter input {
        width: 190px;
        min-height: 34px;
        padding: 6px 10px;
        margin-left: 7px;
        border: 1px solid #D8C9B9;
        border-radius: 7px;
        background: #FFFEFC;
        color: #49382B;
        outline: none;
      }
      .dest-page .dataTables_filter input:focus {
        border-color: #A8896D;
        box-shadow: 0 0 0 3px rgba(168,137,109,.12);
      }
      .dest-page .dataTables_length select {
        min-height: 34px;
        padding: 6px 22px 6px 8px;
        border: 1px solid #D8C9B9;
        border-radius: 7px;
        background: #FFFEFC;
        color: #49382B;
      }
      .dest-page table.dataTable {
        width: 100% !important;
        border-collapse: separate !important;
        border-spacing: 0;
      }
      .dest-page table.dataTable thead th {
        background: #F3EAE0 !important;
        color: #594737 !important;
        font-size: 12px;
        font-weight: 700;
        padding: 13px 12px !important;
        border-bottom: 1px solid #E2D5C8 !important;
        white-space: nowrap;
      }
      .dest-page table.dataTable tbody td {
        color: #49382B;
        font-size: 12px;
        padding: 11px 12px !important;
        border-bottom: 1px solid #EFE7DF !important;
        vertical-align: middle;
        line-height: 1.45;
      }
      .dest-page table.dataTable.stripe tbody tr.odd td { background: #FFFEFC !important; }
      .dest-page table.dataTable.stripe tbody tr.even td { background: #FAF6F1 !important; }
      .dest-page table.dataTable tbody tr:hover td { background: #F1E7DC !important; }
      .dest-page .dataTables_info {
        color: #897969 !important;
        font-size: 12px;
        padding-top: 8px !important;
      }
      .dest-page .dataTables_paginate { padding-top: 2px !important; }
      .dest-page .dataTables_wrapper .dataTables_paginate .paginate_button {
        min-width: 24px;
        padding: 5px 9px !important;
        margin-left: 2px;
        border: 1px solid #E3D6C9 !important;
        border-radius: 6px !important;
        background: #FFFEFC !important;
        color: #705640 !important;
        font-size: 12px;
      }
      .dest-page .dataTables_wrapper .dataTables_paginate .paginate_button.current {
        background: #806348 !important;
        border-color: #806348 !important;
        color: #FFFFFF !important;
      }
      .dest-page .dataTables_wrapper .dataTables_paginate .paginate_button:hover {
        background: #F0E5D9 !important;
        border-color: #D8C9B9 !important;
        color: #49382B !important;
      }
      .dest-page .dataTables_wrapper .dataTables_paginate .paginate_button.disabled {
        opacity: .55;
      }
      .dest-page .shiny-plot-output { max-width: 100%; }

      @media (max-width: 767px) {
        .dest-page .dest-panel { padding: 15px; }
        .dest-page .dest-title { font-size: 22px; }
        .dest-page .stat-value { font-size: 21px; }
        .dest-page .dest-stats-row > div { width: 100%; }
        .dest-page .dataTables_filter { margin-left: 0; }
        .dest-page .dataTables_filter input { width: 165px; }
      }
    ")),

    shiny::div(
      class = "dest-page",

      shiny::div(
        class = "dest-header",
        shiny::div(class = "dest-eyebrow", "PARIWISATA KABUPATEN SLEMAN"),
        shiny::h2(class = "dest-title", "Analisis Destinasi"),
        shiny::p(
          class = "dest-subtitle",
          "Bandingkan performa kunjungan destinasi dan telusuri pola kunjungan berdasarkan data yang tersedia."
        )
      ),

      shiny::div(
        class = "dest-filter",
        shiny::h4(class = "dest-section-title", "Filter Data"),
        shiny::p(class = "dest-section-desc", "Saring destinasi berdasarkan kategori wisata dan wilayah."),
        shiny::fluidRow(
          shiny::column(
            6,
            shiny::selectInput(ns("category_filter"), "Kategori Wisata", choices = "Semua", width = "100%")
          ),
          shiny::column(
            6,
            shiny::selectInput(ns("area_filter"), "Kapanewon", choices = "Semua", width = "100%")
          )
        )
      ),

      shiny::fluidRow(
        shiny::column(
          7,
          shiny::div(
            class = "dest-panel",
            shiny::h4(class = "dest-section-title", "10 Destinasi dengan Kunjungan Tertinggi"),
            shiny::p(class = "dest-section-desc", "Label batang menampilkan total kunjungan dan kontribusinya pada filter aktif."),
            shiny::plotOutput(ns("top_plot"), height = "390px")
          )
        ),
        shiny::column(
          5,
          shiny::div(
            class = "dest-panel",
            shiny::h4(class = "dest-section-title", "Kunjungan Terendah"),
            shiny::p(class = "dest-section-desc", "Ringkasan destinasi dengan total kunjungan paling rendah."),
            shiny::uiOutput(ns("lowest_destination"))
          )
        )
      ),

      shiny::div(
        class = "dest-panel",
        shiny::h4(class = "dest-section-title", "Daftar Seluruh Destinasi"),
        shiny::p(class = "dest-section-desc", "Klik satu baris untuk membuka detail destinasi."),
        shiny::div(class = "dest-overview", shiny::textOutput(ns("overview"))),
        DT::DTOutput(ns("destination_table"))
      ),

      shiny::div(
        class = "dest-panel",
        shiny::h4(class = "dest-section-title", "Detail dan Perkembangan Destinasi"),
        shiny::p(class = "dest-section-desc", "Pilih satu destinasi untuk melihat statistik, tren bulanan, dan komposisi wisatawan."),
        shiny::div(
          style = "max-width:650px; width:100%;",
          shiny::selectInput(ns("destination_detail"), "Pilih Destinasi", choices = character(0), width = "100%")
        ),

        shiny::div(
          style = "margin-top:22px;",
          shiny::h5("Ringkasan Statistik"),
          shiny::uiOutput(ns("detail_stats"))
        ),

        shiny::div(class = "dest-divider"),
        shiny::h5("Tren Kunjungan Bulanan"),
        shiny::p(class = "dest-section-desc", "Perkembangan jumlah kunjungan dari Januari hingga Desember."),
        shiny::plotOutput(ns("detail_plot"), height = "310px"),

        shiny::div(class = "dest-divider"),
        shiny::h5("Perbandingan Kunjungan WNI dan WNA"),
        shiny::p(class = "dest-section-desc", "Perbandingan jumlah kunjungan wisatawan domestik dan mancanegara tiap bulan."),
        shiny::plotOutput(ns("detail_origin_plot"), height = "320px"),
        shiny::div(class = "dest-note", shiny::textOutput(ns("origin_summary"))),

        shiny::div(class = "dest-divider"),
        shiny::h5("Perkembangan Antar Tahun"),
        shiny::p(class = "dest-section-desc", "Perbandingan tahunan untuk destinasi yang sama."),
        shiny::uiOutput(ns("annual_display")),
        shiny::div(style = "margin-top: 18px;", DT::DTOutput(ns("annual_table"))),

        shiny::div(class = "dest-divider"),
        shiny::h5("Rincian Kunjungan Bulanan"),
        DT::DTOutput(ns("detail_table")),

        shiny::div(class = "dest-note", shiny::textOutput(ns("detail_note")))
      ),

      shiny::div(
        class = "dest-panel",
        shiny::h4(class = "dest-section-title", "Catatan Kualitas dan Cakupan Data"),
        shiny::p(class = "dest-section-desc", "Ringkasan kelengkapan data yang digunakan."),
        shiny::div(class = "dest-note", shiny::textOutput(ns("quality_note")))
      )
    )
  )
}
