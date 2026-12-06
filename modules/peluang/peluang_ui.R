peluang_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::tags$style(shiny::HTML(".pel-page{color:#403329;font-size:14px}.pel-panel{background:#fffefc;border:1px solid #e7ddd2;border-radius:12px;padding:20px;margin-bottom:18px;min-width:0}.pel-page h4{font-size:16px;font-weight:700;margin:0 0 8px}.pel-caption{font-size:12px;color:#786858;margin:0 0 14px}.pel-grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(175px,1fr));gap:12px;margin:12px 0}.pel-kpi{background:#faf6f1;border:1px solid #e7ddd2;border-radius:9px;padding:14px;min-width:0;overflow-wrap:anywhere}.pel-kpi strong{display:block;font-size:22px;margin-top:6px;color:#49382b}.pel-kpi small{display:block;color:#786858}.pel-page .dataTables_wrapper{font-size:12px}.pel-page table.dataTable td,.pel-page table.dataTable th{padding:9px 10px!important}.pel-page .pagination .page-link,.pel-page .dataTables_paginate .paginate_button{font-size:12px!important;padding:4px 8px!important;min-width:0!important}.pel-page .radio-inline,.pel-page .form-check-inline{margin-right:22px!important}.pel-page .shiny-options-group{display:flex;flex-wrap:wrap;gap:12px}.pel-page .dataTables_paginate .paginate_button a,.pel-page .pagination .page-link{padding:4px 8px!important;font-size:12px!important}.pel-page .nav-tabs{margin-bottom:16px}.pel-note{font-size:12px;color:#786858;background:#f7f1ea;padding:10px 12px;border-radius:8px;margin:10px 0}")),
    shiny::div(class='pel-page',
      shiny::h2('Peluang Pengembangan',style='font-size:26px;font-weight:700;margin:0 0 8px'),
      shiny::p(class='pel-caption','Kajian awal berdasarkan data kunjungan dan pencatatan usulan.'),
      shiny::tabsetPanel(id=ns('tabs'),
        shiny::tabPanel('Analisis Peluang',
          shiny::div(class='pel-panel',
            shiny::radioButtons(ns('group'),'Objek analisis',c('Wilayah'='kapanewon','Kategori wisata'='kategori','Destinasi'='destinasi'),inline=TRUE),
            shiny::uiOutput(ns('overview')),
            shiny::plotOutput(ns('scatter'),height='320px'),
            shiny::p(class='pel-caption','Kontribusi dihitung dari kunjungan destinasi lengkap dalam dataset tahun aktif. Growth memerlukan kelompok destinasi yang sama dan lengkap pada dua tahun berurutan. Pilih baris untuk detail.'),
            DT::DTOutput(ns('opportunities')),
            shiny::uiOutput(ns('group_detail')),
            shiny::div(class='pel-note','Indikasi statistik bukan penilaian kelayakan pembangunan. Jumlah destinasi hanya mencerminkan cakupan dataset.'))),
        shiny::tabPanel('Usulan Pengembangan',
          shiny::div(class='pel-panel',shiny::h4('Tambah Usulan'),
            shiny::textInput(ns('name'),'Nama usulan',width='100%',placeholder='Masukkan nama usulan'),
            shiny::radioButtons(ns('type'),'Jenis usulan',c('Destinasi baru'='baru','Pengembangan destinasi lama'='lama'),inline=TRUE),
            shiny::uiOutput(ns('proposal_fields')),
            shiny::textAreaInput(ns('description'),'Deskripsi',width='100%',rows=3,placeholder='Jelaskan ide pengembangan secara singkat'),
            shiny::actionButton(ns('save'),'Simpan usulan',class='btn-primary')),
          shiny::div(class='pel-panel',shiny::h4('Daftar Usulan'),shiny::p(class='pel-caption','Pilih satu baris untuk membuka detail dan statistik pembanding.'),DT::DTOutput(ns('proposals'))),
          shiny::div(class='pel-panel',shiny::h4('Detail Usulan'),shiny::uiOutput(ns('proposal_detail')),shiny::uiOutput(ns('history_ui')),shiny::plotOutput(ns('history_plot'),height='260px')))
      )
    )
  )
}
