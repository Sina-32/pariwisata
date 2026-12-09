# ============================================================
# DASHBOARD - urutan tampilan dari atas ke bawah:
#   1. Hero banner                  -> dashboard_atas_ui()  (dipasang di app.R)
#   2. Area unggah file             -> dashboard_atas_ui()  (dipasang di app.R)
#   3. Filter dataset (Wilayah+Tahun) -> kepala halaman, kanan judul (slot-filter-header di app.R)
#   4. Kartu angka (3 kartu)        -> dashboard_ui()  (ikut Tahun + Wilayah)
#   5. Filter tabel (Kategori+Bulan)  -> dashboard_ui() (slot-filter-tabel)
#   6. Tabel rekapitulasi           -> dashboard_ui() / panel_rekap
# Elemen filter dibuat sekali di filter_global_ui() (app.R), lalu dipindahkan
# oleh JS ke slot di atas saat halaman Dashboard aktif.
# Hero + unggah dipisah dari dashboard_ui() supaya filter bisa berada
# SESUDAH unggah, tetapi tetap satu bar global (ID filter tidak ganda).
# Grafik, insight, dan destinasi unggulan sengaja tidak dipasang.
# ============================================================

# Area unggah. ID sengaja TANPA namespace (file_data, panel_berkas,
# banner_gagal, unduh_data) karena diproses di server utama app.R.
upload_area_ui <- function() {
  shiny::div(
    class = "dash-upload-card",
    
    # fileInput asli Shiny: disembunyikan total oleh upload.css
    shiny::div(
      class = "dash-upload-asli",
      shiny::fileInput(
        "file_data",
        label = NULL,
        multiple = TRUE,
        accept = c(".xlsx", ".xls", ".csv")
      )
    ),
    
    # Satu-satunya yang terlihat: area klik / seret-lepas
    shiny::tags$label(
      class = "dash-upload-zone",
      `for` = "file_data",
      shiny::span(class = "dash-upload-ikon", shiny::icon("cloud-arrow-up")),
      shiny::span(
        class = "dash-upload-isi",
        shiny::span(class = "dash-upload-judul", "Tambah atau perbarui data"),
        shiny::span(
          class = "dash-upload-teks",
          "Seret file Excel atau CSV ke sini, atau klik untuk memilih."
        ),
        shiny::span(
          class = "dash-upload-petunjuk",
          "Satu file untuk setiap tahun. File dengan tahun yang sama ",
          "akan menggantikan data lama."
        )
      ),
      shiny::span(class = "dash-upload-tombol", "Pilih file")
    ),
    
    # Daftar file yang sudah dimuat + tombol unduh
    shiny::uiOutput("panel_berkas"),
    
    # Pesan bila ada file gagal dimuat
    shiny::uiOutput("banner_gagal")
  )
}

# Konstanta dan pembuat pilihan terkunci (tidak bisa diklik sampai ada
# data yang diunggah). JANGAN DIHAPUS: dipakai oleh filter global di app.R.
FILTER_SEMUA_KATEGORI <- "Semua Kategori"
FILTER_SEMUA_BULAN <- "Semua"
FILTER_SEMUA_WILAYAH <- "Semua Wilayah"

pilihan_terkunci <- function(id, label, pilihan, terpilih = pilihan[1]) {
  htmltools::tagQuery(
    shiny::selectInput(
      id, label,
      choices = pilihan, selected = terpilih,
      selectize = FALSE, width = "100%"
    )
  )$find("select")$addAttrs(disabled = NA)$allTags()
}

# Catatan: bar filter Kategori/Tahun/Bulan sekarang bersifat global
# dan dibuat oleh filter_global_ui() di app.R, jadi tidak ada lagi
# filter_dashboard_ui() di file ini.

# Banner halaman Dashboard

dashboard_banner_ui <- function() {
  
  shiny::div(
    class = "dash-banner",
    
    shiny::div(
      class = "dash-banner-content",
      
      shiny::div(
        class = "dash-banner-label",
        "ANALITIK PARIWISATA NUSANTARA"
      ),
      
      shiny::h2(
        class = "dash-banner-title",
        "Dashboard"
      ),
      
      shiny::p(
        class = "dash-banner-description",
        paste(
          "Ringkasan kunjungan wisatawan dan data",
          "yang dipakai seluruh menu."
        )
      )
    )
  )
}

# Bagian atas Dashboard: banner + area unggah.
# Banner ditampilkan melalui kepala halaman di app.R.

dashboard_atas_ui <- function() {
  shiny::tagList(
    upload_area_ui()
  )
}

dashboard_ui <- function(id) {
  ns <- shiny::NS(id)
  
  kartu_kpi <- function(judul, ikon, keluaran) {
    shiny::div(
      class = "dash-kpi",
      shiny::div(
        class = "dash-kpi-head",
        shiny::span(class = "dash-kpi-title", judul),
        shiny::span(class = "dash-kpi-ikon", shiny::icon(ikon))
      ),
      shiny::uiOutput(ns(keluaran))
    )
  }
  
  shiny::tagList(
    
    # Banner + unggah + filter ada di app.R.
    
    # Gaya khusus tabel rekapitulasi
    shiny::tags$style(shiny::HTML("
/* ===== Tabel rekapitulasi: rapi dan bisa digeser ke samping ===== */
html body .dash-rekap table.dataTable thead th,
html body .dash-rekap table.dataTable tbody td {
  white-space: nowrap;
}

html body .dash-rekap table.kj-tabel.dataTable thead th {
  padding: 12px 16px;
  vertical-align: middle;
  line-height: 1.3;
}

html body .dash-rekap table.kj-tabel.dataTable tbody td {
  padding: 12px 16px;
}

/* Lebar minimum tiap kolom, supaya tidak menumpuk */
html body .dash-rekap table.dataTable thead th:nth-child(1),
html body .dash-rekap table.dataTable tbody td:nth-child(1) { min-width: 64px; }
html body .dash-rekap table.dataTable thead th:nth-child(2),
html body .dash-rekap table.dataTable tbody td:nth-child(2) { min-width: 240px; }
html body .dash-rekap table.dataTable thead th:nth-child(3),
html body .dash-rekap table.dataTable tbody td:nth-child(3) { min-width: 130px; }
html body .dash-rekap table.dataTable thead th:nth-child(4),
html body .dash-rekap table.dataTable tbody td:nth-child(4) { min-width: 160px; }
html body .dash-rekap table.dataTable thead th:nth-child(5),
html body .dash-rekap table.dataTable tbody td:nth-child(5) { min-width: 190px; }
html body .dash-rekap table.dataTable thead th:nth-child(6),
html body .dash-rekap table.dataTable tbody td:nth-child(6) { min-width: 190px; }
html body .dash-rekap table.dataTable thead th:nth-child(7),
html body .dash-rekap table.dataTable tbody td:nth-child(7) { min-width: 160px; }

/* Judul kolom satu baris, ikon sortir menempel di samping teks */
html body .dash-rekap table.dataTable thead th div.dt-column-header {
  display: flex;
  align-items: center;
  justify-content: flex-start;
  gap: 8px;
}

html body .dash-rekap table.dataTable thead th.kol-angka div.dt-column-header,
html body .dash-rekap table.dataTable thead th.dt-type-numeric div.dt-column-header {
  flex-direction: row-reverse;
}

html body .dash-rekap table.dataTable thead th.kol-no div.dt-column-header {
  flex-direction: row;
  justify-content: flex-start;
}

html body .dash-rekap table.dataTable thead th .dt-column-title {
  flex: 0 0 auto;
  white-space: nowrap;
}

/* Area geser horizontal */
html body .dash-rekap .dt-scroll-body,
html body .dash-rekap .dataTables_scrollBody {
  border-bottom: 0 !important;
}

html body .dash-rekap .dt-scroll-body::-webkit-scrollbar,
html body .dash-rekap .dataTables_scrollBody::-webkit-scrollbar {
  height: 8px;
}

html body .dash-rekap .dt-scroll-body::-webkit-scrollbar-thumb,
html body .dash-rekap .dataTables_scrollBody::-webkit-scrollbar-thumb {
  background: #D8C9B9;
  border-radius: 8px;
}
")),
    
    # Kartu angka (dihitung dari filter dataset: Tahun + Wilayah)
    shiny::div(
      class = "dash-kpi-row",
      kartu_kpi("Total Kunjungan", "users", "total_visits"),
      kartu_kpi("Jumlah Destinasi", "location-dot", "destination_count"),
      kartu_kpi("Jumlah Wilayah", "map-location-dot", "region_count")
    ),
    
    # Kartu tabel rekapitulasi. Toolbar-nya STATIS (tidak ikut digambar ulang):
    #   [Kategori Wisata] [Bulan] [Cari destinasi ........] [Unduh CSV]  (1 baris)
    # Elemen Kategori + Bulan dipindahkan ke slot-filter-tabel oleh JS di
    # app.R (pindahFilter). Isi tabel / pesan kosong ada di panel_rekap.
    shiny::div(
      class = "dash-panel dash-panel-tabel dash-rekap",
      
      shiny::h4("Rekapitulasi Destinasi"),
      shiny::p(
        class = "dash-panel-desc",
        "Daftar destinasi beserta kunjungan WNI, WNA, dan totalnya."
      ),
      
      shiny::div(
        class = "dash-rekap-toolbar",
        
        shiny::div(
          id = "slot-filter-tabel",
          class = "dash-rekap-filter"
        ),
        
        shiny::div(
          class = "dash-rekap-cari",
          shiny::icon("magnifying-glass"),
          shiny::textInput(
            ns("cari_rekap"),
            label = NULL,
            placeholder = "Cari destinasi..."
          )
        ),
        
        shiny::downloadButton(
          ns("unduh_rekap"),
          "Unduh CSV",
          class = "btn-sm dash-rekap-unduh"
        )
      ),
      
      shiny::uiOutput(ns("panel_rekap"))
    )
  )
}