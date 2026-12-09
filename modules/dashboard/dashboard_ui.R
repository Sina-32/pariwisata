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


# Gaya hero banner. Ditaruh di sini agar hero tetap rapi walau
# dashboard.css berubah saat merge. Gambar: www/img/hero-borobudur.jpg
dashboard_hero_css <- "
html body .dash-hero {
  position: relative;
  display: flex;
  align-items: center;
  min-height: 300px;
  margin: 0 0 16px;
  overflow: hidden;
  background: #FFFFFF;
  border: 1px solid #D9C2AF;
  border-radius: 24px;
}
html body .dash-hero .dash-hero-teks {
  position: relative;
  z-index: 1;
  flex: 0 0 50%;
  max-width: 50%;
  padding: 32px 36px;
}
html body .dash-hero .dash-hero-eyebrow {
  display: flex;
  align-items: center;
  gap: 14px;
  margin: 0 0 12px;
  font-size: 13px;
  font-weight: 700;
  letter-spacing: 0.14em;
  text-transform: uppercase;
  color: #5B2C12;
}
html body .dash-hero .dash-hero-eyebrow::after {
  content: '';
  flex: 0 0 64px;
  height: 2px;
  background: #5B2C12;
}
html body .dash-hero .dash-hero-judul {
  margin: 0 0 14px;
  font-family: Georgia, 'Times New Roman', serif;
  font-size: clamp(30px, 3.6vw, 46px);
  font-weight: 700;
  line-height: 1.08;
  color: #5B2C12;
}
html body .dash-hero .dash-hero-deskripsi {
  max-width: 440px;
  margin: 0;
  font-size: 15px;
  line-height: 1.55;
  color: #2B1A10;
}
html body .dash-hero .dash-hero-foto {
  position: absolute;
  top: 0;
  right: 0;
  bottom: 0;
  width: 56%;
  background-image: url('img/hero-borobudur.jpg');
  background-size: cover;
  background-position: center;
  clip-path: polygon(16% 0, 100% 0, 100% 100%, 0 100%);
}
@media (max-width: 800px) {
  html body .dash-hero {
    flex-direction: column;
    align-items: stretch;
    min-height: 0;
  }
  html body .dash-hero .dash-hero-teks {
    flex: none;
    max-width: none;
    padding: 24px 22px 18px;
  }
  html body .dash-hero .dash-hero-foto {
    position: static;
    width: 100%;
    height: 190px;
    clip-path: none;
  }
}
"

# Hero banner dashboard (dipanggil di dashboard_ui, tepat di bawah judul).
# Gambar: www/img/hero-borobudur.jpg (ganti file ini untuk foto lain).
dashboard_hero_ui <- function() {
  shiny::tagList(
    shiny::tags$style(shiny::HTML(dashboard_hero_css)),
    
    shiny::div(
      class = "dash-hero",
      
      shiny::div(
        class = "dash-hero-teks",
        shiny::div(class = "dash-hero-eyebrow", "Pariwisata Analytics"),
        shiny::h2(class = "dash-hero-judul", "Analisis Destinasi Wisata"),
        shiny::p(
          class = "dash-hero-deskripsi",
          paste(
            "Unggah dataset kunjungan wisatawan (Excel atau CSV)",
            "untuk melihat ringkasan, tren, dan perbandingan destinasi di semua menu.",
            "Data akan tampil setelah dataset dimuat."
          )
        )
      ),
      
      shiny::div(
        class = "dash-hero-foto",
        role = "img",
        `aria-label` = "Stupa Candi Borobudur"
      )
    )
  )
}


# Bagian atas Dashboard: hero + area unggah. Dipanggil di app.R, tepat
# sebelum filter_global_ui(), dan hanya tampil di halaman Dashboard.
dashboard_atas_ui <- function() {
  shiny::tagList(
    dashboard_hero_ui(),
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
    
    # Hero + unggah + filter ada di app.R (lihat dashboard_atas_ui()).
    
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