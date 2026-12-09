# Konfigurasi utama aplikasi

APP_TITLE <- "Analisis Pariwisata"

APP_SUBTITLE <- "Analisis statistik data kunjungan wisatawan"

SOURCE_DESCRIPTION <- "Sumber: dataset yang diunggah pengguna."


MONTHS_ID <- c(
  "Jan", "Feb", "Mar", "Apr",
  "Mei", "Jun", "Jul", "Agu",
  "Sep", "Okt", "Nov", "Des"
)


MONTH_LABELS <- c(
  Jan = "Januari",
  Feb = "Februari",
  Mar = "Maret",
  Apr = "April",
  Mei = "Mei",
  Jun = "Juni",
  Jul = "Juli",
  Agu = "Agustus",
  Sep = "September",
  Okt = "Oktober",
  Nov = "November",
  Des = "Desember"
)


# Kategori III mengikuti label pada dokumen kebutuhan.
# Jika judul kategori pada Excel berbeda,
# data_loader mempertahankan label sumber.

CATEGORY_DEFAULTS <- c(
  "I" = "Wisata Alam",
  "II" = "Wisata Budaya",
  "III" = "Wisata Kota dan Desa"
)


# Pengecualian dari aturan awal repository

EXCLUDED_SUBCATEGORY_PATTERN <- "event|mice|olahraga|mall"


# Alias destinasi

DESTINATION_ALIASES <- c()

# ============================================================
# KONFIGURASI PAGINATION GLOBAL
# ============================================================

PAGINATION_DEFAULT <- list(
  pageLength = 10,
  lengthChange = FALSE,
  paging = TRUE,
  pagingType = "simple_numbers",
  info = TRUE,
  
  # Tabel dibungkus kotak geser (lihat www/js/tabel.js) supaya header dan
  # isi bergeser bersama, sedangkan info dan pagination tetap diam.
  initComplete = DT::JS(
    "function() {",
    "  if (window.kjBungkusTabel) window.kjBungkusTabel(this.api().table().node());",
    "}"
  ),
  
  language = list(
    thousands = ".",
    decimal = ",",
    info = "Menampilkan _START_ sampai _END_ dari _TOTAL_ data",
    infoEmpty = "Tidak ada data",
    infoFiltered = "(difilter dari _MAX_ data)",
    emptyTable = "Belum ada data",
    zeroRecords = "Tidak ada data yang cocok",
    paginate = list(
      previous = "‹",
      'next' = "›"
    )
  )
)