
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
  
  language = list(
    paginate = list(
      previous = "‹",
      'next' = "›"
    )
  )
)