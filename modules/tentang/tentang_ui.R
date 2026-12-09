# ============================================================
# TENTANG - TAMPILAN
# Halaman statis: profil dosen pengampu, tim pengembang, ringkasan
# aplikasi, fitur, dan cara penggunaan. Tidak butuh server dan tidak
# memakai data unggahan.
# ============================================================


# ------------------------------------------------------------
# Data profil (ubah di sini bila ada yang perlu ditambah)
# Kolom opsional: foto (path di folder www, mis. "img/nama.jpg"),
# nim, dan kontak. Bila kosong (NULL), kartu memakai inisial nama.
# ------------------------------------------------------------

TENTANG_DOSEN <- list(
  nama = "Dr. Muh. Asriadi AM, S.Pd., M.Pd.",
  peran = "Dosen Pengampu",
  foto = "img/dosen-asriadi.jpeg",
  deskripsi = "Dosen Pengampu Mata Kuliah Probabilitas dan Statistika."
)

TENTANG_TIM <- list(
  list(
    nama = "Louisy Novina Pulu",
    peran = "Tim Pengembang",
    foto = NULL,
    nim = NULL,
    kontak = NULL
  ),
  list(
    nama = "Salsabila Rahma Ramadhania",
    peran = "Tim Pengembang",
    foto = NULL,
    nim = NULL,
    kontak = NULL
  ),
  list(
    nama = "Sina Pijar Sahmura",
    peran = "Tim Pengembang",
    foto = NULL,
    nim = NULL,
    kontak = NULL
  )
)

TENTANG_FITUR <- list(
  list("Dashboard", "th-large", "Ringkasan kunjungan dan tempat mengunggah data."),
  list("Tren Kunjungan", "chart-line", "Pola kunjungan bulanan dan perubahan antar tahun."),
  list("Profil Wisatawan", "users", "Perbandingan wisatawan nusantara dan mancanegara."),
  list("Kategori Wisata", "layer-group", "Kunjungan menurut jenis wisata."),
  list("Analisis Wilayah", "map-marker-alt", "Perbandingan kunjungan antar wilayah."),
  list("Analisis Destinasi", "map", "Peringkat dan perkembangan tiap destinasi."),
  list("Peluang Pengembangan", "lightbulb", "Indikasi peluang dan usulan pengembangan.")
)

TENTANG_LANGKAH <- list(
  list("Unggah data", "Buka menu Dashboard, lalu unggah file Excel atau CSV kunjungan wisatawan."),
  list("Pilih tahun", "Tentukan tahun analisis pada filter di pojok kanan atas."),
  list("Jelajahi analisis", "Buka menu Analisis Kunjungan, Destinasi, dan Peluang Pengembangan."),
  list("Baca indikasi", "Gunakan angka dan grafik sebagai bahan pertimbangan pengembangan.")
)


# ------------------------------------------------------------
# Gaya halaman (dipakai hanya di halaman ini)
# ------------------------------------------------------------

tentang_css <- "
.tt-halaman { display: flex; flex-direction: column; gap: 28px; }
.tt-halaman h3 { margin: 0 0 4px; font-size: 28px; font-weight: 700; color: #3E1E0C; }
.tt-sub { margin: 0; font-size: 14px; color: #5C524B; }

.tt-bagian-judul { margin: 0 0 4px; font-size: 18px; font-weight: 700; color: #3E1E0C; }
.tt-bagian-sub { margin: 0 0 14px; font-size: 13px; color: #5C524B; }

.tt-kartu {
  position: relative;
  overflow: hidden;
  background: #FFFFFF;
  border: 1px solid #D9C2AF;
  border-radius: 14px;
}
.tt-kartu::before {
  content: '';
  position: absolute;
  left: 0; top: 0; bottom: 0;
  width: 4px;
  background: #5B2C12;
}

/* Tentang aplikasi */
.tt-tentang { padding: 20px 24px 20px 28px; }
.tt-tentang p { margin: 0 0 14px; font-size: 14px; line-height: 1.6; color: #2B1A10; max-width: 860px; }
.tt-info { display: flex; flex-wrap: wrap; gap: 8px 10px; }
.tt-chip {
  display: inline-flex; align-items: center; gap: 8px;
  padding: 6px 12px;
  font-size: 12.5px; color: #3E1E0C;
  background: #F6EEE6;
  border-radius: 999px;
}
.tt-chip svg, .tt-chip i { font-size: 12px; color: #5B2C12; }

/* Dosen pengampu */
.tt-dosen { display: flex; align-items: center; gap: 24px; padding: 20px 24px 20px 28px; }
.tt-dosen-foto {
  flex: 0 0 auto;
  width: 168px; height: 168px;
  border-radius: 14px;
  overflow: hidden;
  background: #F6EEE6;
}
.tt-dosen-foto img { width: 100%; height: 100%; object-fit: cover; object-position: center top; display: block; }
.tt-eyebrow {
  display: flex; align-items: center; gap: 12px;
  margin: 0 0 8px;
  font-size: 12px; font-weight: 700; letter-spacing: 0.14em; text-transform: uppercase;
  color: #5B2C12;
}
.tt-eyebrow::after { content: ''; flex: 0 0 40px; height: 2px; background: #5B2C12; }
.tt-dosen-nama { margin: 0 0 6px; font-family: Georgia, 'Times New Roman', serif; font-size: 24px; font-weight: 700; line-height: 1.2; color: #3E1E0C; }
.tt-dosen-desk { margin: 0; font-size: 14px; color: #5C524B; }

/* Tim pengembang */
.tt-tim { display: grid; grid-template-columns: repeat(3, minmax(0, 1fr)); gap: 16px; }
.tt-orang { display: flex; align-items: center; gap: 16px; padding: 18px 18px 18px 22px; }
.tt-avatar {
  flex: 0 0 auto;
  width: 64px; height: 64px;
  display: grid; place-items: center;
  border-radius: 50%;
  background: #5B2C12; color: #FFFFFF;
  font-size: 20px; font-weight: 700; letter-spacing: 0.02em;
  overflow: hidden;
}
.tt-avatar img { width: 100%; height: 100%; object-fit: cover; display: block; }
.tt-orang-teks { min-width: 0; }
.tt-nama { margin: 0 0 2px; font-size: 15px; font-weight: 700; line-height: 1.3; color: #3E1E0C; overflow-wrap: anywhere; }
.tt-peran { margin: 0; font-size: 12.5px; color: #5C524B; }
.tt-meta { margin: 4px 0 0; font-size: 12px; color: #77706B; overflow-wrap: anywhere; }

/* Fitur */
.tt-fitur { display: grid; grid-template-columns: repeat(auto-fill, minmax(230px, 1fr)); gap: 12px; }
.tt-fitur-item { display: flex; align-items: flex-start; gap: 12px; padding: 14px 16px; }
.tt-fitur-item::before,
.tt-langkah-item::before { display: none; }
.tt-ikon {
  flex: 0 0 auto;
  width: 34px; height: 34px;
  display: grid; place-items: center;
  border-radius: 10px;
  background: #F6EEE6; color: #5B2C12; font-size: 14px;
}
.tt-fitur-judul { margin: 0 0 2px; font-size: 13.5px; font-weight: 700; color: #3E1E0C; }
.tt-fitur-desk { margin: 0; font-size: 12.5px; line-height: 1.45; color: #5C524B; }

/* Cara menggunakan */
.tt-langkah { display: grid; grid-template-columns: repeat(4, minmax(0, 1fr)); gap: 12px; }
.tt-langkah-item { padding: 16px 16px 16px 20px; }
.tt-nomor {
  display: grid; place-items: center;
  width: 28px; height: 28px; margin-bottom: 10px;
  border-radius: 50%;
  background: #5B2C12; color: #FFFFFF;
  font-size: 13px; font-weight: 700;
}

@media (max-width: 900px) {
  .tt-tim { grid-template-columns: 1fr; }
  .tt-langkah { grid-template-columns: repeat(2, minmax(0, 1fr)); }
}
@media (max-width: 576px) {
  .tt-dosen { flex-direction: column; align-items: flex-start; }
  .tt-dosen-foto { width: 100%; height: 220px; }
  .tt-langkah { grid-template-columns: 1fr; }
}
"


# ------------------------------------------------------------
# Komponen kecil
# ------------------------------------------------------------

# Inisial dari kata pertama dan terakhir nama ("Sina Pijar Sahmura" -> "SS")
tentang_inisial <- function(nama) {
  kata <- strsplit(trimws(nama), "\\s+")[[1]]
  kata <- kata[nzchar(kata)]
  if (length(kata) == 0L) return("?")
  if (length(kata) == 1L) return(toupper(substr(kata, 1, 1)))
  toupper(paste0(substr(kata[1], 1, 1), substr(kata[length(kata)], 1, 1)))
}

tentang_kartu_orang <- function(p) {

  avatar <- if (!is.null(p$foto) && nzchar(p$foto)) {
    shiny::div(
      class = "tt-avatar",
      shiny::tags$img(src = p$foto, alt = paste("Foto", p$nama))
    )
  } else {
    shiny::div(class = "tt-avatar", tentang_inisial(p$nama))
  }

  shiny::div(
    class = "tt-kartu tt-orang",
    avatar,
    shiny::div(
      class = "tt-orang-teks",
      shiny::p(class = "tt-nama", p$nama),
      shiny::p(class = "tt-peran", p$peran),
      if (!is.null(p$nim) && nzchar(p$nim)) {
        shiny::p(class = "tt-meta", paste("NIM", p$nim))
      },
      if (!is.null(p$kontak) && nzchar(p$kontak)) {
        shiny::p(class = "tt-meta", p$kontak)
      }
    )
  )
}


# ------------------------------------------------------------
# UI
# ------------------------------------------------------------

tentang_ui <- function(id) {

  shiny::div(
    class = "tt-halaman",

    shiny::tags$style(shiny::HTML(tentang_css)),

    # Judul halaman
    shiny::div(
      shiny::h3("Tentang"),
      shiny::p(
        class = "tt-sub",
        "Mengenal aplikasi Analisis Pariwisata dan orang-orang di balik pengembangannya."
      )
    ),

    # ----------------------------------------------------------
    # Dosen pengampu
    # ----------------------------------------------------------
    shiny::div(
      shiny::div(
        class = "tt-kartu tt-dosen",

        shiny::div(
          class = "tt-dosen-foto",
          shiny::tags$img(
            src = TENTANG_DOSEN$foto,
            alt = paste("Foto", TENTANG_DOSEN$nama)
          )
        ),

        shiny::div(
          shiny::p(class = "tt-eyebrow", TENTANG_DOSEN$peran),
          shiny::h4(class = "tt-dosen-nama", TENTANG_DOSEN$nama),
          shiny::p(class = "tt-dosen-desk", TENTANG_DOSEN$deskripsi)
        )
      )
    ),

    # ----------------------------------------------------------
    # Tim pengembang
    # ----------------------------------------------------------
    shiny::div(
      shiny::h4(class = "tt-bagian-judul", "Tim Pengembang"),
      shiny::p(class = "tt-bagian-sub", "Mahasiswa yang mengembangkan aplikasi ini."),
      shiny::div(
        class = "tt-tim",
        lapply(TENTANG_TIM, tentang_kartu_orang)
      )
    ),

    # ----------------------------------------------------------
    # Tentang aplikasi
    # ----------------------------------------------------------
    shiny::div(
      shiny::h4(class = "tt-bagian-judul", "Tentang Aplikasi"),
      shiny::p(class = "tt-bagian-sub", "Gambaran singkat tujuan dan bahan yang dipakai."),
      shiny::div(
        class = "tt-kartu tt-tentang",
        shiny::p(
          paste(
            "Analisis Pariwisata adalah aplikasi analisis statistik data kunjungan",
            "wisatawan. Data diunggah oleh pengguna, lalu aplikasi merangkum tren,",
            "profil wisatawan, kategori, wilayah, dan destinasi, serta menampilkan",
            "indikasi peluang pengembangan sebagai bahan pertimbangan."
          )
        ),
        shiny::div(
          class = "tt-info",
          shiny::span(class = "tt-chip", shiny::icon("file-excel"), "Data: file Excel atau CSV unggahan pengguna"),
          shiny::span(class = "tt-chip", shiny::icon("code"), "Dibangun dengan R Shiny"),
          shiny::span(class = "tt-chip", shiny::icon("chart-bar"), "Grafik interaktif dengan Plotly")
        )
      )
    ),

    # ----------------------------------------------------------
    # Fitur aplikasi
    # ----------------------------------------------------------
    shiny::div(
      shiny::h4(class = "tt-bagian-judul", "Fitur Aplikasi"),
      shiny::p(class = "tt-bagian-sub", "Menu yang tersedia di panel samping."),
      shiny::div(
        class = "tt-fitur",
        lapply(TENTANG_FITUR, function(f) {
          shiny::div(
            class = "tt-kartu tt-fitur-item",
            shiny::span(class = "tt-ikon", shiny::icon(f[[2]])),
            shiny::div(
              shiny::p(class = "tt-fitur-judul", f[[1]]),
              shiny::p(class = "tt-fitur-desk", f[[3]])
            )
          )
        })
      )
    ),

    # ----------------------------------------------------------
    # Cara menggunakan
    # ----------------------------------------------------------
    shiny::div(
      shiny::h4(class = "tt-bagian-judul", "Cara Menggunakan"),
      shiny::p(class = "tt-bagian-sub", "Empat langkah untuk mulai menganalisis."),
      shiny::div(
        class = "tt-langkah",
        lapply(seq_along(TENTANG_LANGKAH), function(i) {
          s <- TENTANG_LANGKAH[[i]]
          shiny::div(
            class = "tt-kartu tt-langkah-item",
            shiny::div(class = "tt-nomor", i),
            shiny::p(class = "tt-fitur-judul", s[[1]]),
            shiny::p(class = "tt-fitur-desk", s[[2]])
          )
        })
      )
    )
  )
}
