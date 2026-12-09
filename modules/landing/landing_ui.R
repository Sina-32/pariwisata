# ============================================================
# LANDING PAGE - NUSA WISATA
# ============================================================

landing_ui <- function() {
  
  # Komponen kartu fokus analisis
  kartu_fitur <- function(judul, deskripsi, ikon) {
    
    shiny::div(
      class = "landing-feature-card",
      
      shiny::div(
        class = "landing-feature-icon",
        shiny::icon(ikon)
      ),
      
      shiny::h3(judul),
      shiny::p(deskripsi)
    )
  }
  
  # Komponen langkah penggunaan
  langkah <- function(nomor, judul, deskripsi) {
    
    shiny::div(
      class = "landing-step",
      
      shiny::span(
        class = "landing-step-number",
        nomor
      ),
      
      shiny::div(
        shiny::h3(judul),
        shiny::p(deskripsi)
      )
    )
  }
  
  shiny::div(
    class = "landing-page",
    
    # ========================================================
    # 1. NAVBAR
    # ========================================================
    
    shiny::tags$nav(
      class = "landing-navbar",
      
      shiny::div(
        class = "landing-brand",
        
        shiny::div(
          class = "brand-mark",
          shiny::icon("chart-line")
        ),
        
        shiny::div(
          shiny::strong("Nusa Wisata"),
          
          shiny::span(
            "Analitik Pariwisata Nusantara"
          )
        )
      ),
      
      shiny::actionButton(
        "landing_dashboard",
        "Buka Dashboard",
        class = "landing-btn-primary"
      )
    ),
    
    # ========================================================
    # 2. HERO BANNER
    # ========================================================
    
    shiny::tags$section(
      class = "landing-hero",
      
      shiny::div(
        class = "landing-hero-content",
        
        shiny::div(
          class = "landing-eyebrow",
          "ANALITIK PARIWISATA NUSANTARA"
        ),
        
        shiny::h1(
          "Jelajahi pariwisata",
          shiny::tags$br(),
          shiny::span("melalui data.")
        ),
        
        shiny::p(
          paste(
            "Pahami perkembangan kunjungan wisatawan,",
            "kenali karakteristik destinasi,",
            "dan temukan peluang pengembangan",
            "pariwisata melalui analisis statistik."
          )
        ),
        
        shiny::actionButton(
          "landing_explore",
          "Eksplorasi Data",
          class = "landing-btn-light"
        )
      )
    ),
    
    # ========================================================
    # 3. FOKUS ANALISIS
    # ========================================================
    
    shiny::tags$section(
      class = "landing-features",
      
      shiny::div(
        class = "landing-section-label",
        "FOKUS ANALISIS"
      ),
      
      shiny::h2(
        "Satu platform, berbagai perspektif."
      ),
      
      shiny::p(
        class = "landing-section-description",
        paste(
          "Temukan informasi pariwisata melalui",
          "tiga fokus analisis utama."
        )
      ),
      
      shiny::div(
        class = "landing-feature-grid",
        
        kartu_fitur(
          "Analisis Kunjungan",
          paste(
            "Tren kunjungan, profil wisatawan,",
            "kategori wisata, dan distribusi wilayah."
          ),
          "chart-line"
        ),
        
        kartu_fitur(
          "Analisis Destinasi",
          paste(
            "Performa, karakteristik, dan",
            "perbandingan destinasi wisata."
          ),
          "map-marker-alt"
        ),
        
        kartu_fitur(
          "Peluang Pengembangan",
          paste(
            "Identifikasi potensi pengembangan",
            "pariwisata berdasarkan data historis."
          ),
          "lightbulb"
        )
      )
    ),
    
    # ========================================================
    # 4. CARA KERJA
    # ========================================================
    
    shiny::tags$section(
      class = "landing-workflow",
      
      shiny::div(
        class = "landing-workflow-intro",
        
        shiny::div(
          class = "landing-section-label",
          "CARA KERJA"
        ),
        
        shiny::h2(
          "Tiga langkah",
          shiny::tags$br(),
          "untuk memulai."
        ),
        
        shiny::p(
          paste(
            "Analisis data pariwisata dengan mudah",
            "tanpa melakukan perhitungan secara manual."
          )
        )
      ),
      
      shiny::div(
        class = "landing-steps",
        
        langkah(
          "01",
          "Unggah dataset",
          paste(
            "Masukkan file data kunjungan wisatawan",
            "dalam format Excel atau CSV."
          )
        ),
        
        langkah(
          "02",
          "Sesuaikan cakupan analisis",
          paste(
            "Pilih cakupan wilayah, tahun, dan filter",
            "sesuai data dan pilihan yang tersedia."
          )
        ),
        
        langkah(
          "03",
          "Eksplorasi hasil",
          paste(
            "Pelajari grafik, statistik, dan ringkasan",
            "untuk memahami kondisi pariwisata."
          )
        )
      )
    ),
    
    # ========================================================
    # 5. CTA AKHIR
    # ========================================================
    
    shiny::tags$section(
      class = "landing-bottom",
      
      shiny::div(
        shiny::h2(
          "Siap menjelajahi data pariwisata?"
        ),
        
        shiny::p(
          paste(
            "Unggah dataset dan temukan informasi",
            "melalui analisis yang tersedia."
          )
        )
      ),
      
      shiny::actionButton(
        "landing_bottom",
        "Buka Dashboard",
        class = "landing-btn-light"
      )
    ),
    
    # ========================================================
    # 6. FOOTER
    # ========================================================
    
    shiny::tags$footer(
      class = "landing-footer",
      
      shiny::strong("Nusa Wisata"),
      
      shiny::span(
        "Analitik Pariwisata Nusantara"
      )
    )
  )
}