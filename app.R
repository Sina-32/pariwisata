# ============================================================
# ANALISIS PARIWISATA
# Aplikasi Analisis Statistik Pariwisata
# Theme: Modern Heritage - Brown & White
# ============================================================

source("global.R")

options(shiny.maxRequestSize = 30 * 1024^2)

# ============================================================
# 1. APPLICATION THEME
# ============================================================

app_theme <- bslib::bs_theme(
  version = 5,
  bootswatch = "flatly",
  
  primary = WARNA$primary,
  secondary = WARNA$secondary,
  success = WARNA$success,
  
  bg = "#FFFFFF",
  fg = "#2B1A10"
)


# ============================================================
# 2. USER INTERFACE
# ============================================================

# Komponen item menu sidebar
menu_item <- function(label, kode, ikon) {
  
  shiny::actionButton(
    inputId = paste0("nav_", kode),
    label = label,
    icon = shiny::icon(ikon),
    class = "menu-item"
  )
}

# Satu baris pesan file gagal: nama file ditebalkan, alasan di kurung.
baris_gagal <- function(x) {
  
  cocok <- regmatches(
    x,
    regexec(
      "^(.+?\\.(?:xlsx|xls|csv)):\\s*(.*)$",
      x,
      ignore.case = TRUE,
      perl = TRUE
    )
  )[[1]]
  
  if (length(cocok) == 3) {
    shiny::div(
      shiny::tags$code(cocok[2]),
      paste0(" (", cocok[3], ")")
    )
  } else {
    shiny::div(x)
  }
}

ui <- shiny::fluidPage(
  
  theme = app_theme,
  
  shiny::tags$head(
    
    shiny::tags$meta(
      name = "viewport",
      content = "width=device-width, initial-scale=1"
    ),
    
    shiny::tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = "css/style.css"
    ),
    
    shiny::tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = "css/sidebar.css"
    ),
    
    shiny::tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = "css/kunjungan.css"
    ),
    
    shiny::tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = "css/dashboard.css"
    ),
    
    shiny::tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = "css/upload.css"
    ),
    
    shiny::tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = "css/landing.css"
    ),
    
    shiny::tags$script(
      src = "js/upload.js",
      defer = NA
    ),
    
    shiny::tags$title(APP_TITLE)
  ),
  
  # Halaman landing
  shiny::conditionalPanel(
    condition = "!output.masuk_aplikasi",
    
    shiny::div(
      class = "landing-page-scroll",
      landing_ui()
    )
  ),
  
  # Halaman analisis
  shiny::conditionalPanel(
    condition = "output.masuk_aplikasi",
    
    shiny::div(
      
      class = "layout-app",
      
      bslib::layout_sidebar(
      
      fillable = FALSE,
      
      # ======================================================
      # SIDEBAR
      # ======================================================
      
      sidebar = bslib::sidebar(
        
        id = "sidebar_utama",
        width = 250,
        open = "desktop",
        
        # Identitas aplikasi
        shiny::div(
          class = "sidebar-brand",
          
          shiny::div(
            class = "brand-mark",
            shiny::icon("chart-line")
          ),
          
          shiny::div(
            shiny::strong("Nusa Wisata"),
            shiny::span("Analitik Pariwisata Nusantara")
          )
        ),
        
        shiny::div(
          class = "menu-label",
          "MENU UTAMA"
        ),
        
        # Dashboard
        menu_item(
          "Dashboard",
          "dashboard",
          "th-large"
        ),
        
        # Analisis Kunjungan
        shiny::tags$details(
          
          class = "menu-grup-container",
          id = "grup-kunjungan",
          open = "open",
          
          shiny::tags$summary(
            class = "menu-grup",
            
            shiny::icon("chart-bar"),
            
            shiny::span("Analisis Kunjungan"),
            
            shiny::icon(
              "chevron-down",
              class = "panah"
            )
          ),
          
          shiny::div(
            class = "submenu",
            
            menu_item(
              "Tren Kunjungan",
              "tren",
              "chart-line"
            ),
            
            menu_item(
              "Profil Wisatawan",
              "profil",
              "users"
            ),
            
            menu_item(
              "Kategori Wisata",
              "kategori",
              "layer-group"
            ),
            
            menu_item(
              "Analisis Wilayah",
              "wilayah",
              "map-marker-alt"
            )
          )
        ),
        
        # Analisis Destinasi
        menu_item(
          "Analisis Destinasi",
          "destinasi",
          "map"
        ),
        
        # Peluang Pengembangan
        menu_item(
          "Peluang Pengembangan",
          "peluang",
          "lightbulb"
        ),
        
        # Informasi aplikasi
        shiny::div(
          class = "menu-label",
          "INFORMASI"
        ),
        
        # Tentang
        menu_item(
          "Tentang",
          "tentang",
          "circle-info"
        ),
        
        menu_item(
          "Kembali ke Beranda",
          "beranda",
          "home"
        )
      ),
      
      # ======================================================
      # KONTEN UTAMA
      # ======================================================
      
      shiny::div(
        
        class = "konten-utama",
        
        shiny::div(
          
          class = "app-shell",
          
          
          # --------------------------------------------------
          # KEPALA HALAMAN: breadcrumb di kiri, filter tahun di kanan
          # (filter tahun berlaku selain Dashboard dan Peluang)
          # --------------------------------------------------
          
          shiny::conditionalPanel(
            
            condition = "input.main_navigation && input.main_navigation !== 'dashboard'",
            
            shiny::div(
              
              class = "page-header",
            
            # Kiri: judul (Dashboard) atau breadcrumb (menu lain)
            shiny::div(
              
              class = "page-header-teks",
              
              shiny::conditionalPanel(
                condition = paste(
                  "input.main_navigation",
                  "&& input.main_navigation !== 'dashboard'"
                ),
                shiny::div(
                  class = "page-navigation",
                  shiny::textOutput("active_breadcrumb")
                )
              )
            ),
            
            # Dashboard memiliki filter tahun sendiri; Peluang memakai seluruh tahun.
            shiny::div(
              class = "year-filter-wrap",
              shiny::conditionalPanel(
                condition = paste(
                  "input.main_navigation",
                  "&& input.main_navigation !== 'dashboard'",
                  "&& input.main_navigation !== 'peluang'"
                ),
                shiny::div(
                  
                  class = "year-filter",
                  
                  # Terkunci (disabled) sampai ada data yang diunggah
                  htmltools::tagQuery(
                    shiny::selectInput(
                      "tahun_global",
                      "Tahun analisis",
                      choices = "Tidak tersedia",
                      selected = "Tidak tersedia",
                      selectize = FALSE,
                      width = "auto"
                    )
                  )$find("select")$addAttrs(disabled = NA)$allTags()
                )
              )
            )
            )
          ),
          
          
          # --------------------------------------------------
          # HALAMAN LAIN SEBELUM ADA DATA
          # --------------------------------------------------
          
          shiny::conditionalPanel(
            
            condition = paste(
              "!output.data_ready",
              "&& input.main_navigation",
              "&& input.main_navigation !== 'dashboard'",
              "&& input.main_navigation !== 'tentang'"
            ),
            
            shiny::div(
              
              class = "empty-state",
              
              shiny::h3("Data belum tersedia"),
              
              shiny::p(
                paste(
                  "Unggah file Excel atau CSV melalui menu Dashboard",
                  "terlebih dahulu untuk melihat analisis pada halaman ini."
                )
              )
            )
          ),
          
          
          # --------------------------------------------------
          # HALAMAN APLIKASI
          # --------------------------------------------------
          
          shiny::tabsetPanel(
            
            id = "main_navigation",
            
            type = "hidden",
            
            selected = "dashboard",
            
            shiny::tabPanelBody(
              "dashboard",
              dashboard_ui("dashboard")
            ),
            
            shiny::tabPanelBody(
              "tren",
              tren_ui("tren")
            ),
            
            shiny::tabPanelBody(
              "profil",
              profil_wisatawan_ui("profil_wisatawan")
            ),
            
            shiny::tabPanelBody(
              "kategori",
              kategori_wisata_ui("kategori_wisata")
            ),
            
            shiny::tabPanelBody(
              "wilayah",
              wilayah_ui("wilayah")
            ),
            
            shiny::tabPanelBody(
              "destinasi",
              destinasi_ui("destinasi")
            ),
            
            shiny::tabPanelBody(
              "peluang",
              peluang_ui("peluang")
            ),
            
            shiny::tabPanelBody(
              "tentang",
              tentang_ui("tentang")
            )
          ),
          
          
          # --------------------------------------------------
          # FOOTER
          # --------------------------------------------------
          
          shiny::div(
            
            class = "app-footer",
            
            paste(
              "Analisis Pariwisata ·",
              "Aplikasi analisis statistik kunjungan wisatawan ·",
              "Data bersumber dari file yang diunggah pengguna"
            )
          )
        )
      )
    )
    )
  )
)


# ============================================================
# 3. SERVER
# ============================================================

server <- function(input, output, session) {

  # ----------------------------------------------------------
  # NAVIGASI LANDING PAGE
  # ----------------------------------------------------------
  
  masuk_aplikasi <- shiny::reactiveVal(FALSE)
  
  output$masuk_aplikasi <- shiny::reactive(
    masuk_aplikasi()
  )
  
  shiny::outputOptions(
    output,
    "masuk_aplikasi",
    suspendWhenHidden = FALSE
  )
  
  # Tombol menuju Dashboard
  tombol_landing <- c(
    "landing_dashboard",
    "landing_explore",
    "landing_bottom"
  )
  
  lapply(tombol_landing, function(id) {
    
    shiny::observeEvent(
      input[[id]],
      {
        shiny::updateTabsetPanel(
          session,
          "main_navigation",
          selected = "dashboard"
        )
        
        masuk_aplikasi(TRUE)
      },
      ignoreInit = TRUE
    )
  })
  
  # Kembali ke landing page
  shiny::observeEvent(
    input$nav_beranda,
    {
      masuk_aplikasi(FALSE)
    },
    ignoreInit = TRUE
  )
  
  # ----------------------------------------------------------
  # NAVIGASI SIDEBAR
  # ----------------------------------------------------------
  
  daftar_menu <- c(
    "dashboard",
    "tren",
    "profil",
    "kategori",
    "wilayah",
    "destinasi",
    "peluang",
    "tentang"
  )
  
  lapply(daftar_menu, function(menu) {
    
    shiny::observeEvent(
      input[[paste0("nav_", menu)]],
      {
        shiny::updateTabsetPanel(
          session,
          "main_navigation",
          selected = menu
        )
      },
      ignoreInit = TRUE
    )
  })
  
  # Breadcrumb halaman
  output$active_breadcrumb <- shiny::renderText({
    
    shiny::req(input$main_navigation)
    
    switch(
      
      input$main_navigation,
      
      dashboard = "Dashboard",
      
      tren = "Analisis Kunjungan / Tren Kunjungan",
      
      profil = "Analisis Kunjungan / Profil Wisatawan",
      
      kategori = "Analisis Kunjungan / Kategori Wisata",
      
      wilayah = "Analisis Kunjungan / Analisis Wilayah",
      
      destinasi = "Analisis Destinasi",
      
      peluang = "Peluang Pengembangan",
      
      tentang = "Tentang"
    )
  })
  
  
  # ----------------------------------------------------------
  # STATE DATA
  # ----------------------------------------------------------
  
  app_data <- shiny::reactiveVal(NULL)
  app_info <- shiny::reactiveVal(NULL)
  upload_error <- shiny::reactiveVal(NULL)
  
  # Daftar file yang sedang aktif. Setiap elemen:
  # list(nama = , tahun = , sumber = )
  daftar_berkas <- shiny::reactiveVal(list())
  
  
  # ----------------------------------------------------------
  # FILTER TAHUN: header (menu lain) dan bar filter Dashboard
  # Keduanya selalu sama; mengubah salah satu mengubah yang lain.
  # ----------------------------------------------------------
  
  atur_tahun <- function(pilihan, terpilih) {
    for (id in c("tahun_global", "tahun_dash")) {
      shiny::updateSelectInput(
        session, id,
        choices = pilihan,
        selected = terpilih
      )
    }
  }
  
  shiny::observeEvent(input$tahun_dash, {
    if (!identical(input$tahun_dash, input$tahun_global)) {
      shiny::updateSelectInput(
        session, "tahun_global", selected = input$tahun_dash
      )
    }
  }, ignoreInit = TRUE)
  
  shiny::observeEvent(input$tahun_global, {
    if (!identical(input$tahun_global, input$tahun_dash)) {
      shiny::updateSelectInput(
        session, "tahun_dash", selected = input$tahun_global
      )
    }
  }, ignoreInit = TRUE)
  
  
  # ----------------------------------------------------------
  # PROSES UNGGAH FILE
  # ----------------------------------------------------------
  
  shiny::observeEvent(input$file_data, {
    
    berkas <- input$file_data
    
    hasil <- tryCatch(
      
      shiny::withProgress(
        message = "Membaca file...",
        value = 0.5,
        baca_unggahan(
          berkas$datapath,
          berkas$name,
          data_lama = app_data()
        )
      ),
      
      unggahan_gagal = function(e) {
        upload_error(e$gagal)
        NULL
      },
      
      error = function(e) {
        upload_error(conditionMessage(e))
        NULL
      }
    )
    
    # Kosongkan pilihan file agar file yang sama bisa dipilih lagi
    session$sendCustomMessage("reset_unggah", "file_data")
    
    # Jika gagal, data sebelumnya tetap digunakan
    if (is.null(hasil)) {
      return()
    }
    
    upload_error(
      if (length(hasil$gagal) > 0) {
        hasil$gagal
      } else {
        NULL
      }
    )
    
    # Kategori kosong ("Tidak Dikategorikan") diisi otomatis lewat kata kunci
    # pada nama destinasi; kategori yang sudah ada dari file dipertahankan.
    tersimpan <- muat_aturan()
    
    data_baru <- terapkan_kategori(
      hasil$data,
      aturan = tersimpan$aturan,
      perbaikan = tersimpan$perbaikan
    )
    
    app_data(data_baru)
    
    app_info(list(
      peringatan = hasil$peringatan
    ))
    
    
    # Tahun yang digantikan file baru dikeluarkan dari file lama
    lama <- lapply(daftar_berkas(), function(b) {
      b$tahun <- setdiff(b$tahun, hasil$diganti)
      b
    })
    
    lama <- Filter(function(b) length(b$tahun) > 0, lama)
    
    daftar_berkas(c(lama, hasil$rincian))
    
    tahun <- sort(unique(hasil$data$tahun))
    
    atur_tahun(as.character(tahun), as.character(max(tahun)))
  })
  
  
  # ----------------------------------------------------------
  # PENANDA DATA SIAP
  # ----------------------------------------------------------
  
  output$data_ready <- shiny::reactive(
    !is.null(app_data())
  )
  
  shiny::outputOptions(
    output,
    "data_ready",
    suspendWhenHidden = FALSE
  )
  
  
  # ----------------------------------------------------------
  # KUNCI FILTER TAHUN
  # ----------------------------------------------------------
  
  shiny::observe({
    session$sendCustomMessage("kunci_tahun", is.null(app_data()))
  })
  
  
  # ----------------------------------------------------------
  # SHARED DATA
  # ----------------------------------------------------------
  
  data_shared <- shiny::reactive({
    
    shiny::req(
      !is.null(app_data()),
      nrow(app_data()) > 0
    )
    
    app_data()
  })
  
  
  # ----------------------------------------------------------
  # GLOBAL YEAR FILTER
  # ----------------------------------------------------------
  
  selected_year <- shiny::reactive({
    
    if (
      is.null(input$tahun_global) ||
      input$tahun_global == "Tidak tersedia"
    ) {
      return(NA_integer_)
    }
    
    as.integer(input$tahun_global)
  })
  
  
  # ----------------------------------------------------------
  # HAPUS FILE
  # ----------------------------------------------------------
  
  shiny::observeEvent(input$hapus_berkas, {
    
    nama <- input$hapus_berkas
    berkas <- daftar_berkas()
    
    posisi <- which(vapply(
      berkas,
      function(b) identical(b$nama, nama),
      logical(1)
    ))
    
    if (length(posisi) == 0) {
      return()
    }
    
    dihapus <- berkas[[posisi[1]]]
    daftar_berkas(berkas[-posisi[1]])
    
    d <- app_data()
    
    if (!is.null(d)) {
      d <- d[!d$tahun %in% dihapus$tahun, , drop = FALSE]
    }
    
    # Tidak ada data tersisa: kembali ke keadaan awal
    if (is.null(d) || nrow(d) == 0) {
      
      app_data(NULL)
      app_info(NULL)
      upload_error(NULL)
      
      atur_tahun("Tidak tersedia", "Tidak tersedia")
      
      return()
    }
    
    app_data(d)
    
    tahun <- sort(unique(d$tahun))
    
    pilihan <- selected_year()
    
    if (is.na(pilihan) || !pilihan %in% tahun) {
      pilihan <- max(tahun)
    }
    
    atur_tahun(as.character(tahun), as.character(pilihan))
  }, ignoreInit = TRUE)
  
  
  # ----------------------------------------------------------
  # DAFTAR FILE YANG DIUNGGAH
  # ----------------------------------------------------------
  
  output$panel_berkas <- shiny::renderUI({
    
    d <- app_data()
    berkas <- daftar_berkas()
    
    if (is.null(d) || length(berkas) == 0) {
      return(NULL)
    }
    
    tahun <- sort(unique(d$tahun))
    
    rentang <- if (length(tahun) == 1) {
      as.character(tahun)
    } else {
      paste0(min(tahun), "\u2013", max(tahun))
    }
    
    catatan <- app_info()$peringatan
    
    shiny::div(
      
      class = "dash-file-panel",
      
      shiny::div(
        class = "dash-file-head",
        
        shiny::div(
          class = "dash-file-judul",
          "Upload file"
        )
      ),
      
      shiny::div(
        class = "dash-file-list",
        
        lapply(berkas, function(b) {
          
          shiny::div(
            class = "dash-file-item",
            
            shiny::span(
              class = "dash-file-ikon",
              shiny::icon("file")
            ),
            
            shiny::div(
              class = "dash-file-info",
              shiny::div(class = "dash-file-nama", b$nama),
              shiny::div(
                class = "dash-file-ket",
                paste0("Berhasil dimuat \u00b7 ", b$sumber)
              )
            ),
            
            shiny::tags$button(
              type = "button",
              class = "dash-file-hapus",
              title = "Hapus file",
              `aria-label` = paste("Hapus", b$nama),
              `data-nama` = b$nama,
              shiny::icon("trash-can")
            )
          )
        })
      ),
      
      if (length(catatan) > 0) {
        shiny::div(
          class = "dash-file-foot",
          shiny::tags$details(
            shiny::tags$summary(
              paste0(length(catatan), " catatan saat membaca file")
            ),
            shiny::tags$ul(
              lapply(catatan, shiny::tags$li)
            )
          )
        )
      }
    )
  })
  
  
  # ----------------------------------------------------------
  # PESAN FILE GAGAL DIMUAT
  # ----------------------------------------------------------
  
  output$banner_gagal <- shiny::renderUI({
    
    pesan <- upload_error()
    
    if (is.null(pesan) || length(pesan) == 0) {
      return(NULL)
    }
    
    judul <- if (is.null(app_data())) {
      "File belum dapat dimuat:"
    } else {
      "Sebagian file tidak dapat dimuat:"
    }
    
    shiny::div(
      class = "dash-banner-gagal",
      
      shiny::span(
        class = "dash-banner-ikon",
        shiny::icon("triangle-exclamation")
      ),
      
      shiny::div(
        shiny::strong(judul),
        lapply(pesan, baris_gagal)
      )
    )
  })
  
  
  # ----------------------------------------------------------
  # UNDUH DATA BERSIH
  # ----------------------------------------------------------
  
  output$unduh_data <- shiny::downloadHandler(
    
    filename = function() {
      paste0("data_pariwisata_bersih_", format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    
    content = function(file) {
      readr::write_csv(app_data(), file, na = "")
    }
  )
  
  
  # ----------------------------------------------------------
  # MODULE SERVERS
  # ----------------------------------------------------------
  
  dashboard_server(
    "dashboard",
    data_shared,
    selected_year
  )
  
  tren_server(
    "tren",
    data_shared,
    selected_year
  )
  
  profil_wisatawan_server(
    "profil_wisatawan",
    data_shared,
    selected_year
  )
  
  kategori_wisata_server(
    "kategori_wisata",
    data_shared,
    selected_year
  )
  
  destinasi_server(
    "destinasi",
    data_shared,
    selected_year
  )
  
  wilayah_server(
    "wilayah",
    data_shared,
    selected_year
  )
  
  peluang_server(
    "peluang",
    data_shared,
    selected_year
  )
}

# ============================================================
# 4. RUN APPLICATION
# ============================================================

shiny::shinyApp(
  ui = ui,
  server = server
)