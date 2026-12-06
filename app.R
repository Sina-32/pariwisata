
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
  
  bg = "#FAF8F5",
  fg = "#352820"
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
    
    shiny::tags$title(APP_TITLE)
  ),
  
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
            shiny::strong("Pariwisata"),
            shiny::span("Analytics")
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
        )
      ),
      
      # ======================================================
      # KONTEN UTAMA
      # ======================================================
      
      shiny::div(
        
        class = "konten-utama",
        
        shiny::div(
          
          class = "app-shell",
          
          
          # Breadcrumb
          shiny::div(
            class = "page-navigation",
            shiny::textOutput("active_breadcrumb")
          ),
          
          
          # --------------------------------------------------
          # UPLOAD DATA DAN FILTER TAHUN
          # --------------------------------------------------
          
          shiny::div(
            
            class = "global-toolbar",
            
            # Upload hanya tampil pada Dashboard
            shiny::conditionalPanel(
              
              condition = paste(
                "input.main_navigation === 'dashboard'",
                "|| !input.main_navigation"
              ),
              
              shiny::div(
                
                class = "upload-filter",
                
                shiny::fileInput(
                  "file_data",
                  
                  "Data kunjungan (.xlsx)",
                  
                  multiple = TRUE,
                  
                  accept = c(".xlsx", ".xls"),
                  
                  buttonLabel = "Pilih file",
                  
                  placeholder = "Belum ada file",
                  
                  width = "300px"
                )
              )
            ),
            
            
            # Filter tahun berlaku untuk semua halaman
            shiny::div(
              
              class = "year-filter",
              
              shiny::selectInput(
                
                "tahun_global",
                
                "Tahun analisis",
                
                choices = "Tidak tersedia",
                
                selected = "Tidak tersedia",
                
                width = "180px"
              )
            ),
            
            
            # Keterangan upload hanya pada Dashboard
            shiny::conditionalPanel(
              
              condition = paste(
                "input.main_navigation === 'dashboard'",
                "|| !input.main_navigation"
              ),
              
              shiny::div(
                
                class = "toolbar-caption",
                
                paste(
                  "Unggah satu file Excel untuk setiap tahun.",
                  "Pilihan tahun digunakan bersama",
                  "pada seluruh halaman analisis."
                )
              )
            )
          ),
          
          # --------------------------------------------------
          # STATUS DATA
          # --------------------------------------------------
          
          shiny::conditionalPanel(
            
            condition = paste(
              "input.main_navigation === 'dashboard'",
              "|| !input.main_navigation"
            ),
            
            shiny::uiOutput("data_status")
          ),
          
          # --------------------------------------------------
          # TAMPILAN SEBELUM ADA DATA
          # --------------------------------------------------
          
          shiny::conditionalPanel(
            
            condition = "!output.data_ready",
            
            shiny::div(
              
              class = "empty-state",
              
              shiny::h3(
                "Unggah data untuk memulai"
              ),
              
              shiny::p(
                paste(
                  "Pilih file Excel kunjungan wisatawan",
                  "melalui Dashboard.",
                  "Beberapa file bisa dipilih sekaligus",
                  "untuk membandingkan beberapa tahun."
                )
              ),
              
              shiny::tags$ul(
                
                shiny::tags$li(
                  'Format file: Excel (.xlsx atau .xls) dengan sheet bernama "Rekap".'
                ),
                
                shiny::tags$li(
                  "Nama file harus memuat tahun, misalnya Kunjungan_2025.xlsx."
                ),
                
                shiny::tags$li(
                  "Satu file untuk setiap tahun."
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
              
              shiny::div(
                
                class = "empty-state",
                
                shiny::h3("Peluang Pengembangan"),
                
                shiny::p(
                  "Menu ini sedang dikerjakan oleh Anggota 3."
                )
              )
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


# ============================================================
# 3. SERVER
# ============================================================

server <- function(input, output, session) {
  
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
    "peluang"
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
      
      peluang = "Peluang Pengembangan"
    )
  })
  
  
  # ----------------------------------------------------------
  # STATE DATA
  # ----------------------------------------------------------
  
  app_data <- shiny::reactiveVal(NULL)
  app_info <- shiny::reactiveVal(NULL)
  upload_error <- shiny::reactiveVal(NULL)
  
  
  # ----------------------------------------------------------
  # PROSES UNGGAH FILE
  # ----------------------------------------------------------
  
  shiny::observeEvent(input$file_data, {
    
    berkas <- input$file_data
    
    hasil <- tryCatch(
      
      shiny::withProgress(
        message = "Membaca file Excel...",
        value = 0.5,
        baca_unggahan(
          berkas$datapath,
          berkas$name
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
    
    app_data(hasil$data)
    
    app_info(list(
      files = hasil$dimuat,
      peringatan = hasil$peringatan
    ))
    
    tahun <- sort(unique(hasil$data$tahun))
    
    shiny::updateSelectInput(
      session,
      "tahun_global",
      choices = as.character(tahun),
      selected = as.character(max(tahun))
    )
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
  # DATA STATUS INFORMATION
  # ----------------------------------------------------------
  
  output$data_status <- shiny::renderUI({
    
    pesan_error <- NULL
    pesan_sukses <- NULL
    
    if (!is.null(upload_error())) {
      
      pesan_error <- shiny::div(
        
        class = "notice notice-danger",
        
        shiny::strong(
          
          if (is.null(app_data())) {
            "File belum dapat dimuat."
          } else {
            "Sebagian file tidak dapat dimuat."
          }
        ),
        
        shiny::tags$ul(
          lapply(
            upload_error(),
            shiny::tags$li
          )
        )
      )
    }
    
    d <- app_data()
    
    if (!is.null(d)) {
      
      q <- quality_summary(d)
      info <- app_info()
      
      pesan_sukses <- shiny::div(
        
        class = "notice notice-success",
        
        shiny::p(
          paste0(
            "Data berhasil dimuat: ",
            fmt_number(length(unique(d$tahun))),
            " tahun, ",
            fmt_number(q$rows),
            " baris pengamatan bulanan."
          )
        ),
        
        shiny::p(
          class = "notice-detail",
          paste(
            "File:",
            paste(info$files, collapse = ", ")
          )
        ),
        
        if (length(info$peringatan) > 0) {
          
          shiny::tags$details(
            
            shiny::tags$summary(
              paste0(
                length(info$peringatan),
                " catatan saat membaca file"
              )
            ),
            
            shiny::tags$ul(
              lapply(
                info$peringatan,
                shiny::tags$li
              )
            )
          )
        }
      )
    }
    
    shiny::tagList(
      pesan_error,
      pesan_sukses
    )
  })
  
  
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
}


# ============================================================
# 4. RUN APPLICATION
# ============================================================

shiny::shinyApp(
  ui = ui,
  server = server
)
