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

# Bar filter global: Kategori Wisata, Tahun, Bulan (+ Wilayah khusus Dashboard).
# Tampil di semua halaman kecuali Tentang.
# - Halaman lain  : Kategori, Tahun, Bulan tampil dalam satu bar ini.
# - Dashboard     : bar ini disembunyikan; filter dipindahkan oleh JS (tempatkan)
#     * Tahun + Wilayah    -> kotak "Filter dataset" di dalam area unggah
#     * Kategori + Bulan   -> bar filter tepat di atas tabel rekapitulasi
# ID input tetap satu (tidak ganda), hanya posisi elemennya yang berpindah.
# pilihan_terkunci() dan FILTER_SEMUA_* didefinisikan di dashboard_ui.R.
filter_global_ui <- function() {
  
  shiny::conditionalPanel(
    
    condition = "input.main_navigation !== 'tentang'",
    
    shiny::div(
      
      id = "bar-filter-global",
      class = "dash-filter-bar",
      
      shiny::div(
        id = "f-kategori",
        class = "dash-filter",
        pilihan_terkunci(
          "kategori_global",
          "Kategori Wisata",
          FILTER_SEMUA_KATEGORI
        )
      ),
      
      # Filter dataset GLOBAL: gabungan Wilayah + Tahun dalam satu pilihan,
      # mis. "Semua Wilayah - 2025", "Turi - 2024". Labelnya disembunyikan (CSS).
      shiny::div(
        id = "f-dataset",
        class = "dash-filter",
        title = "Filter dataset: pilih wilayah dan tahun (berlaku untuk semua menu)",
        pilihan_terkunci(
          "dataset_global",
          "Filter dataset (wilayah dan tahun)",
          # Sebelum ada data: tampil "Filter Dataset" (nilai tetap "Tidak tersedia")
          c("Filter Dataset" = "Tidak tersedia")
        )
      ),
      
      shiny::div(
        id = "f-bulan",
        class = "dash-filter",
        pilihan_terkunci(
          "bulan_global",
          "Bulan",
          c(
            stats::setNames(FILTER_SEMUA_BULAN, "Semua Bulan"),
            stats::setNames(MONTHS_ID, unname(MONTH_LABELS[MONTHS_ID]))
          ),
          FILTER_SEMUA_BULAN
        )
      )
    )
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

    shiny::tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = "css/tabel.css"
    ),
    
    shiny::tags$script(
      src = "js/upload.js",
      defer = NA
    ),
    
    shiny::tags$script(
      src = "js/tabel.js",
      defer = NA
    ),
    
    # Kunci / buka keempat filter global (terkunci sampai ada data)
    # dan ciutkan kotak unggah setelah data dimuat
    shiny::tags$script(shiny::HTML("
      Shiny.addCustomMessageHandler('kunci_filter', function(kunci) {
        ['kategori_global', 'dataset_global', 'bulan_global'].forEach(function(id) {
          var el = document.getElementById(id);
          if (el) el.disabled = kunci;
        });
        var kartu = document.querySelector('.dash-upload-card');
        if (kartu) kartu.classList.toggle('ringkas', !kunci);
      });
    ")),
    
    # Pindahkan bar filter global (+ pesan data kosong) ke bawah sub judul
    # halaman aktif. Dashboard: kembali ke posisi asal (sesudah unggah).
    shiny::tags$script(shiny::HTML("
      (function() {
        // Wilayah + Tahun (satu pilihan) = filter dataset GLOBAL: di Dashboard
        // ada di kotak dataset, di halaman lain di bar global.
        // Kategori + Bulan hanya untuk tabel rekapitulasi, selalu di Dashboard.
        function pindahFilter(dash, halaman) {
          var bar = document.getElementById('bar-filter-global');
          var dataset = document.getElementById('slot-filter-header');
          var tabel = document.getElementById('slot-filter-tabel');
          if (!bar || !dataset || !tabel) return;
          
          var f = {};
          ['kategori', 'dataset', 'bulan'].forEach(function(k) {
            f[k] = document.getElementById('f-' + k);
          });
          if (!f.kategori || !f.dataset || !f.bulan) return;
          
          // Kategori + Bulan tidak pernah ikut pindah: tetap di atas tabel Dashboard
          if (f.kategori.parentNode !== tabel) tabel.appendChild(f.kategori);
          if (f.bulan.parentNode !== tabel) tabel.appendChild(f.bulan);
          
          // Dashboard: kepala halaman. Halaman lain: pojok kanan atas judul
          // halaman (elemen pertama di .kj-halaman, di-float lewat CSS).
          var tujuan = dash ? dataset : (halaman || bar);
          if (f.dataset.parentNode !== tujuan) {
            if (!dash && halaman) {
              tujuan.insertBefore(f.dataset, tujuan.firstChild);
            } else {
              tujuan.appendChild(f.dataset);
            }
          }
          // Bar global kini kosong (Kategori + Bulan ada di tabel Dashboard)
          bar.style.display = 'none';
        }
        
        function tempatkan() {
          var slot = document.getElementById('slot-filter');
          var asal = document.getElementById('slot-filter-asal');
          if (!slot || !asal) return;
          
          var pane = document.querySelector(
            '#main_navigation + .tab-content > .tab-pane.active, ' +
            '.tab-content > .tab-pane.active[data-value]'
          );
          var sub = pane ? pane.querySelector('.kj-halaman > .kj-sub') : null;
          var dashboard = pane && pane.getAttribute('data-value') === 'dashboard';
          
          // Peluang Pengembangan tanpa filter dataset: filter dikembalikan ke
          // bar global yang tersembunyi.
          var tanpaFilter = pane && pane.getAttribute('data-value') === 'peluang';
          
          pindahFilter(
            !pane || dashboard,
            (pane && !tanpaFilter) ? pane.querySelector('.kj-halaman') : null
          );
          
          if (sub && !dashboard) {
            if (sub.nextElementSibling !== slot) sub.after(slot);
          } else if (asal.nextElementSibling !== slot) {
            asal.after(slot);
          }
        }
        
        document.addEventListener('DOMContentLoaded', function() {
          tempatkan();
          var isi = document.querySelector('#main_navigation + .tab-content');
          if (isi) {
            new MutationObserver(tempatkan).observe(isi, {
              attributes: true, subtree: true, attributeFilter: ['class']
            });
          }
        });
        $(document).on('shiny:connected shown.bs.tab', tempatkan);
      })();
    ")),
    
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
          # KEPALA HALAMAN: judul Dashboard (halaman lain tanpa judul)
          # --------------------------------------------------
          
          shiny::conditionalPanel(
            
            condition = paste(
              "input.main_navigation === 'dashboard'",
              "|| !input.main_navigation"
            ),
            
            shiny::div(
              
              class = "page-header",
              
              shiny::div(
                class = "page-header-teks",
                  dashboard_banner_ui()
                ),
              
              # Filter dataset (Wilayah + Tahun) dipindahkan ke sini oleh JS
              # (pindahFilter) saat Dashboard aktif: pojok kanan atas kepala halaman.
              shiny::div(
                id = "slot-filter-header",
                class = "page-header-filter"
              )
            )
          ),
          
          
          # --------------------------------------------------
          # DASHBOARD BAGIAN ATAS: Hero + Unggah file
          # (hanya di Dashboard; berada SEBELUM filter agar alurnya:
          #  unggah -> atur filter -> lihat hasil)
          # --------------------------------------------------
          
          shiny::conditionalPanel(
            condition = paste(
              "input.main_navigation === 'dashboard'",
              "|| !input.main_navigation"
            ),
            dashboard_atas_ui()
          ),
          
          
          # --------------------------------------------------
          # FILTER GLOBAL: Kategori Wisata, Tahun, Bulan (+ Wilayah di Dashboard)
          # (berlaku untuk semua halaman kecuali Tentang)
          # --------------------------------------------------
          
          shiny::div(id = "slot-filter-asal"),
          
          # Slot ini dipindahkan oleh JS (tempatkan) ke bawah sub judul
          # halaman aktif; di Dashboard slot tetap di sini (sesudah unggah).
          shiny::div(
            
            id = "slot-filter",
            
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
            
            filter_global_ui()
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
              "Analisis Pariwisata \u00b7",
              "Aplikasi analisis statistik kunjungan wisatawan \u00b7",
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
  # FILTER DATASET GLOBAL (Wilayah + Tahun)
  # ----------------------------------------------------------
  
  # Satu pilihan = Wilayah + Tahun. Nilai "2025|Turi", label "Turi - 2025".
  # Hanya kombinasi yang benar-benar ada di data yang ditampilkan.
  # terpilih = nilai yang dipertahankan (bila masih ada); NULL = Semua Wilayah
  # di tahun terbaru.
  atur_dataset <- function(d, terpilih = NULL) {
    
    if (is.null(d) || nrow(d) == 0) {
      shiny::updateSelectInput(
        session, "dataset_global",
        choices = c("Filter Dataset" = "Tidak tersedia"),
        selected = "Tidak tersedia"
      )
      return(invisible())
    }
    
    tahun <- sort(unique(as.integer(d$tahun[!is.na(d$tahun)])))
    
    k <- unique(data.frame(
      tahun = as.integer(d$tahun),
      wilayah = as.character(d$kapanewon),
      stringsAsFactors = FALSE
    ))
    k <- k[!is.na(k$tahun) & !is.na(k$wilayah) & nzchar(k$wilayah), , drop = FALSE]
    k <- k[order(k$wilayah, k$tahun), , drop = FALSE]
    
    k <- rbind(
      data.frame(
        tahun = tahun,
        wilayah = rep(FILTER_SEMUA_WILAYAH, length(tahun)),
        stringsAsFactors = FALSE
      ),
      k
    )
    
    pilihan <- stats::setNames(
      paste(k$tahun, k$wilayah, sep = "|"),
      paste(k$wilayah, k$tahun, sep = " - ")
    )
    
    if (is.null(terpilih) || !terpilih %in% pilihan) {
      terpilih <- paste(max(tahun), FILTER_SEMUA_WILAYAH, sep = "|")
    }
    
    shiny::updateSelectInput(
      session, "dataset_global",
      choices = pilihan,
      selected = terpilih
    )
  }
  
  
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
    
    # Pilihan dihitung ulang dari seluruh data; kembali ke tahun terbaru
    atur_dataset(data_baru)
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
  # KUNCI FILTER GLOBAL (terkunci sampai ada data)
  # ----------------------------------------------------------
  
  shiny::observe({
    session$sendCustomMessage("kunci_filter", is.null(app_data()))
  })
  
  
  # ----------------------------------------------------------
  # FILTER KATEGORI GLOBAL: pilihan mengikuti data yang diunggah
  # ----------------------------------------------------------
  
  shiny::observe({
    
    d <- app_data()
    
    kat <- if (is.null(d) || nrow(d) == 0) {
      character()
    } else {
      sort(unique(stats::na.omit(as.character(d$kategori))))
    }
    
    pilihan <- c(FILTER_SEMUA_KATEGORI, kat)
    terpilih <- shiny::isolate(input$kategori_global)
    
    if (is.null(terpilih) || !terpilih %in% pilihan) {
      terpilih <- FILTER_SEMUA_KATEGORI
    }
    
    shiny::updateSelectInput(
      session, "kategori_global",
      choices = pilihan,
      selected = terpilih
    )
  })
  
  
  # ----------------------------------------------------------
  # SHARED DATA
  # ----------------------------------------------------------
  
  # Data tanpa filter kategori (untuk halaman yang membandingkan kategori)
  data_semua <- shiny::reactive({
    
    shiny::req(
      !is.null(app_data()),
      nrow(app_data()) > 0
    )
    
    app_data()
  })
  
  # Data setelah filter wilayah global. Tahun disaring di tiap modul lewat
  # selected_year(). Kategori dan Bulan BUKAN filter global: keduanya hanya
  # untuk tabel rekapitulasi di Dashboard.
  data_shared <- shiny::reactive({
    
    d <- data_semua()
    
    wil <- selected_wilayah()
    
    if (!is.null(wil)) {
      d <- d[which(as.character(d$kapanewon) == wil), , drop = FALSE]
    }
    
    d
  })
  
  
  # ----------------------------------------------------------
  # GLOBAL YEAR FILTER
  # ----------------------------------------------------------
  
  # Nilai pilihan "2025|Turi" diurai menjadi tahun dan wilayah
  pilihan_dataset <- shiny::reactive({
    
    v <- input$dataset_global
    
    if (is.null(v) || !grepl("|", v, fixed = TRUE)) {
      return(list(tahun = NA_integer_, wilayah = NULL))
    }
    
    wil <- sub("^[^|]*\\|", "", v)
    
    list(
      tahun = suppressWarnings(as.integer(sub("\\|.*$", "", v))),
      wilayah = if (!nzchar(wil) || wil == FILTER_SEMUA_WILAYAH) NULL else wil
    )
  })
  
  selected_year <- shiny::reactive(pilihan_dataset()$tahun)
  
  
  # ----------------------------------------------------------
  # GLOBAL MONTH FILTER (NULL = semua bulan)
  # ----------------------------------------------------------
  
  selected_month <- shiny::reactive({
    
    b <- input$bulan_global
    
    if (is.null(b) || !b %in% MONTHS_ID) {
      NULL
    } else {
      b
    }
  })
  
  
  # NULL = semua wilayah (dari pilihan dataset gabungan)
  selected_wilayah <- shiny::reactive(pilihan_dataset()$wilayah)
  
  # NULL = semua kategori
  selected_kategori <- shiny::reactive({
    
    k <- input$kategori_global
    
    if (is.null(k) || !nzchar(k) || k == FILTER_SEMUA_KATEGORI) {
      NULL
    } else {
      k
    }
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
      
      atur_dataset(NULL)
      
      return()
    }
    
    app_data(d)
    
    # Pilihan sekarang dipertahankan bila kombinasinya masih ada
    atur_dataset(d, terpilih = input$dataset_global)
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
  
  # Dashboard menerima data penuh dan menerapkan filter sendiri: tahun &
  # wilayah untuk dataset (kartu + tabel), kategori & bulan hanya untuk tabel.
  # Modul lain menerima data_shared (sudah difilter wilayah) + selected_year.
  dashboard_server(
    "dashboard",
    data_semua,
    selected_year,
    selected_month,
    selected_wilayah,
    selected_kategori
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
  
  # Halaman ini tanpa filter dataset di layar, jadi memakai data semua
  # wilayah (pilihan wilayah dari halaman lain tidak menyempitkan analisis diam-diam).
  peluang_server(
    "peluang",
    data_semua,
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