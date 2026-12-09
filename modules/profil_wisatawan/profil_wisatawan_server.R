profil_wisatawan_server <- function(id, data, selected_year) {
  shiny::moduleServer(id, function(input, output, session) {
    
    # Data tahun terpilih
    d_tahun <- shiny::reactive(filter_year_data(data(), selected_year()))
    
    # Ringkasan kunjungan WNI dan WNA per bulan
    bulanan <- shiny::reactive(
      ringkas_asal_bulanan(d_tahun())
    )
    
    # Total dan persentase per asal wisatawan (fungsi Tahap 1)
    ringkasan <- shiny::reactive({
      d <- d_tahun()
      if (nrow(d) == 0) return(NULL)
      ringkas_kelompok(d, "asal")
    })
    
    # Ambil satu nilai (total/persen) untuk WNI atau WNA
    ambil <- function(r, asal, kolom) {
      if (is.null(r)) return(NA_real_)
      x <- r[[kolom]][r$asal == asal]
      if (length(x) == 0) NA_real_ else x
    }
    
    # Keterangan pertumbuhan tahunan per asal wisatawan
    catatan_pertumbuhan <- function(asal_pilih) {
      
      d <- data() |>
        dplyr::filter(.data$asal == asal_pilih)
      
      p <- hitung_perubahan(
        d,
        "asal",
        selected_year()
      )
      
      x <- ambil(
        p$tabel,
        asal_pilih,
        "perubahan"
      )
      
      if (!is.finite(x)) {
        
        alasan <- if (nzchar(p$catatan)) {
          p$catatan
        } else {
          "Total pembanding nol atau data tidak tersedia."
        }
        
        return(
          paste("Pertumbuhan tidak tersedia.", alasan)
        )
      }
      
      paste(
        fmt_perubahan(x),
        "dibanding tahun sebelumnya.",
        p$catatan
      )
    }
    
    # Empat kartu statistik profil wisatawan
    output$kartu <- shiny::renderUI({
      
      r <- ringkasan()
      
      tertinggi_wni <- destinasi_tertinggi_asal(
        d_tahun(), "WNI"
      )
      
      tertinggi_wna <- destinasi_tertinggi_asal(
        d_tahun(), "WNA"
      )
      
      # Kartu destinasi tertinggi
      kartu_destinasi <- function(t, asal_pilih) {
        
        if (nrow(t) == 0) {
          return(
            kartu_angka(
              paste("Destinasi", asal_pilih, "tertinggi"),
              "Tidak tersedia",
              "Tidak ada destinasi dengan data lengkap 12 bulan.",
              ikon = "map-marker-alt"
            )
          )
        }
        
        nama <- paste(
          paste0(t$destinasi, " (", t$kapanewon, ")"),
          collapse = "; "
        )
        
        kartu_angka(
          paste("Destinasi", asal_pilih, "tertinggi"),
          nama,
          paste(
            fmt_number(t$total[1]),
            "kunjungan", asal_pilih
          ),
          ikon = "map-marker-alt"
        )
      }
      
      shiny::div(
        class = "kj-kartu-baris dua",
        
        kartu_angka(
          "Kunjungan WNI",
          fmt_number(ambil(r, "WNI", "total")),
          
          shiny::tagList(
            paste(
              fmt_percent(
                ambil(r, "WNI", "persen"),
                digits = 2
              ),
              "dari total kunjungan"
            ),
            
            shiny::tags$br(),
            
            catatan_pertumbuhan("WNI")
          ),
          
          ikon = "users"
        ),
        
        kartu_angka(
          "Kunjungan WNA",
          fmt_number(ambil(r, "WNA", "total")),
          
          shiny::tagList(
            paste(
              fmt_percent(
                ambil(r, "WNA", "persen"),
                digits = 2
              ),
              "dari total kunjungan"
            ),
            
            shiny::tags$br(),
            
            catatan_pertumbuhan("WNA")
          ),
          
          ikon = "globe"
        ),
        
        kartu_destinasi(tertinggi_wni, "WNI"),
        
        kartu_destinasi(tertinggi_wna, "WNA")
      )
    })
    
    # Grafik batang WNI vs WNA per bulan
    output$grafik_bulanan <- plotly::renderPlotly({
      b <- bulanan()
      if (all(is.na(b$total))) {
        return(
          grafik_kosong(
            "Data profil wisatawan belum tersedia"
          )
        )
      }
      grafik_batang_asal(b)
    })
    
    # Tampilan komposisi WNI dan WNA
    tampilan_komposisi <- function(r) {
      
      wni <- ambil(r, "WNI", "persen")
      wna <- ambil(r, "WNA", "persen")
      
      if (
        any(!is.finite(c(wni, wna))) ||
        any(c(wni, wna) < 0) ||
        abs(wni + wna - 100) > 0.01
      ) {
        return(
          shiny::p(
            class = "kj-catatan",
            paste(
              "Komposisi tidak tersedia karena",
              "data salah satu kelompok tidak tersedia",
              "atau total kunjungan bernilai nol."
            )
          )
        )
      }
      
      shiny::tagList(
        
        shiny::div(
          class = "kj-komposisi",
          
          shiny::div(
            class = "kj-komposisi-wni",
            style = paste0("width: ", wni, "%;")
          ),
          
          shiny::div(
            class = "kj-komposisi-wna",
            style = paste0("width: ", wna, "%;")
          )
        ),
        
        shiny::div(
          class = "kj-komposisi-label",
          
          shiny::span(
            paste("WNI", fmt_percent(wni, digits = 2))
          ),
          
          shiny::span(
            paste("WNA", fmt_percent(wna, digits = 2))
          )
        )
      )
    }
    
    # Komposisi wisatawan berdasarkan kategori
    output$komposisi_kategori <- shiny::renderUI({
      
      d <- d_tahun()
      
      if (nrow(d) == 0) {
        return(
          shiny::p(
            class = "kj-catatan",
            "Data kategori belum tersedia."
          )
        )
      }
      
      kategori <- sort(
        unique(stats::na.omit(d$kategori))
      )
      
      shiny::tagList(
        
        lapply(kategori, function(k) {
          
          r <- d |>
            dplyr::filter(.data$kategori == k) |>
            ringkas_kelompok("asal")
          
          shiny::div(
            
            shiny::p(
              class = "kj-sub",
              shiny::strong(k)
            ),
            
            tampilan_komposisi(r),
            
            shiny::tags$hr()
          )
        })
      )
    })
    
    # Komposisi wisatawan keseluruhan
    output$komposisi <- shiny::renderUI({
      
      tampilan_komposisi(ringkasan())
      
    })
    
    # Catatan kelengkapan data
    output$catatan_data <- shiny::renderText({
      
      d <- d_tahun()
      
      paste0(
        "Sel kosong: ",
        sum(is.na(d$jumlah)),
        
        " (tidak dihitung sebagai nol). ",
        
        "Persentase dihitung dari total kunjungan ",
        "WNI dan WNA yang tercatat. ",
        
        "Destinasi tertinggi dibandingkan ",
        "berdasarkan data lengkap 12 bulan ",
        "pada masing-masing kelompok wisatawan."
      )
    })
  })
}