profil_wisatawan_server <- function(id, data, selected_year) {
  shiny::moduleServer(id, function(input, output, session) {
    
    # Data tahun terpilih
    d_tahun <- shiny::reactive(filter_year_data(data(), selected_year()))
    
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
    
    # Dua kartu angka
    output$kartu <- shiny::renderUI({
      r <- ringkasan()
      shiny::div(
        class = "kj-kartu-baris dua",
        kartu_angka(
          "Kunjungan WNI",
          fmt_number(ambil(r, "WNI", "total")),
          paste(
            fmt_percent(ambil(r, "WNI", "persen"), digits = 2),
            "dari total kunjungan"
          ),
          ikon = "users"
        ),
        
        kartu_angka(
          "Kunjungan WNA",
          fmt_number(ambil(r, "WNA", "total")),
          paste(
            fmt_percent(ambil(r, "WNA", "persen"), digits = 2),
            "dari total kunjungan"
          ),
          ikon = "globe"
        )
      )
    })
    
    # Grafik batang WNI vs WNA per bulan
    output$grafik_bulanan <- plotly::renderPlotly({
      d <- d_tahun()
      if (nrow(d) == 0) return(grafik_kosong("Data profil wisatawan belum tersedia"))
      
      per_bulan <- d |>
        dplyr::group_by(.data$bulan_num, .data$asal) |>
        dplyr::summarise(total = safe_sum(.data$jumlah), .groups = "drop")
      
      grafik_batang_asal(per_bulan)
    })
    
    
    # Komposisi wisatawan
    output$komposisi <- shiny::renderUI({
      
      r <- ringkasan()
      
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
            "Komposisi wisatawan belum tersedia."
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
    })
    
    # Catatan singkat kelengkapan data
    output$catatan_data <- shiny::renderText({
      d <- d_tahun()
      paste0(
        "Sel kosong: ", sum(is.na(d$jumlah)),
        " (tidak dihitung sebagai nol). Persentase dihitung dari total WNI dan WNA yang tercatat."
      )
    })
  })
}