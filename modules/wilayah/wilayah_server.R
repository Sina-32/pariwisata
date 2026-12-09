wilayah_server <- function(id, data, selected_year) {
  shiny::moduleServer(id, function(input, output, session) {
    
    # Data tahun terpilih
    d_tahun <- shiny::reactive(
      filter_year_data(data(), selected_year())
    )
    
    # Komposisi kategori wisata per wilayah
    komposisi <- shiny::reactive(
      ringkas_komposisi_wilayah(d_tahun())
    )
    
    # Ringkasan kunjungan per wilayah
    ringkasan <- shiny::reactive({
      
      d <- d_tahun()
      
      if (nrow(d) == 0) return(NULL)
      
      r <- ringkas_kelompok(d, "kapanewon") |>
        dplyr::rename(wilayah = kapanewon)
      
      r$peringkat <- rank(
        -r$total,
        ties.method = "min"
      )
      
      p <- hitung_perubahan(
        data(),
        "kapanewon",
        selected_year()
      )
      
      p$tabel <- p$tabel |>
        dplyr::rename(wilayah = kapanewon)
      
      r$perubahan <- p$tabel$perubahan[
        match(r$wilayah, p$tabel$wilayah)
      ]
      
      list(
        tabel = r,
        catatan = p$catatan
      )
    })
    
    # Empat kartu statistik wilayah
    output$kartu <- shiny::renderUI({
      
      r <- ringkasan()
      
      if (is.null(r) || all(is.na(r$tabel$total))) {
        return(NULL)
      }
      
      t <- r$tabel
      
      tinggi <- which.max(t$total)
      rendah <- which.min(t$total)
      banyak <- which.max(t$n_destinasi)
      sedikit <- which.min(t$n_destinasi)
      
      shiny::div(
        class = "kj-kartu-baris",
        
        kartu_angka(
          "Kunjungan tertinggi",
          t$wilayah[tinggi],
          paste(fmt_number(t$total[tinggi]), "kunjungan")
        ),
        
        kartu_angka(
          "Kunjungan terendah",
          t$wilayah[rendah],
          paste(fmt_number(t$total[rendah]), "kunjungan")
        ),
        
        kartu_angka(
          "Destinasi terbanyak",
          t$wilayah[banyak],
          paste(t$n_destinasi[banyak], "destinasi")
        ),
        
        kartu_angka(
          "Destinasi tersedikit",
          t$wilayah[sedikit],
          paste(t$n_destinasi[sedikit], "destinasi")
        )
      )
    })
    
    # Grafik total kunjungan per wilayah
    output$grafik <- plotly::renderPlotly({
      
      r <- ringkasan()
      
      if (is.null(r)) {
        return(
          grafik_kosong("Data wilayah belum tersedia")
        )
      }
      
      grafik_batang_mendatar(
        r$tabel$wilayah,
        r$tabel$total
      )
    })
    
    # Grafik komposisi kategori wisata per wilayah
    output$grafik_komposisi <- plotly::renderPlotly({
      
      grafik_komposisi_wilayah(
        komposisi()
      )
    })
    
    # Tinggi grafik menyesuaikan jumlah wilayah
    output$komposisi_ui <- shiny::renderUI({
      
      df <- komposisi()
      
      jumlah_wilayah <- dplyr::n_distinct(
        df$wilayah[is.finite(df$persen)]
      )
      
      tinggi <- max(
        250,
        jumlah_wilayah * 48 + 100
      )
      
      plotly::plotlyOutput(
        session$ns("grafik_komposisi"),
        height = paste0(tinggi, "px")
      )
    })
    
    # Tabel rincian analisis wilayah
    output$tabel <- shiny::renderUI({
      
      r <- ringkasan()
      
      if (is.null(r)) return(NULL)
      
      t <- r$tabel
      
      tabel <- data.frame(
        
        Peringkat = t$peringkat,
        
        Wilayah = t$wilayah,
        
        Destinasi = t$n_destinasi,
        
        `Total kunjungan` = vapply(
          t$total, fmt_number, character(1)
        ),
        
        Kontribusi = vapply(
          t$persen, fmt_percent, character(1)
        ),
        
        check.names = FALSE
      )
      
      if (any(!is.na(t$perubahan))) {
        tabel$Perubahan <- fmt_perubahan(t$perubahan)
      }
      
      tabel_kunjungan(tabel)
    })
    
    # Catatan kelengkapan data
    output$catatan_data <- shiny::renderText({
      
      r <- ringkasan()
      
      paste(
        c(
          paste0(
            "Sel kosong: ",
            sum(is.na(d_tahun()$jumlah)),
            " (tidak dihitung sebagai nol)."
          ),
          
          if (!is.null(r) && nzchar(r$catatan)) {
            r$catatan
          }
        ),
        collapse = " "
      )
    })
  })
}