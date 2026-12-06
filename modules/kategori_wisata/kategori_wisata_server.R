kategori_wisata_server <- function(id, data, selected_year) {
  shiny::moduleServer(id, function(input, output, session) {
    
    # Data tahun terpilih
    d_tahun <- shiny::reactive(filter_year_data(data(), selected_year()))
    
    # Total, kontribusi, dan perubahan antar tahun per kategori (fungsi Tahap 1)
    ringkasan <- shiny::reactive({
      d <- d_tahun()
      if (nrow(d) == 0) return(NULL)
      
      r <- ringkas_kelompok(d, "kategori")
      p <- hitung_perubahan(data(), "kategori", selected_year())
      r$perubahan <- p$tabel$perubahan[match(r$kategori, p$tabel$kategori)]
      
      list(tabel = r, catatan = p$catatan)
    })
    
    # Dua kartu: kategori tertinggi dan kontribusi terbesar
    output$kartu <- shiny::renderUI({
      r <- ringkasan()
      if (is.null(r)) return(NULL)
      t <- r$tabel
      
      shiny::div(
        class = "kj-kartu-baris dua",
        kartu_angka("Kategori tertinggi", t$kategori[1],
                    paste(fmt_number(t$total[1]), "kunjungan")),
        kartu_angka("Kontribusi terbesar", fmt_percent(t$persen[1]), t$kategori[1])
      )
    })
    
    # Grafik batang (arahkan atau klik batang untuk melihat angka)
    output$grafik <- plotly::renderPlotly({
      r <- ringkasan()
      if (is.null(r)) return(grafik_kosong("Data kategori belum tersedia"))
      grafik_batang_total(r$tabel$kategori, r$tabel$total)
    })
    
    # Tabel: kategori, total, kontribusi, perubahan
    output$tabel <- shiny::renderUI({
      r <- ringkasan()
      if (is.null(r)) return(NULL)
      t <- r$tabel
      
      tabel_kunjungan(data.frame(
        Kategori = t$kategori,
        `Total kunjungan` = vapply(t$total, fmt_number, character(1)),
        Kontribusi = vapply(t$persen, fmt_percent, character(1)),
        Perubahan = fmt_perubahan(t$perubahan),
        check.names = FALSE
      ))
    })
    
    # Catatan: sel kosong dan keterangan perubahan antar tahun
    output$catatan_data <- shiny::renderText({
      r <- ringkasan()
      paste(c(
        paste0("Sel kosong: ", sum(is.na(d_tahun()$jumlah)), " (tidak dihitung sebagai nol)."),
        if (!is.null(r) && nzchar(r$catatan)) r$catatan
      ), collapse = " ")
    })
  })
}