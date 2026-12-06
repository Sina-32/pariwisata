wilayah_server <- function(id, data, selected_year) {
  shiny::moduleServer(id, function(input, output, session) {
    
    # Data tahun terpilih
    d_tahun <- shiny::reactive(filter_year_data(data(), selected_year()))
    
    # Total, destinasi unik, kontribusi, peringkat, dan perubahan per wilayah
    ringkasan <- shiny::reactive({
      d <- d_tahun()
      if (nrow(d) == 0) return(NULL)
      
      r <- ringkas_kelompok(d, "kapanewon")
      r$peringkat <- rank(-r$total, ties.method = "min")
      
      p <- hitung_perubahan(data(), "kapanewon", selected_year())
      r$perubahan <- p$tabel$perubahan[match(r$kapanewon, p$tabel$kapanewon)]
      
      list(tabel = r, catatan = p$catatan)
    })
    
    # Empat kartu: kunjungan dan destinasi, tertinggi dan terendah
    output$kartu <- shiny::renderUI({
      r <- ringkasan()
      if (is.null(r) || all(is.na(r$tabel$total))) return(NULL)
      t <- r$tabel
      
      tinggi <- which.max(t$total)
      rendah <- which.min(t$total)
      banyak <- which.max(t$n_destinasi)
      sedikit <- which.min(t$n_destinasi)
      
      shiny::div(
        class = "kj-kartu-baris",
        kartu_angka("Kunjungan tertinggi", t$kapanewon[tinggi],
                    paste(fmt_number(t$total[tinggi]), "kunjungan")),
        kartu_angka("Kunjungan terendah", t$kapanewon[rendah],
                    paste(fmt_number(t$total[rendah]), "kunjungan")),
        kartu_angka("Destinasi terbanyak", t$kapanewon[banyak],
                    paste(t$n_destinasi[banyak], "destinasi")),
        kartu_angka("Destinasi tersedikit", t$kapanewon[sedikit],
                    paste(t$n_destinasi[sedikit], "destinasi"))
      )
    })
    
    # Grafik batang mendatar
    output$grafik <- plotly::renderPlotly({
      r <- ringkasan()
      if (is.null(r)) return(grafik_kosong("Data wilayah belum tersedia"))
      grafik_batang_mendatar(r$tabel$kapanewon, r$tabel$total)
    })
    
    # Tabel; kolom Perubahan hanya tampil jika ada tahun yang sebanding
    output$tabel <- shiny::renderUI({
      r <- ringkasan()
      if (is.null(r)) return(NULL)
      t <- r$tabel
      
      tabel <- data.frame(
        Wilayah = t$kapanewon,
        Destinasi = t$n_destinasi,
        `Total kunjungan` = vapply(t$total, fmt_number, character(1)),
        Kontribusi = vapply(t$persen, fmt_percent, character(1)),
        Peringkat = t$peringkat,
        check.names = FALSE
      )
      if (any(!is.na(t$perubahan))) tabel$Perubahan <- fmt_perubahan(t$perubahan)
      
      tabel_kunjungan(tabel)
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