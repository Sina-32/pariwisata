kategori_wisata_server <- function(id, data, selected_year) {
  shiny::moduleServer(id, function(input, output, session) {
    
    # Data tahun terpilih
    d_tahun <- shiny::reactive(
      filter_year_data(data(), selected_year())
    )
    
    # Total, kontribusi, dan perubahan antar tahun
    ringkasan <- shiny::reactive({
      
      d <- d_tahun()
      
      if (nrow(d) == 0) return(NULL)
      
      r <- ringkas_kelompok(d, "kategori")
      
      p <- hitung_perubahan(
        data(),
        "kategori",
        selected_year()
      )
      
      r$perubahan <- p$tabel$perubahan[
        match(r$kategori, p$tabel$kategori)
      ]
      
      list(
        tabel = r,
        catatan = p$catatan
      )
    })
    
    # Ringkasan kunjungan bulanan per kategori
    bulanan <- shiny::reactive(
      ringkas_kategori_bulanan(d_tahun())
    )
    
    # Tiga kartu statistik
    output$kartu <- shiny::renderUI({
      
      r <- ringkasan()
      
      if (is.null(r)) return(NULL)
      
      t <- r$tabel
      
      valid <- t[
        is.finite(t$total),
        ,
        drop = FALSE
      ]
      
      if (nrow(valid) == 0) {
        return(
          shiny::p(
            class = "kj-catatan",
            "Data kunjungan kategori belum tersedia."
          )
        )
      }
      
      tinggi <- valid[
        valid$total == max(valid$total),
        ,
        drop = FALSE
      ]
      
      rendah <- valid[
        valid$total == min(valid$total),
        ,
        drop = FALSE
      ]
      
      # Kategori dengan pertumbuhan positif
      tumbuh <- t |>
        dplyr::filter(
          is.finite(.data$perubahan),
          .data$perubahan > 0
        ) |>
        dplyr::slice_max(
          order_by = .data$perubahan,
          n = 1,
          with_ties = TRUE
        )
      
      shiny::div(
        class = "kj-kartu-baris tiga",
        
        kartu_angka(
          "Kategori tertinggi",
          paste(tinggi$kategori, collapse = ", "),
          paste(
            fmt_number(tinggi$total[1]),
            "kunjungan |",
            fmt_percent(tinggi$persen[1])
          ),
          ikon = "arrow-up"
        ),
        
        kartu_angka(
          "Kategori terendah",
          paste(rendah$kategori, collapse = ", "),
          paste(
            fmt_number(rendah$total[1]),
            "kunjungan |",
            fmt_percent(rendah$persen[1])
          ),
          ikon = "arrow-down"
        ),
        
        kartu_angka(
          "Pertumbuhan tertinggi",
          
          if (nrow(tumbuh) > 0) {
            paste(tumbuh$kategori, collapse = ", ")
          } else {
            "Tidak tersedia"
          },
          
          if (nrow(tumbuh) > 0) {
            paste(
              fmt_perubahan(tumbuh$perubahan[1]),
              "dibanding tahun sebelumnya"
            )
          } else if (!any(is.finite(t$perubahan))) {
            "Data pembanding belum memenuhi ketentuan."
          } else {
            "Tidak ada kategori dengan pertumbuhan positif."
          },
          
          ikon = "chart-line"
        )
      )
    })
    
    # Grafik tren bulanan per kategori
    output$grafik <- plotly::renderPlotly({
      
      b <- bulanan()
      
      if (nrow(b) == 0 || all(is.na(b$total))) {
        return(
          grafik_kosong(
            "Data kategori belum tersedia"
          )
        )
      }
      
      grafik_garis_kategori(b)
    })
    
    # Tabel rincian kategori
    output$tabel <- shiny::renderUI({
      
      r <- ringkasan()
      
      if (is.null(r)) return(NULL)
      
      t <- r$tabel
      
      tabel_kunjungan(
        data.frame(
          
          Kategori = t$kategori,
          
          "Jumlah destinasi" = vapply(
            t$n_destinasi,
            fmt_number,
            character(1)
          ),
          
          "Total kunjungan" = vapply(
            t$total,
            fmt_number,
            character(1)
          ),
          
          Kontribusi = vapply(
            t$persen,
            fmt_percent,
            character(1)
          ),
          
          Perubahan = fmt_perubahan(
            t$perubahan
          ),
          
          check.names = FALSE
        )
      )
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