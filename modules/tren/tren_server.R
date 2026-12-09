tren_server <- function(id, data, selected_year) {
  shiny::moduleServer(id, function(input, output, session) {
    
    # Data yang dipakai halaman ini
    bulanan <- shiny::reactive(
      monthly_totals(data(), selected_year())
    )
    
    # Statistik deskriptif bulanan
    statistik <- shiny::reactive(
      calc_descriptive(bulanan()$total)
    )
    
    tahunan <- shiny::reactive(
      total_per_tahun(data())
    )
    
    # Nama bulan dan nilai bulan tertinggi/terendah
    bulan_ekstrem <- function(b, fungsi) {
      
      if (all(is.na(b$total))) {
        return(list(
          nama = "Tidak tersedia",
          nilai = NULL
        ))
      }
      
      i <- fungsi(b$total)
      
      list(
        nama = unname(
          MONTH_LABELS[as.character(b$bulan[i])]
        ),
        
        nilai = paste(
          fmt_number(b$total[i]),
          "kunjungan"
        )
      )
    }
    
    # Empat kartu statistik
    output$kartu <- shiny::renderUI({
      b <- bulanan()
      s <- statistik()
      tinggi <- bulan_ekstrem(b, which.max)
      rendah <- bulan_ekstrem(b, which.min)
      
      shiny::div(
        class = "kj-kartu-baris",
        
        kartu_angka(
          "Bulan tertinggi",
          tinggi$nama,
          tinggi$nilai,
          ikon = "arrow-up"
        ),
        
        kartu_angka(
          "Bulan terendah",
          rendah$nama,
          rendah$nilai,
          ikon = "arrow-down"
        ),
        
        kartu_angka(
          "Rata-rata bulanan",
          fmt_number(s$mean),
          paste(
            "Simpangan baku:",
            fmt_number(s$sd)
          ),
          ikon = "chart-bar"
        ),
        
        kartu_angka(
          "Median bulanan",
          fmt_number(s$median, digits = 1),
          "Nilai tengah kunjungan bulanan",
          ikon = "chart-line"
        )
      )
    })
    
    # Grafik garis bulanan
    output$grafik_bulanan <- plotly::renderPlotly({
      
      b <- bulanan()
      
      if (all(is.na(b$total))) {
        return(
          grafik_kosong(
            "Data bulanan belum tersedia"
          )
        )
      }
      
      grafik_garis_bulanan(
        b,
        rata = statistik()$mean,
        perubahan = hitung_perubahan_bulanan(b)
      )
    })
    
    # Keterangan grafik bulanan
    output$statistik_bulanan <- shiny::renderText({
      
      paste(
        "Garis putus-putus menunjukkan rata-rata bulanan.",
        "Persentase perubahan dihitung terhadap bulan sebelumnya."
      )
    })
    
    # Tabel rincian data bulanan
    output$tabel_bulanan <- DT::renderDT({
      b <- bulanan()
      
      tabel <- data.frame(
        
        "Bulan" = unname(
          MONTH_LABELS[as.character(b$bulan)]
        ),
        
        "Jumlah kunjungan" = vapply(
          b$total,
          fmt_number,
          character(1)
        ),
        
        "Perubahan bulanan" = fmt_perubahan(
          hitung_perubahan_bulanan(b)
        ),
        
        check.names = FALSE
      )
      
      tabel_interaktif(tabel)
    })
    
    # Rekomendasi periode kunjungan
    output$rekomendasi <- shiny::renderUI({
      b <- bulanan()
      
      periode <- klasifikasi_periode(b)
      
      if (all(is.na(periode))) {
        return(
          shiny::p(
            class = "kj-catatan",
            "Data belum mencukupi untuk menentukan periode kunjungan."
          )
        )
      }
      
      nama_bulan <- unname(
        MONTH_LABELS[as.character(b$bulan)]
      )
      
      ambil_bulan <- function(status) {
        bulan <- nama_bulan[which(periode == status)]
        
        if (length(bulan) == 0) {
          return("Tidak teridentifikasi")
        }
        
        paste(bulan, collapse = ", ")
      }
      
      shiny::div(
        class = "kj-kartu-baris dua",
        
        kartu_angka(
          "Periode relatif sepi",
          ambil_bulan("Relatif sepi"),
          "Bulan dengan jumlah kunjungan relatif rendah.",
          ikon = "calendar-check"
        ),
        
        kartu_angka(
          "Periode relatif ramai",
          ambil_bulan("Relatif ramai"),
          "Bulan dengan jumlah kunjungan relatif tinggi.",
          ikon = "users"
        )
      )
    })
    
    # Grafik batang total per tahun
    output$grafik_tahunan <- plotly::renderPlotly({
      
      t <- tahunan()
      
      if (nrow(t) == 0) {
        return(
          grafik_kosong(
            "Data tahunan belum tersedia"
          )
        )
      }
      
      catatan <- vapply(
        t$tahun,
        function(th) {
          cek_sebanding(data(), th)$catatan
        },
        character(1)
      )
      
      grafik_batang_tahunan(
        t,
        selected_year(),
        perubahan = t$perubahan,
        catatan = catatan
      )
    })
    
    # Catatan singkat kelengkapan data
    output$catatan_data <- shiny::renderText({
      b <- bulanan()
      
      paste0(
        "Data tersedia untuk ",
        sum(!is.na(b$total)),
        " dari 12 bulan. ",
        "Sel kosong: ",
        sum(b$nilai_kosong, na.rm = TRUE),
        " (tidak dihitung sebagai nol)."
      )
    })
  })
}
