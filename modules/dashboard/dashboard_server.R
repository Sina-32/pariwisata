# ============================================================
# FUNGSI BANTU TAMPILAN DASHBOARD
# ============================================================

# Isi kartu indikator: angka besar dan keterangan kecil di bawahnya.
isi_kpi <- function(nilai, catatan, kosong = FALSE) {
  shiny::tagList(
    shiny::div(
      class = paste("dash-kpi-value", if (kosong) "kosong"),
      nilai
    ),
    shiny::div(class = "dash-kpi-note", catatan)
  )
}

# Isi kartu saat dataset belum diunggah.
kpi_menunggu <- function() {
  isi_kpi("\u2014", "Menunggu dataset", kosong = TRUE)
}

# Kotak pengganti saat panel belum bisa menampilkan isi.
panel_kosong <- function(ikon, judul, teks, polos = FALSE) {
  shiny::div(
    class = paste("dash-kosong", if (polos) "polos"),
    shiny::span(class = "dash-kosong-ikon", shiny::icon(ikon)),
    shiny::div(class = "dash-kosong-judul", judul),
    shiny::div(class = "dash-kosong-teks", teks)
  )
}

# Banner insight.
banner_insight <- function(...) {
  shiny::div(
    class = "dash-insight",
    shiny::span(
      class = "dash-insight-ikon",
      shiny::icon("wand-magic-sparkles")
    ),
    shiny::div(...)
  )
}


# ============================================================
# SERVER DASHBOARD
# ============================================================

dashboard_server <- function(id, data, selected_year) {
  
  shiny::moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    # Penanda: sudah ada data atau belum.
    # data() berhenti diam-diam (req) saat belum ada unggahan,
    # jadi dicek lewat tryCatch.
    ada_data <- shiny::reactive({
      d <- tryCatch(data(), error = function(e) NULL)
      !is.null(d) && nrow(d) > 0
    })
    
    # Mengambil data berdasarkan tahun yang dipilih
    year_data <- shiny::reactive({
      filter_year_data(data(), selected_year())
    })
    
    # Ringkasan bulanan
    monthly_data <- shiny::reactive({
      monthly_totals(year_data(), selected_year())
    })
    
    # Ringkasan kategori
    category_data <- shiny::reactive({
      
      d <- year_data()
      
      if (nrow(d) == 0) {
        return(tibble::tibble(
          kategori = character(),
          total = double()
        ))
      }
      
      d |>
        dplyr::group_by(.data$kategori) |>
        dplyr::summarise(
          total = safe_sum(.data$jumlah),
          .groups = "drop"
        ) |>
        dplyr::filter(!is.na(.data$total)) |>
        dplyr::arrange(dplyr::desc(.data$total))
    })
    
    # Ringkasan destinasi lengkap
    destination_data <- shiny::reactive({
      
      destination_totals(year_data()) |>
        dplyr::filter(
          .data$lengkap,
          !is.na(.data$total)
        ) |>
        dplyr::arrange(dplyr::desc(.data$total))
    })
    
    
    # ----------------------------------------------------------
    # JUDUL
    # ----------------------------------------------------------
    
    output$subjudul <- shiny::renderText({
      
      if (!ada_data()) {
        return(paste(
          "Statistik kunjungan akan dihitung otomatis",
          "setelah dataset diunggah."
        ))
      }
      
      tahun <- selected_year()
      
      if (length(tahun) == 0 || is.na(tahun[1])) {
        return("Gambaran umum statistik kunjungan wisatawan.")
      }
      
      paste0(
        "Gambaran umum statistik kunjungan wisatawan tahun ",
        tahun[1], "."
      )
    })
    
    
    # ----------------------------------------------------------
    # KARTU INDIKATOR
    # ----------------------------------------------------------
    
    # 1. Total kunjungan
    output$total_visits <- shiny::renderUI({
      
      if (!ada_data()) return(kpi_menunggu())
      
      d <- year_data()
      
      duplicate_keys <- if (nrow(d) > 0) {
        any(duplicated(d[
          c("tahun", "kategori", "destinasi",
            "kapanewon", "asal", "bulan")
        ]))
      } else {
        FALSE
      }
      
      total <- if (duplicate_keys) {
        NA_real_
      } else {
        safe_sum(d$jumlah)
      }
      
      isi_kpi(fmt_number(total), "Total kunjungan tercatat")
    })
    
    # 2. Jumlah destinasi unik
    output$destination_count <- shiny::renderUI({
      
      if (!ada_data()) return(kpi_menunggu())
      
      # Destinasi unik = kombinasi nama dan wilayah, sehingga satu
      # destinasi tetap dihitung sekali walau punya 24 catatan per tahun.
      n <- nrow(dplyr::distinct(
        year_data()[c("destinasi", "kapanewon")]
      ))
      
      isi_kpi(fmt_number(n), "Destinasi unik yang tercatat")
    })
    
    # 3. Jumlah wilayah (kapanewon)
    output$region_count <- shiny::renderUI({
      
      if (!ada_data()) return(kpi_menunggu())
      
      wilayah <- unique(year_data()$kapanewon)
      
      # Baris tanpa wilayah dan "Tidak Tercatat" bukan wilayah sebenarnya
      wilayah <- wilayah[
        !is.na(wilayah) &
          wilayah != "" &
          tolower(wilayah) != "tidak tercatat"
      ]
      
      isi_kpi(
        fmt_number(length(wilayah)),
        "Kapanewon dengan destinasi tercatat"
      )
    })
    
    # 4. Rata-rata kunjungan bulanan
    output$monthly_average <- shiny::renderUI({
      
      if (!ada_data()) return(kpi_menunggu())
      
      m <- monthly_data()
      valid <- m$total[!is.na(m$total)]
      
      avg <- if (length(valid) > 0) {
        mean(valid)
      } else {
        NA_real_
      }
      
      isi_kpi(fmt_number(avg), "Rata-rata dari bulan tersedia")
    })
    
    # 5. Bulan dengan kunjungan tertinggi
    output$highest_month <- shiny::renderUI({
      
      if (!ada_data()) return(kpi_menunggu())
      
      m <- monthly_data() |>
        dplyr::filter(!is.na(.data$total))
      
      if (nrow(m) == 0) {
        return(isi_kpi(
          "Tidak tersedia",
          "Data bulanan belum tersedia",
          kosong = TRUE
        ))
      }
      
      peak <- m |>
        dplyr::slice_max(
          order_by = .data$total,
          n = 1,
          with_ties = FALSE
        )
      
      month_name <- unname(
        MONTH_LABELS[as.character(peak$bulan[1])]
      )
      
      isi_kpi(
        month_name,
        paste(fmt_number(peak$total[1]), "kunjungan")
      )
    })
    
    
    # ----------------------------------------------------------
    # INSIGHT OTOMATIS
    # ----------------------------------------------------------
    
    output$insight <- shiny::renderUI({
      
      if (!ada_data()) return(NULL)
      
      m <- monthly_data() |>
        dplyr::filter(!is.na(.data$total))
      
      kat <- category_data()
      
      if (nrow(m) == 0) {
        return(banner_insight(
          "Data belum tersedia untuk tahun yang dipilih."
        ))
      }
      
      peak <- m |>
        dplyr::slice_max(
          order_by = .data$total,
          n = 1,
          with_ties = FALSE
        )
      
      month_name <- unname(
        MONTH_LABELS[as.character(peak$bulan[1])]
      )
      
      teks_kategori <- if (nrow(kat) > 0) {
        shiny::tagList(
          "Kategori dengan kontribusi tertinggi adalah ",
          shiny::strong(kat$kategori[1]),
          "."
        )
      } else {
        "Data kategori belum tersedia."
      }
      
      banner_insight(
        shiny::strong("Insight tahun analisis: "),
        "Kunjungan tertinggi terjadi pada ",
        shiny::strong(month_name),
        " dengan ",
        shiny::strong(fmt_number(peak$total[1])),
        " kunjungan. ",
        teks_kategori
      )
    })
    
    
    # ----------------------------------------------------------
    # PANEL GRAFIK
    # ----------------------------------------------------------
    
    output$panel_tren <- shiny::renderUI({
      
      if (!ada_data()) {
        return(panel_kosong(
          "chart-line",
          "Grafik tren belum tersedia",
          "Unggah file Excel atau CSV di bagian atas untuk melihat tren bulanan."
        ))
      }
      
      if (nrow(year_data()) == 0) {
        return(panel_kosong(
          "chart-line",
          "Data tahun ini belum tersedia",
          "Pilih tahun lain pada filter Tahun analisis."
        ))
      }
      
      shiny::plotOutput(ns("monthly_plot"), height = "310px")
    })
    
    output$panel_kategori <- shiny::renderUI({
      
      if (!ada_data()) {
        return(panel_kosong(
          "chart-pie",
          "Komposisi belum tersedia",
          "Proporsi kategori akan muncul setelah data dimuat."
        ))
      }
      
      if (nrow(category_data()) == 0) {
        return(panel_kosong(
          "chart-pie",
          "Data kategori belum tersedia",
          "Tahun yang dipilih belum memiliki data kategori."
        ))
      }
      
      shiny::plotOutput(ns("category_plot"), height = "310px")
    })
    
    # Grafik tren bulanan
    output$monthly_plot <- shiny::renderPlot({
      
      d <- year_data()
      shiny::req(nrow(d) > 0)
      
      plot_monthly_trend(
        monthly_data(),
        "Tren kunjungan wisatawan"
      )
      
    }, res = 96)
    
    # Grafik kategori
    output$category_plot <- shiny::renderPlot({
      
      kat <- category_data()
      
      if (nrow(kat) == 0) {
        return(
          ggplot2::ggplot() +
            ggplot2::labs(
              title = "Data kategori belum tersedia"
            ) +
            ggplot2::theme_void()
        )
      }
      
      plot_donut(
        kat,
        label_col = "kategori",
        title = "Komposisi kategori wisata"
      )
      
    }, res = 96)
    
    
    # ----------------------------------------------------------
    # TABEL DESTINASI UNGGULAN
    # ----------------------------------------------------------
    
    output$panel_tabel <- shiny::renderUI({
      
      if (!ada_data()) {
        return(panel_kosong(
          "table-list",
          "Belum ada data destinasi untuk ditampilkan",
          "Silakan unggah dataset Excel atau CSV untuk melihat peringkat destinasi unggulan.",
          polos = TRUE
        ))
      }
      
      if (nrow(destination_data()) == 0) {
        return(panel_kosong(
          "table-list",
          "Belum ada destinasi dengan data lengkap",
          "Tahun yang dipilih belum memiliki destinasi dengan data 12 bulan lengkap.",
          polos = TRUE
        ))
      }
      
      shiny::div(
        class = "dash-panel",
        shiny::tableOutput(ns("top_destinations"))
      )
    })
    
    output$top_destinations <- shiny::renderTable({
      
      d <- destination_data()
      
      if (nrow(d) == 0) {
        return(data.frame(
          Informasi = "Belum tersedia data destinasi lengkap."
        ))
      }
      
      d |>
        dplyr::slice_head(n = 5) |>
        dplyr::transmute(
          Destinasi = .data$destinasi,
          Kategori = .data$kategori,
          Kapanewon = .data$kapanewon,
          `Jumlah kunjungan` = vapply(
            .data$total,
            fmt_number,
            character(1)
          )
        )
      
    },
    striped = TRUE,
    bordered = FALSE,
    hover = TRUE,
    spacing = "s",
    width = "100%"
    )
    
    # ----------------------------------------------------------
    # TABEL DATA YANG DIUNGGAH
    # (tempel tepat SEBELUM blok "INFORMASI PERIODE DAN KUALITAS DATA")
    # ----------------------------------------------------------
    
    output$panel_data <- shiny::renderUI({
      
      if (!ada_data()) {
        return(panel_kosong(
          "table-list",
          "Belum ada data yang diunggah",
          "Tabel akan muncul setelah file Excel atau CSV dimuat.",
          polos = TRUE
        ))
      }
      
      shiny::div(
        class = "dash-panel dash-panel-tabel",
        DT::DTOutput(ns("tabel_data"))
      )
    })
    
    output$tabel_data <- DT::renderDT({
      
      tabel <- data() |>
        dplyr::arrange(
          .data$tahun, .data$bulan_num, .data$destinasi, .data$asal
        ) |>
        dplyr::transmute(
          Tahun = .data$tahun,
          Bulan = unname(MONTH_LABELS[as.character(.data$bulan)]),
          Destinasi = .data$destinasi,
          Wilayah = dplyr::coalesce(.data$kapanewon, "Tidak tercatat"),
          Kategori = .data$kategori,
          Asal = .data$asal,
          `Jumlah kunjungan` = .data$jumlah,
          Catatan = dplyr::case_when(
            .data$status_nilai == "kosong" ~ "Kosong",
            .data$status_nilai == "tanda_minus" ~ "Tanda minus",
            .data$status_nilai == "tidak_valid" ~ "Tidak valid",
            TRUE ~ ""
          )
        )
      
      tabel_interaktif(
        tabel,
        options = list(
          searching = TRUE,
          ordering = TRUE,
          language = list(
            search = "Cari:",
            info = "Menampilkan _START_ sampai _END_ dari _TOTAL_ baris",
            infoEmpty = "Tidak ada data",
            zeroRecords = "Tidak ada baris yang cocok"
          )
        )
      ) |>
        DT::formatRound(
          "Jumlah kunjungan",
          digits = 0,
          mark = ".",
          dec.mark = ","
        )
    })
    
    # ----------------------------------------------------------
    # INFORMASI PERIODE DAN KUALITAS DATA
    # ----------------------------------------------------------
    
    output$period <- shiny::renderText({
      
      year <- selected_year()
      
      if (length(year) == 0 || is.na(year[1])) {
        return("Periode data belum tersedia.")
      }
      
      paste("Tahun analisis:", year[1])
    })
    
    output$quality_note <- shiny::renderText({
      
      if (!ada_data()) {
        return("Belum ada data untuk diperiksa.")
      }
      
      quality_note(year_data())
    })
    
  })
}
