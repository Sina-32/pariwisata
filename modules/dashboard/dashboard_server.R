# ============================================================
# FUNGSI BANTU
# ============================================================

isi_kpi <- function(nilai, catatan, kosong = FALSE) {
  shiny::tagList(
    shiny::div(class = paste("dash-kpi-value", if (kosong) "kosong"), nilai),
    shiny::div(class = "dash-kpi-note", catatan)
  )
}

kpi_menunggu <- function() {
  isi_kpi("\u2014", "Menunggu dataset", kosong = TRUE)
}

panel_kosong <- function(ikon, judul, teks, polos = FALSE) {
  shiny::div(
    class = paste("dash-kosong", if (polos) "polos"),
    shiny::span(class = "dash-kosong-ikon", shiny::icon(ikon)),
    shiny::div(class = "dash-kosong-judul", judul),
    shiny::div(class = "dash-kosong-teks", teks)
  )
}

# "2025-03-01" -> "Maret 2025"
nama_bulan_tahun <- function(tanggal) {
  singkat <- MONTHS_ID[as.integer(format(tanggal, "%m"))]
  paste(unname(MONTH_LABELS[singkat]), format(tanggal, "%Y"))
}


# ============================================================
# SERVER DASHBOARD
# ============================================================

dashboard_server <- function(id, data, selected_year) {
  
  shiny::moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    ada_data <- shiny::reactive({
      d <- tryCatch(data(), error = function(e) NULL)
      !is.null(d) && nrow(d) > 0
    })
    
    year_data <- shiny::reactive({
      filter_year_data(data(), selected_year())
    })
    
    # ---------------- Judul ----------------
    output$subjudul <- shiny::renderText({
      if (!ada_data()) {
        return("Angka ringkasan dihitung otomatis setelah dataset diunggah.")
      }
      tahun <- selected_year()
      if (length(tahun) == 0 || is.na(tahun[1])) {
        return("Gambaran umum statistik kunjungan wisatawan.")
      }
      paste0("Gambaran umum statistik kunjungan wisatawan tahun ", tahun[1], ".")
    })
    
    # ---------------- 3 kartu angka ----------------
    output$total_visits <- shiny::renderUI({
      if (!ada_data()) return(kpi_menunggu())
      d <- year_data()
      
      ada_ganda <- nrow(d) > 0 && any(duplicated(d[
        c("tahun", "kategori", "destinasi", "kapanewon", "asal", "bulan")
      ]))
      
      total <- if (ada_ganda) NA_real_ else safe_sum(d$jumlah)
      isi_kpi(fmt_number(total), "Total kunjungan tercatat")
    })
    
    output$destination_count <- shiny::renderUI({
      if (!ada_data()) return(kpi_menunggu())
      n <- nrow(dplyr::distinct(year_data()[c("destinasi", "kapanewon")]))
      isi_kpi(fmt_number(n), "Destinasi unik yang tercatat")
    })
    
    output$region_count <- shiny::renderUI({
      if (!ada_data()) return(kpi_menunggu())
      w <- unique(year_data()$kapanewon)
      w <- w[!is.na(w) & w != "" & tolower(w) != "tidak tercatat"]
      isi_kpi(fmt_number(length(w)), "Kapanewon dengan destinasi tercatat")
    })
    
    # ---------------- Informasi periode data ----------------
    # Memakai SELURUH data yang dimuat (bukan hanya tahun terpilih),
    # sehingga pengguna tahu rentang data yang tersedia.
    output$info_periode <- shiny::renderUI({
      
      if (!ada_data()) {
        return(shiny::div(
          class = "dash-periode kosong",
          shiny::span(class = "dash-periode-ikon", shiny::icon("calendar")),
          shiny::div(
            shiny::strong("Periode data belum tersedia. "),
            "Unggah file pada area di bawah untuk memulai."
          )
        ))
      }
      
      d <- data()
      terisi <- d[!is.na(d$jumlah) & !is.na(d$tanggal), , drop = FALSE]
      if (nrow(terisi) == 0) terisi <- d
      
      tahun <- sort(unique(d$tahun))
      
      shiny::div(
        class = "dash-periode",
        shiny::span(class = "dash-periode-ikon", shiny::icon("calendar")),
        shiny::div(
          shiny::strong("Periode data tersedia: "),
          nama_bulan_tahun(min(terisi$tanggal)),
          " \u2013 ",
          nama_bulan_tahun(max(terisi$tanggal)),
          shiny::span(
            class = "dash-periode-ket",
            paste0(
              length(tahun), " tahun (", paste(tahun, collapse = ", "), ")",
              " \u00b7 ", fmt_number(nrow(d)), " baris pengamatan"
            )
          )
        )
      )
    })
    
    # ---------------- Tabel data yang diunggah ----------------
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
        dplyr::arrange(.data$tahun, .data$bulan_num, .data$destinasi, .data$asal) |>
        dplyr::transmute(
          Tahun = .data$tahun,
          Bulan = unname(MONTH_LABELS[as.character(.data$bulan)]),
          `Nama destinasi` = .data$destinasi,
          Wilayah = dplyr::coalesce(.data$kapanewon, "Tidak tercatat"),
          Kategori = .data$kategori,
          `Asal wisatawan` = .data$asal,
          `Jumlah kunjungan` = .data$jumlah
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
          "Jumlah kunjungan", digits = 0, mark = ".", dec.mark = ","
        )
    })
  })
}