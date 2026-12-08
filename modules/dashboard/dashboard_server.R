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
    
    # ---------------- Tabel data yang diunggah ----------------
    
    # Keterangan di bawah judul tabel (ikut "Tahun analisis")
    output$ket_tabel <- shiny::renderText({
      awal <- "Data setelah pembersihan dan penyesuaian format"
      tahun <- selected_year()
      
      if (!ada_data() || length(tahun) == 0 || is.na(tahun[1])) {
        return(paste0(awal, "."))
      }
      
      paste0(
        awal, " \u00b7 tahun ", tahun[1],
        " (", fmt_number(nrow(year_data())), " baris)",
        ". Mengikuti pilihan Tahun analisis di bagian atas."
      )
    })
    
    output$panel_data <- shiny::renderUI({
      if (!ada_data()) {
        return(panel_kosong(
          "table-list",
          "Belum ada data yang diunggah",
          "Tabel akan muncul setelah file Excel atau CSV dimuat.",
          polos = TRUE
        ))
      }
      # Satu kartu pembungkus saja
      shiny::div(
        class = "dash-panel dash-panel-tabel",
        DT::DTOutput(ns("tabel_data"))
      )
    })
    
    output$tabel_data <- DT::renderDT({
      
      tabel <- year_data() |>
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
          ordering = TRUE,
          scrollX = TRUE,
          # info (kiri) dan pagination (kanan) dibungkus satu baris flex
          dom = 't<"dash-tabel-foot"ip>',
          
          # Kolom ke-7 (indeks 0-based = 6): angka format Indonesia
          columnDefs = list(list(
            targets = 6,
            className = "kol-angka",
            render = DT::JS(
              "function(data, type) {",
              "  if (type !== 'display') return data;",
              "  if (data === null || data === '') return '\u2014';",
              "  return new Intl.NumberFormat('id-ID').format(data);",
              "}"
            )
          )),
          
          # Teks info: "Menampilkan 1 sampai 10 dari 10.200 baris"
          infoCallback = DT::JS(
            "function(settings, start, end, max, total, pre) {",
            "  var f = new Intl.NumberFormat('id-ID');",
            "  if (total === 0) return 'Tidak ada data';",
            "  var teks = 'Menampilkan ' + f.format(start) + ' sampai ' +",
            "             f.format(end) + ' dari ' + f.format(total) + ' baris';",
            "  if (max !== total) teks += ' (difilter dari ' + f.format(max) + ' baris)';",
            "  return teks;",
            "}"
          ),
          
          language = list(
            thousands = ".",
            decimal = ",",
            emptyTable = "Belum ada data",
            infoEmpty = "Tidak ada data",
            zeroRecords = "Tidak ada baris yang cocok",
            search = "Cari:"
          )
        )
      )
    })
  })
}