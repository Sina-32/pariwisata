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

KOLOM_REKAP <- c(
  "No.", "Nama Destinasi", "Wilayah", "Kategori Wisata",
  "Jumlah Kunjungan WNI", "Jumlah Kunjungan WNA", "Total Kunjungan"
)

# Kategori dengan kunjungan terbanyak (untuk destinasi bertipe >1 kategori)
kategori_utama <- function(kategori, jumlah) {
  kategori <- as.character(kategori)
  ada <- which(!is.na(kategori) & kategori != "")
  if (length(ada) == 0) return(LABEL_BELUM)
  tk <- tapply(jumlah[ada], kategori[ada], function(x) sum(x, na.rm = TRUE))
  names(tk)[which.max(tk)]
}

# Jumlah satu asal wisatawan; semua kosong tetap NA (bukan 0)
jumlah_asal <- function(jumlah, asal, nilai) {
  v <- jumlah[which(as.character(asal) == nilai)]
  if (length(v) == 0 || all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE)
}

# Rekap: satu destinasi (nama + wilayah) satu baris, urut total tertinggi
rekap_per_destinasi <- function(d) {
  kosong <- tibble::tibble(
    `No.` = integer(), `Nama Destinasi` = character(),
    Wilayah = character(), `Kategori Wisata` = character(),
    `Jumlah Kunjungan WNI` = double(), `Jumlah Kunjungan WNA` = double(),
    `Total Kunjungan` = double()
  )
  if (is.null(d) || nrow(d) == 0) return(kosong)
  
  d <- dplyr::as_tibble(d)
  d$kunci <- kunci_destinasi(d$destinasi, d$kapanewon)
  
  d |>
    dplyr::group_by(.data$kunci) |>
    dplyr::summarise(
      `Nama Destinasi` = dplyr::first(as.character(.data$destinasi)),
      Wilayah = dplyr::first(dplyr::coalesce(
        as.character(.data$kapanewon), "Tidak tercatat"
      )),
      `Kategori Wisata` = kategori_utama(.data$kategori, .data$jumlah),
      `Jumlah Kunjungan WNI` = jumlah_asal(.data$jumlah, .data$asal, "WNI"),
      `Jumlah Kunjungan WNA` = jumlah_asal(.data$jumlah, .data$asal, "WNA"),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      `Total Kunjungan` = dplyr::if_else(
        is.na(.data$`Jumlah Kunjungan WNI`) & is.na(.data$`Jumlah Kunjungan WNA`),
        NA_real_,
        rowSums(
          cbind(.data$`Jumlah Kunjungan WNI`, .data$`Jumlah Kunjungan WNA`),
          na.rm = TRUE
        )
      )
    ) |>
    dplyr::arrange(dplyr::desc(.data$`Total Kunjungan`), .data$`Nama Destinasi`) |>
    dplyr::mutate(`No.` = dplyr::row_number()) |>
    dplyr::select(dplyr::all_of(KOLOM_REKAP))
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
    
    # ---------------- Filter Kategori, Tahun, Bulan ----------------
    
    # Pilihan kategori mengikuti kategori pada tahun terpilih;
    # pilihan pengguna dipertahankan selama masih tersedia.
    shiny::observe({
      d <- tryCatch(year_data(), error = function(e) NULL)
      
      kat <- if (is.null(d) || nrow(d) == 0) {
        character()
      } else {
        sort(unique(stats::na.omit(as.character(d$kategori))))
      }
      
      pilihan <- c(FILTER_SEMUA_KATEGORI, kat)
      terpilih <- shiny::isolate(input$kategori)
      
      if (is.null(terpilih) || !terpilih %in% pilihan) {
        terpilih <- FILTER_SEMUA_KATEGORI
      }
      
      shiny::updateSelectInput(
        session, "kategori",
        choices = pilihan, selected = terpilih
      )
    })
    
    # Data setelah filter tahun, kategori, dan bulan
    terfilter <- shiny::reactive({
      d <- year_data()
      
      kat <- input$kategori
      if (!is.null(kat) && nzchar(kat) && kat != FILTER_SEMUA_KATEGORI) {
        d <- d[which(as.character(d$kategori) == kat), , drop = FALSE]
      }
      
      bln <- input$bulan
      if (!is.null(bln) && bln %in% MONTHS_ID) {
        d <- d[which(as.character(d$bulan) == bln), , drop = FALSE]
      }
      
      d
    })
    
    # Destinasi tanpa kunjungan (total 0 atau semua kosong) dikeluarkan
    aktif <- shiny::reactive({
      d <- terfilter()
      if (nrow(d) == 0) return(d)
      
      kunci <- kunci_destinasi(d$destinasi, d$kapanewon)
      total <- tapply(d$jumlah, kunci, function(x) sum(x, na.rm = TRUE))
      ada <- names(total)[total > 0]
      
      d[kunci %in% ada, , drop = FALSE]
    })
    
    # Ada baris ganda (kombinasi yang sama tercatat lebih dari sekali)?
    ada_ganda <- shiny::reactive({
      d <- terfilter()
      nrow(d) > 0 && any(duplicated(d[
        c("tahun", "kategori", "destinasi", "kapanewon", "asal", "bulan")
      ]))
    })
    
    output$ket_filter <- shiny::renderText({
      if (!ada_data()) {
        return("Filter aktif setelah dataset diunggah.")
      }
      
      tahun <- selected_year()
      kat <- input$kategori
      bln <- input$bulan
      
      teks_tahun <- if (length(tahun) == 0 || is.na(tahun[1])) {
        "tahun belum dipilih"
      } else {
        paste("tahun", tahun[1])
      }
      
      teks_kategori <- if (is.null(kat) || kat == FILTER_SEMUA_KATEGORI) {
        "semua kategori"
      } else {
        kat
      }
      
      teks_bulan <- if (!is.null(bln) && bln %in% MONTHS_ID) {
        unname(MONTH_LABELS[bln])
      } else {
        "semua bulan"
      }
      
      paste0(
        "Menampilkan data: ",
        paste(c(teks_tahun, teks_kategori, teks_bulan), collapse = " \u00b7 "),
        ". Destinasi tanpa kunjungan tidak dihitung."
      )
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
      d <- terfilter()
      total <- if (ada_ganda()) NA_real_ else safe_sum(d$jumlah)
      isi_kpi(fmt_number(total), "Total kunjungan tercatat")
    })
    
    output$destination_count <- shiny::renderUI({
      if (!ada_data()) return(kpi_menunggu())
      n <- nrow(dplyr::distinct(aktif()[c("destinasi", "kapanewon")]))
      isi_kpi(fmt_number(n), "Destinasi unik dengan kunjungan")
    })
    
    output$region_count <- shiny::renderUI({
      if (!ada_data()) return(kpi_menunggu())
      w <- unique(aktif()$kapanewon)
      w <- w[!is.na(w) & w != "" & tolower(w) != "tidak tercatat"]
      isi_kpi(fmt_number(length(w)), "Wilayah dengan destinasi tercatat")
    })
    
    # ---------------- Tabel rekapitulasi per destinasi ----------------
    
    rekap <- shiny::reactive({
      rekap_per_destinasi(aktif())
    })
    
    output$ket_rekap <- shiny::renderText({
      teks <- paste0(
        "Satu baris untuk setiap destinasi, diurutkan dari total kunjungan ",
        "tertinggi. Mengikuti filter di atas."
      )
      if (ada_data() && ada_ganda()) {
        teks <- paste(
          teks,
          "Perhatian: ada baris ganda pada data ini, sehingga angka bisa",
          "terhitung dua kali."
        )
      }
      teks
    })
    
    # Tombol unduh hanya muncul bila ada baris untuk diunduh
    output$aksi_rekap <- shiny::renderUI({
      if (!ada_data() || nrow(rekap()) == 0) return(NULL)
      shiny::downloadButton(
        ns("unduh_rekap"), "Unduh CSV",
        class = "btn btn-sm dash-btn-unduh"
      )
    })
    
    output$unduh_rekap <- shiny::downloadHandler(
      filename = function() {
        tahun <- selected_year()
        tahun <- if (length(tahun) == 0 || is.na(tahun[1])) "data" else tahun[1]
        paste0("rekap_destinasi_", tahun, ".csv")
      },
      content = function(file) {
        readr::write_excel_csv(rekap(), file, na = "")
      }
    )
    
    output$panel_rekap <- shiny::renderUI({
      if (!ada_data()) {
        return(panel_kosong(
          "table-list",
          "Belum ada data yang diunggah",
          "Rekapitulasi muncul setelah file Excel atau CSV dimuat.",
          polos = TRUE
        ))
      }
      if (nrow(rekap()) == 0) {
        return(panel_kosong(
          "magnifying-glass",
          "Tidak ada destinasi",
          "Tidak ada destinasi dengan kunjungan pada filter yang dipilih.",
          polos = TRUE
        ))
      }
      shiny::div(
        class = "dash-panel dash-panel-tabel dash-rekap",
        DT::DTOutput(ns("tabel_rekap"))
      )
    })
    
    output$tabel_rekap <- DT::renderDT({
      
      tabel_interaktif(
        rekap(),
        options = list(
          searching = TRUE,
          ordering = TRUE,
          scrollX = TRUE,
          order = list(list(6, "desc")),
          dom = '<"dash-tabel-bar"f>t<"dash-tabel-foot"ip>',
          
          columnDefs = list(
            # Kolom No.: tidak bisa diurutkan, diisi ulang sesuai urutan tampil
            list(targets = 0, orderable = FALSE, className = "kol-no"),
            # Kolom angka: format Indonesia, kosong = tanda strip
            list(
              targets = c(4, 5, 6),
              className = "kol-angka",
              render = DT::JS(
                "function(data, type) {",
                "  if (type !== 'display') return data;",
                "  if (data === null || data === '') return '—';",
                "  return new Intl.NumberFormat('id-ID').format(data);",
                "}"
              )
            )
          ),
          
          # Nomor mengikuti urutan yang sedang tampil (urut/cari/halaman)
          drawCallback = DT::JS(
            "function(settings) {",
            "  var api = this.api();",
            "  var awal = api.page.info().start;",
            "  api.column(0, {page: 'current'}).nodes().each(function(sel, i) {",
            "    sel.innerHTML = awal + i + 1;",
            "  });",
            "}"
          ),
          
          infoCallback = DT::JS(
            "function(settings, start, end, max, total, pre) {",
            "  var f = new Intl.NumberFormat('id-ID');",
            "  if (total === 0) return 'Tidak ada data';",
            "  var teks = 'Menampilkan ' + f.format(start) + ' sampai ' +",
            "             f.format(end) + ' dari ' + f.format(total) + ' destinasi';",
            "  if (max !== total) teks += ' (difilter dari ' + f.format(max) + ' destinasi)';",
            "  return teks;",
            "}"
          ),
          
          language = list(
            thousands = ".",
            decimal = ",",
            emptyTable = "Belum ada data",
            infoEmpty = "Tidak ada data",
            zeroRecords = "Tidak ada destinasi yang cocok",
            search = "Cari:",
            searchPlaceholder = "Nama, wilayah, atau kategori"
          )
        )
      )
    })
    
    # ---------------- Tabel data yang diunggah ----------------
    
    # Keterangan di bawah judul tabel
    output$ket_tabel <- shiny::renderText({
      "Data setelah pembersihan dan penyesuaian format."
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