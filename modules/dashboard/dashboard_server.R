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

# Buang destinasi tanpa kunjungan (total 0 atau semua kosong)
buang_tanpa_kunjungan <- function(d) {
  if (nrow(d) == 0) return(d)
  
  kunci <- kunci_destinasi(d$destinasi, d$kapanewon)
  total <- tapply(d$jumlah, kunci, function(x) sum(x, na.rm = TRUE))
  ada <- names(total)[total > 0]
  
  d[kunci %in% ada, , drop = FALSE]
}

# "2025-03-01" -> "Maret 2025"
nama_bulan_tahun <- function(tanggal) {
  singkat <- MONTHS_ID[as.integer(format(tanggal, "%m"))]
  paste(unname(MONTH_LABELS[singkat]), format(tanggal, "%Y"))
}


# ============================================================
# SERVER DASHBOARD
#   data              : reactive seluruh data (belum difilter)
#   selected_year     : reactive tahun          -> filter DATASET
#   selected_wilayah  : reactive wilayah        -> filter DATASET (NULL = semua)
#   selected_kategori : reactive kategori       -> filter TABEL   (NULL = semua)
#   selected_month    : reactive bulan          -> filter TABEL   (NULL = semua)
# Filter dataset memengaruhi kartu angka dan tabel; filter tabel hanya tabel.
# ============================================================

dashboard_server <- function(id, data, selected_year, selected_month,
                             selected_wilayah, selected_kategori) {
  
  shiny::moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    ada_data <- shiny::reactive({
      d <- tryCatch(data(), error = function(e) NULL)
      !is.null(d) && nrow(d) > 0
    })
    
    year_data <- shiny::reactive({
      filter_year_data(data(), selected_year())
    })
    
    # ---------------- Filter ----------------
    # DATASET : tahun + wilayah  -> kartu angka dan tabel
    # TABEL   : kategori + bulan -> hanya tabel
    
    # Data setelah filter tahun dan wilayah
    dataset <- shiny::reactive({
      d <- year_data()
      
      wil <- selected_wilayah()
      if (!is.null(wil)) {
        d <- d[which(as.character(d$kapanewon) == wil), , drop = FALSE]
      }
      
      d
    })
    
    # Dataset tanpa destinasi yang tidak punya kunjungan (untuk kartu angka)
    aktif_dataset <- shiny::reactive({
      buang_tanpa_kunjungan(dataset())
    })
    
    # Data tabel: dataset + filter kategori dan bulan
    terfilter <- shiny::reactive({
      d <- dataset()
      
      kat <- selected_kategori()
      if (!is.null(kat)) {
        d <- d[which(as.character(d$kategori) == kat), , drop = FALSE]
      }
      
      bln <- selected_month()
      if (!is.null(bln)) {
        d <- d[which(as.character(d$bulan) == bln), , drop = FALSE]
      }
      
      d
    })
    
    # Tabel: destinasi tanpa kunjungan dikeluarkan
    aktif <- shiny::reactive({
      buang_tanpa_kunjungan(terfilter())
    })
    
    # Ada baris ganda (kombinasi yang sama tercatat lebih dari sekali)?
    ada_ganda <- shiny::reactive({
      d <- dataset()
      nrow(d) > 0 && any(duplicated(d[
        c("tahun", "kategori", "destinasi", "kapanewon", "asal", "bulan")
      ]))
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
      d <- dataset()
      total <- if (ada_ganda()) NA_real_ else safe_sum(d$jumlah)
      isi_kpi(fmt_number(total), "Total kunjungan tercatat")
    })
    
    output$destination_count <- shiny::renderUI({
      if (!ada_data()) return(kpi_menunggu())
      n <- nrow(dplyr::distinct(aktif_dataset()[c("destinasi", "kapanewon")]))
      isi_kpi(fmt_number(n), "Destinasi unik dengan kunjungan")
    })
    
    output$region_count <- shiny::renderUI({
      if (!ada_data()) return(kpi_menunggu())
      w <- unique(aktif_dataset()$kapanewon)
      w <- w[!is.na(w) & w != "" & tolower(w) != "tidak tercatat"]
      isi_kpi(fmt_number(length(w)), "Wilayah dengan destinasi tercatat")
    })
    
    # ---------------- Tabel rekapitulasi per destinasi ----------------
    
    rekap <- shiny::reactive({
      rekap_per_destinasi(aktif())
    })
    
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
      DT::DTOutput(ns("tabel_rekap"))
    })
    
    # Unduh CSV: isinya persis tabel rekap yang sedang tampil (ikut filter)
    output$unduh_rekap <- shiny::downloadHandler(
      filename = function() {
        paste0("rekap_kunjungan_destinasi_", format(Sys.Date(), "%Y%m%d"), ".csv")
      },
      content = function(file) {
        # write_excel_csv: UTF-8 + BOM agar huruf dan angka rapi di Excel
        isi <- tryCatch(rekap(), error = function(e) rekap_per_destinasi(NULL))
        readr::write_excel_csv(isi, file, na = "")
      }
    )
    
    # Kotak "Cari" ada di toolbar statis (di luar tabel), jadi pencarian
    # dikirim ke DataTables lewat proxy; jeda 300 ms agar tidak berat.
    cari_rekap <- shiny::debounce(
      shiny::reactive({
        k <- input$cari_rekap
        if (is.null(k)) "" else k
      }),
      300
    )
    
    proxy_rekap <- DT::dataTableProxy("tabel_rekap")
    
    shiny::observeEvent(cari_rekap(), {
      DT::updateSearch(proxy_rekap, keywords = list(global = cari_rekap()))
    }, ignoreInit = TRUE)
    
    output$tabel_rekap <- DT::renderDT({
      
      # Tabel digambar ulang saat filter berubah: pertahankan kata kunci cari
      kata_awal <- shiny::isolate(
        if (is.null(input$cari_rekap)) "" else input$cari_rekap
      )
      
      tabel_interaktif(
        rekap(),
        options = list(
          searching = TRUE,
          ordering = TRUE,
          scrollX = TRUE,
          autoWidth = FALSE,
          order = list(list(6, "desc")),
          search = list(search = kata_awal),
          # Tanpa kotak cari bawaan ("f"): pencarian ada di toolbar kartu
          dom = 't<"kj-tabel-foot"ip>',
          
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
            search = "Cari:",
            searchPlaceholder = "Nama destinasi, wilayah, atau kategori",
            emptyTable = "Belum ada data",
            infoEmpty = "Tidak ada data",
            zeroRecords = "Tidak ada destinasi yang cocok"
          )
        )
      )
    })
  })
}