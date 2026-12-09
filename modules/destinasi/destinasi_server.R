# ============================================================
# ANALISIS DESTINASI - SERVER (Anggota 3)
#
# Memakai fungsi global:
#   helpers.R          : fmt_number, fmt_percent, fmt_perubahan,
#                        safe_sum, filter_year_data
#   statistics.R       : calc_descriptive
#   components.R       : kartu_angka, tabel_kunjungan
#   visualization.R    : grafik_batang, grafik_kosong, WARNA, ...
#   tampilan_kunjungan : grafik_garis_bulanan, grafik_batang_asal
#   config.R           : PAGINATION_DEFAULT
#
# Identitas destinasi = nama destinasi + wilayah.
# Modul ini menormalkan kolom lokasi secara lokal agar dapat menerima
# data lama (kapanewon) maupun data baru (wilayah), tanpa mengubah
# loader/helper atau modul anggota lain.
# ============================================================


# ------------------------------------------------------------
# Adapter lokal dan fungsi hitung khusus Anggota 3
# ------------------------------------------------------------

normalisasi_data_wilayah <- function(data) {
  if (is.null(data)) return(data)
  
  data <- tibble::as_tibble(data)
  
  if ("wilayah" %in% names(data) && "kapanewon" %in% names(data)) {
    nilai_wilayah <- as.character(data$wilayah)
    nilai_lama <- as.character(data$kapanewon)
    wilayah_kosong <- is.na(nilai_wilayah) | trimws(nilai_wilayah) == ""
    nilai_wilayah[wilayah_kosong] <- nilai_lama[wilayah_kosong]
    data$wilayah <- nilai_wilayah
    data$kapanewon <- NULL
  } else if (!"wilayah" %in% names(data) && "kapanewon" %in% names(data)) {
    names(data)[names(data) == "kapanewon"] <- "wilayah"
  }
  
  if (!"wilayah" %in% names(data)) {
    stop("Kolom lokasi tidak ditemukan. Data harus memiliki kolom 'wilayah' atau 'kapanewon'.")
  }
  
  data$wilayah <- trimws(as.character(data$wilayah))
  data
}

# Kunci dan label destinasi.
dest_key <- function(d) paste(d$destinasi, d$wilayah, sep = "|||")

dest_label <- function(d) paste(d$destinasi, "\u2014", d$wilayah)

# Persentase perubahan; hanya dihitung jika tahun sebelumnya > 0.
dest_growth <- function(current, previous) {
  hitung_persen_perubahan(current, previous)
}

# Perubahan hanya dihitung jika sel data yang tercatat pada dua
# tahun sama (cakupan sebanding), sesuai ketentuan perhitungan.
dest_growth_sebanding <- function(
    total, cakupan, total_lalu, cakupan_lalu,
    lengkap = TRUE, lengkap_lalu = TRUE
) {
  n <- length(total)
  lengkap_ini <- rep_len(as.logical(lengkap), n)
  lengkap_prev <- rep_len(as.logical(lengkap_lalu), n)
  lengkap_ini[is.na(lengkap_ini)] <- FALSE
  lengkap_prev[is.na(lengkap_prev)] <- FALSE
  
  ok <- !is.na(cakupan) & !is.na(cakupan_lalu) & nzchar(cakupan) &
    lengkap_ini & lengkap_prev & !is.na(total) & !is.na(total_lalu)
  ok[is.na(ok)] <- FALSE
  ok[ok] <- cakupan[ok] == cakupan_lalu[ok]
  
  ifelse(ok, dest_growth(total, total_lalu), NA_real_)
}

# Total tahunan setiap destinasi (tahun + nama + wilayah).
# Semua catatan dijumlahkan; sel kosong tidak dianggap nol.
dest_annual <- function(d) {
  d <- normalisasi_data_wilayah(d)
  
  kosong <- tibble::tibble(
    tahun = integer(), destinasi = character(), wilayah = character(),
    kategori = character(), kategori_ganda = logical(),
    total = double(), n_baris = integer(), n_kosong = integer(),
    n_harapan = integer(), cakupan = character(), lengkap = logical(),
    status = character(), key = character()
  )
  
  if (is.null(d) || nrow(d) == 0) return(kosong)
  if ("tahun" %in% names(d)) d <- d[!is.na(d$tahun), , drop = FALSE]
  if (nrow(d) == 0L) return(kosong)
  
  # Duplikasi diperiksa pada satu kombinasi destinasi-kategori-bulan-asal.
  duplikasi <- d |>
    dplyr::count(
      .data$tahun, .data$destinasi, .data$wilayah,
      .data$kategori, .data$bulan_num, .data$asal,
      name = "n_kunci"
    ) |>
    dplyr::group_by(.data$tahun, .data$destinasi, .data$wilayah) |>
    dplyr::summarise(
      n_duplikasi = sum(pmax(.data$n_kunci - 1L, 0L)),
      .groups = "drop"
    )
  
  a <- d |>
    dplyr::group_by(.data$tahun, .data$destinasi, .data$wilayah) |>
    dplyr::summarise(
      kategori_gabung = paste(
        sort(unique(as.character(.data$kategori[!is.na(.data$kategori)]))),
        collapse = " / "
      ),
      n_kategori = dplyr::n_distinct(.data$kategori[!is.na(.data$kategori)]),
      total_tercatat = safe_sum(.data$jumlah),
      n_baris = dplyr::n(),
      n_kosong = sum(is.na(.data$jumlah)),
      n_kombinasi = dplyr::n_distinct(paste(
        .data$kategori, .data$bulan_num, .data$asal, sep = "|||"
      )),
      kombinasi_valid = all(
        !is.na(.data$kategori) &
          !is.na(.data$bulan_num) & .data$bulan_num %in% 1:12 &
          !is.na(.data$asal) & .data$asal %in% c("WNI", "WNA")
      ),
      cakupan = paste(
        sort(unique(paste(
          .data$kategori, .data$bulan_num, .data$asal, sep = "|||"
        ))),
        collapse = ";"
      ),
      .groups = "drop"
    ) |>
    dplyr::left_join(
      duplikasi,
      by = c("tahun", "destinasi", "wilayah")
    )
  
  a$n_duplikasi[is.na(a$n_duplikasi)] <- 0L
  a$kategori <- a$kategori_gabung
  a$kategori_gabung <- NULL
  a$kategori_ganda <- a$n_kategori > 1L
  a$n_harapan <- 24L * pmax(a$n_kategori, 1L)
  
  a$lengkap <- a$n_kosong == 0L &
    a$n_baris == a$n_harapan &
    a$n_kombinasi == a$n_harapan &
    a$n_duplikasi == 0L &
    a$kombinasi_valid
  
  # Total parsial tetap disimpan sebagai angka tercatat, tetapi tidak
  # boleh dipakai untuk ranking, Top 10, atau growth.
  a$total <- ifelse(a$n_duplikasi > 0L, NA_real_, a$total_tercatat)
  a$key <- dest_key(a)
  
  a$status <- vapply(seq_len(nrow(a)), function(i) {
    z <- c(
      if (a$n_kosong[i] > 0L) paste0("Sel kosong: ", a$n_kosong[i]),
      if (a$n_baris[i] < a$n_harapan[i]) "Baris bulan kurang",
      if (a$n_baris[i] > a$n_harapan[i] || a$n_duplikasi[i] > 0L) "Baris ganda",
      if (!a$kombinasi_valid[i]) "Kombinasi bulan/asal tidak valid",
      if (a$kategori_ganda[i]) "Kategori ganda, dijumlahkan"
    )
    if (length(z) == 0L) "Lengkap" else paste(z, collapse = "; ")
  }, character(1))
  
  a$n_kategori <- NULL
  a$total_tercatat <- NULL
  a$n_kombinasi <- NULL
  a$n_duplikasi <- NULL
  a$kombinasi_valid <- NULL
  dplyr::select(a, dplyr::all_of(names(kosong)))
}

# Tabel satu tahun beserta total tahun sebelumnya dan perubahannya.
dest_year_table <- function(a, y) {
  now <- a[a$tahun == y, , drop = FALSE]
  prev <- a[a$tahun == y - 1L, , drop = FALSE]
  i <- match(now$key, prev$key)
  
  now$previous <- prev$total[i]
  now$growth <- dest_growth_sebanding(
    now$total, now$cakupan, prev$total[i], prev$cakupan[i],
    now$lengkap, prev$lengkap[i]
  )
  now$ada_sebelumnya <- !is.na(i)
  now
}

# Riwayat tahunan satu destinasi (dengan perubahan antar tahun).
dest_history <- function(a, key) {
  h <- a[a$key == key, , drop = FALSE]
  h <- h[order(h$tahun), , drop = FALSE]
  j <- match(h$tahun - 1L, h$tahun)
  h$growth <- dest_growth_sebanding(
    h$total, h$cakupan, h$total[j], h$cakupan[j],
    h$lengkap, h$lengkap[j]
  )
  h
}

# Data bulanan satu destinasi pada satu tahun: WNI, WNA, dan total.
dest_monthly <- function(raw) {
  raw <- normalisasi_data_wilayah(raw)
  kategori_raw <- as.character(raw$kategori)
  kategori_valid <- length(kategori_raw) > 0L &&
    all(!is.na(kategori_raw) & trimws(kategori_raw) != "")
  struktur_valid <- nrow(raw) > 0L && isTRUE(all(
    !is.na(raw$bulan_num) & raw$bulan_num %in% 1:12 &
      !is.na(raw$asal) & raw$asal %in% c("WNI", "WNA")
  ))
  kategori_diharapkan <- unique(stats::na.omit(kategori_raw))
  
  ambil <- function(asal) {
    vapply(1:12, function(b) {
      x <- raw[raw$bulan_num == b & raw$asal == asal, , drop = FALSE]
      if (!kategori_valid || !struktur_valid || length(kategori_diharapkan) == 0L ||
          nrow(x) != length(kategori_diharapkan) ||
          anyNA(x$jumlah) ||
          anyDuplicated(as.character(x$kategori)) ||
          !setequal(as.character(x$kategori), kategori_diharapkan)) {
        return(NA_real_)
      }
      safe_sum(x$jumlah)
    }, numeric(1))
  }
  
  wni <- ambil("WNI")
  wna <- ambil("WNA")
  total <- ifelse(!is.na(wni) & !is.na(wna), wni + wna, NA_real_)
  
  tibble::tibble(
    bulan_num = 1:12,
    bulan = factor(MONTHS_ID, levels = MONTHS_ID),
    wni = wni,
    wna = wna,
    total = total,
    status = ifelse(
      !is.na(wni) & !is.na(wna), "Lengkap",
      ifelse(!is.na(wni), "WNA kosong",
             ifelse(!is.na(wna), "WNI kosong", "Tidak lengkap"))
    )
  )
}

# Bulan tertinggi / terendah (dengan penanganan nilai sama).
dest_bulan_ekstrem <- function(m, fungsi) {
  v <- m[!is.na(m$total), , drop = FALSE]
  
  if (nrow(v) == 0L) {
    return(list(nilai = "Tidak tersedia", catatan = NULL))
  }
  
  target <- fungsi(v$total)
  nama <- unname(MONTH_LABELS[as.character(v$bulan[v$total == target])])
  isi <- paste(fmt_number(target), "kunjungan")
  
  if (length(nama) == 1L) {
    list(nilai = nama, catatan = isi)
  } else {
    list(
      nilai = paste(length(nama), "bulan"),
      catatan = paste0(paste(nama, collapse = ", "), " (masing-masing ", isi, ")")
    )
  }
}

# Tabel DataTables dengan pilihan satu baris. Mengikuti gaya global:
# class "kj-tabel" dan PAGINATION_DEFAULT dari config.R.
# Kolom angka dikirim sebagai angka (agar urutan benar) dan diformat
# di browser dengan format Indonesia.
tabel_pilih <- function(df, int = character(), pct = character(),
                        share = character(), options = list()) {
  
  idx <- function(kolom) which(names(df) %in% kolom) - 1L
  
  render_int <- DT::JS(paste0(
    "function(data, type, row, meta) {",
    "if (type !== 'display') return data;",
    "if (data === null || data === '') return '\u2014';",
    "var n = Number(data); if (!Number.isFinite(n)) return '\u2014';",
    "return n.toLocaleString('id-ID', {maximumFractionDigits: 0});}"
  ))
  
  render_pct <- function(bertanda) {
    DT::JS(paste0(
      "function(data, type, row, meta) {",
      "if (type !== 'display') return data;",
      "if (data === null || data === '') return '\u2014';",
      "var n = Number(data); if (!Number.isFinite(n)) return '\u2014';",
      "var t = n.toLocaleString('id-ID', ",
      "{minimumFractionDigits: 2, maximumFractionDigits: 2});",
      if (bertanda) "return (n > 0 ? '+' : '') + t + '%';" else "return t + '%';",
      "}"
    ))
  }
  
  defs <- list()
  if (length(idx(int))) defs <- c(defs, list(list(targets = idx(int), render = render_int)))
  if (length(idx(pct))) defs <- c(defs, list(list(targets = idx(pct), render = render_pct(TRUE))))
  if (length(idx(share))) defs <- c(defs, list(list(targets = idx(share), render = render_pct(FALSE))))
  
  DT::datatable(
    df,
    rownames = FALSE,
    class = "kj-tabel",
    selection = "single",
    options = utils::modifyList(
      PAGINATION_DEFAULT,
      utils::modifyList(
        list(dom = 't<"kj-tabel-foot"ip>', autoWidth = FALSE, columnDefs = defs),
        options
      )
    )
  )
}


# ------------------------------------------------------------
# Server
# ------------------------------------------------------------

destinasi_server <- function(id, data, selected_year) {
  shiny::moduleServer(id, function(input, output, session) {
    
    # Normalisasi lokal: modul Anggota 3 memakai kolom standar "wilayah".
    # Data dari loader lama yang masih bernama "kapanewon" tetap diterima.
    data_wilayah <- shiny::reactive(normalisasi_data_wilayah(data()))
    
    # Kata kunci pada kolom cari tabel ("" bila belum ada)
    kata_cari <- function() {
      k <- input$table_search
      if (is.null(k)) "" else k
    }
    
    # Total tahunan semua destinasi (seluruh tahun)
    annual <- shiny::reactive(dest_annual(data_wilayah()))
    
    # Data mentah tahun terpilih
    selected_data <- shiny::reactive(
      filter_year_data(data_wilayah(), selected_year())
    )
    
    tahun_ok <- shiny::reactive({
      y <- selected_year()
      shiny::req(length(y) == 1L, !is.na(y))
      as.integer(y)
    })
    
    short_labels <- function(x, max_n = 3) {
      x <- unique(stats::na.omit(as.character(x)))
      if (length(x) <= max_n) return(x)
      c(x[seq_len(max_n)], paste0("+", length(x) - max_n, " lainnya"))
    }
    
    
    # ----------------------------------------------------------
    # Pilihan filter
    # ----------------------------------------------------------
    
    shiny::observeEvent(selected_data(), {
      d <- selected_data()
      
      for (pair in list(
        c("category_filter", "kategori", "Semua kategori"),
        c("area_filter", "wilayah", "Semua wilayah")
      )) {
        nilai <- sort(unique(stats::na.omit(as.character(d[[pair[2]]]))))
        pilihan <- c(stats::setNames("Semua", pair[3]), stats::setNames(nilai, nilai))
        lama <- shiny::isolate(input[[pair[1]]])
        
        shiny::updateSelectInput(
          session,
          pair[1],
          choices = pilihan,
          selected = if (length(lama) && lama %in% pilihan) lama else "Semua"
        )
      }
    })
    
    # Tautan "Atur ulang" mengembalikan kedua filter ke "Semua"
    shiny::observeEvent(input$reset_filter, {
      shiny::updateSelectInput(session, "category_filter", selected = "Semua")
      shiny::updateSelectInput(session, "area_filter", selected = "Semua")
    })
    
    
    # ----------------------------------------------------------
    # Tabel perbandingan destinasi (tahun terpilih + filter)
    # ----------------------------------------------------------
    
    summary_tbl <- shiny::reactive({
      y <- tahun_ok()
      d <- dest_year_table(annual(), y)
      raw <- selected_data()
      
      if (length(input$category_filter) && input$category_filter != "Semua") {
        keys <- unique(dest_key(raw[raw$kategori %in% input$category_filter, ]))
        d <- d[d$key %in% keys, , drop = FALSE]
      }
      
      if (length(input$area_filter) && input$area_filter != "Semua") {
        d <- d[d$wilayah == input$area_filter, , drop = FALSE]
      }
      
      d$rank <- NA_integer_
      idx_lengkap <- which(d$lengkap & !is.na(d$total))
      if (length(idx_lengkap) > 0L) {
        d$rank[idx_lengkap] <- hitung_peringkat(
          d$total[idx_lengkap]
        )      }
      d$label <- dest_label(d)
      d[order(is.na(d$rank), d$rank, d$destinasi, d$wilayah), , drop = FALSE]
    })
    
    shiny::observeEvent(summary_tbl(), {
      d <- summary_tbl()
      lama <- shiny::isolate(input$destination_detail)
      
      shiny::updateSelectInput(
        session,
        "destination_detail",
        choices = stats::setNames(d$key, d$label),
        selected = if (length(lama) && lama %in% d$key) lama else utils::head(d$key, 1)
      )
    })
    
    output$overview <- shiny::renderText({
      d <- summary_tbl()
      paste0(
        fmt_number(nrow(d)), " destinasi | ",
        fmt_number(sum(d$lengkap)), " dengan data lengkap | ",
        fmt_number(sum(!d$lengkap)), " dengan sel kosong atau baris tidak lengkap"
      )
    })
    
    
    # ----------------------------------------------------------
    # Kartu ringkasan
    # ----------------------------------------------------------
    
    output$kartu <- shiny::renderUI({
      d <- summary_tbl()
      if (nrow(d) == 0L) return(NULL)
      
      lengkap <- d[d$lengkap & !is.na(d$total), , drop = FALSE]
      
      kartu_tinggi <- if (nrow(lengkap) == 0L) {
        kartu_angka(
          "Kunjungan tertinggi", "Tidak tersedia",
          "Belum ada destinasi dengan data lengkap", ikon = "arrow-up"
        )
      } else {
        tinggi <- lengkap[which.max(lengkap$total), , drop = FALSE]
        kartu_angka(
          "Kunjungan tertinggi", tinggi$destinasi[1],
          paste(fmt_number(tinggi$total[1]), "kunjungan"), ikon = "arrow-up"
        )
      }
      
      # Jika nilai terendah sama pada beberapa destinasi, tampilkan satu
      # nama utama dan jumlah destinasi lainnya. Hover menampilkan seluruh nama.
      kartu_rendah <- if (nrow(lengkap) == 0L) {
        kartu_angka(
          "Kunjungan terendah", "Tidak tersedia",
          "Belum ada destinasi dengan data lengkap", ikon = "arrow-down"
        )
      } else {
        rendah <- lengkap[lengkap$total == min(lengkap$total), , drop = FALSE]
        daftar_nama <- sort(unique(paste(rendah$destinasi, rendah$wilayah, sep = " — ")))
        label_utama <- sub(" — .*", "", daftar_nama[1])
        label_tambahan <- if (length(daftar_nama) > 1L) {
          paste0(" +", length(daftar_nama) - 1L)
        } else {
          ""
        }
        
        shiny::div(
          class = "kj-kartu",
          title = paste(daftar_nama, collapse = "\n"),
          `aria-label` = paste(daftar_nama, collapse = ", "),
          shiny::div(
            class = "kj-kartu-header",
            shiny::span(class = "kj-kartu-judul", "Kunjungan terendah"),
            shiny::span(class = "kj-kartu-ikon", shiny::icon("arrow-down"))
          ),
          shiny::tags$strong(
            class = "kj-kartu-nilai",
            title = paste(daftar_nama, collapse = "\n"),
            `aria-label` = paste(daftar_nama, collapse = ", "),
            paste0(label_utama, label_tambahan)
          ),
          shiny::tags$span(
            class = "kj-kartu-catatan",
            title = paste(daftar_nama, collapse = "\n"),
            paste(
              fmt_number(rendah$total[1]),
              "kunjungan · arahkan kursor untuk melihat daftar lengkap"
            )
          )
        )
      }
      
      shiny::div(
        class = "kj-kartu-baris tiga",
        kartu_angka(
          "Destinasi tercatat", fmt_number(nrow(d)),
          paste(sum(d$lengkap), "dengan data lengkap"), ikon = "map-marker-alt"
        ),
        kartu_tinggi,
        kartu_rendah
      )
    })
    
    # Grafik Top 10
    # ----------------------------------------------------------
    
    output$top_plot <- plotly::renderPlotly({
      d <- summary_tbl()
      d <- d[d$lengkap & !is.na(d$total), , drop = FALSE]
      
      if (nrow(d) == 0L) {
        return(grafik_kosong("Data destinasi belum tersedia"))
      }
      
      d$persen <- hitung_persentase(
        d$total,
        na.rm = FALSE
      )
      top <- utils::head(d[order(-d$total), , drop = FALSE], 10)
      kontribusi <- top$persen
      
      grafik_batang(
        label = factor(top$label, levels = rev(top$label)),
        total = top$total,
        mendatar = TRUE,
        hovertext = paste0(
          top$label, "<br>",
          angka_id(top$total), " kunjungan",
          ifelse(is.na(kontribusi), "", paste0("<br>", fmt_percent(kontribusi, 2), " dari total"))
        ),
        yaxis = list(automargin = TRUE)
      )
    })
    
    
    # ----------------------------------------------------------
    # Tabel perbandingan
    # ----------------------------------------------------------
    
    output$destination_table <- DT::renderDT({
      d <- summary_tbl()
      
      t <- data.frame(
        Peringkat = d$rank,
        Destinasi = d$destinasi,
        Kategori = d$kategori,
        Wilayah = d$wilayah,
        `Jumlah tercatat` = d$total,
        `Perubahan (%)` = d$growth,
        Status = d$status,
        check.names = FALSE
      )
      
      # Kolom perubahan hanya tampil jika ada tahun yang sebanding
      if (all(is.na(t[["Perubahan (%)"]]))) t[["Perubahan (%)"]] <- NULL
      
      tabel_pilih(
        t,
        int = c("Peringkat", "Jumlah tercatat"),
        pct = "Perubahan (%)",
        options = list(
          pageLength = 10,
          # Kotak cari bawaan DT dimatikan (dom tanpa "f"); pencarian
          # memakai kolom cari di bilah filter. Urutan tabel tetap
          # berdasarkan peringkat, jadi tanpa panah urut di header.
          dom = 't<"kj-tabel-foot"ip>',
          ordering = FALSE,
          search = list(search = shiny::isolate(kata_cari())),
          language = list(
            zeroRecords = "Tidak ada destinasi yang cocok"
          )
        )
      )
    })
    
    # Kolom cari di bilah filter diteruskan ke pencarian DataTables
    tabel_proxy <- DT::dataTableProxy("destination_table")
    
    shiny::observeEvent(input$table_search, {
      DT::updateSearch(tabel_proxy, keywords = list(global = kata_cari()))
    }, ignoreInit = TRUE)
    
    # Klik baris tabel membuka detail destinasi
    shiny::observeEvent(input$destination_table_rows_selected, {
      i <- input$destination_table_rows_selected
      d <- summary_tbl()
      
      if (length(i) == 1L && i <= nrow(d)) {
        shiny::updateSelectInput(session, "destination_detail", selected = d$key[i])
      }
    })
    
    
    # ----------------------------------------------------------
    # Detail destinasi terpilih
    # ----------------------------------------------------------
    
    selected <- shiny::reactive({
      d <- summary_tbl()
      kunci <- input$destination_detail
      if (!length(kunci) || !nzchar(kunci)) return(d[0, , drop = FALSE])
      d[d$key == kunci, , drop = FALSE]
    })
    
    detail_data <- shiny::reactive({
      s <- selected()
      d <- selected_data()
      if (nrow(s) == 0L) return(d[0, , drop = FALSE])
      d[dest_key(d) == s$key[1], , drop = FALSE]
    })
    
    monthly <- shiny::reactive(dest_monthly(detail_data()))
    
    history <- shiny::reactive({
      s <- selected()
      if (nrow(s) == 0L) return(annual()[0, , drop = FALSE])
      dest_history(annual(), s$key[1])
    })
    
    output$detail_cards <- shiny::renderUI({
      s <- selected()
      
      if (nrow(s) == 0L) {
        return(shiny::p(class = "kj-catatan", "Pilih destinasi untuk melihat detail."))
      }
      
      m <- monthly()
      st <- calc_descriptive(m$total)
      tinggi <- dest_bulan_ekstrem(m, max)
      rendah <- dest_bulan_ekstrem(m, min)
      
      shiny::div(
        class = "kj-kartu-baris tiga",
        style = "margin-top: 8px;",
        
        kartu_angka(
          "Total kunjungan",
          if (isTRUE(s$lengkap[1])) fmt_number(s$total[1]) else "Tidak tersedia",
          if (isTRUE(s$lengkap[1])) paste("Tahun", s$tahun[1]) else paste("Data belum lengkap:", s$status[1]),
          ikon = "users"
        ),
        
        kartu_angka(
          "Rata-rata bulanan", fmt_number(st$mean),
          paste("Dari", st$n, "bulan dengan total lengkap"), ikon = "chart-bar"
        ),
        
        kartu_angka(
          "Median bulanan", fmt_number(st$median, digits = 1),
          "Nilai tengah kunjungan bulanan", ikon = "chart-line"
        ),
        
        kartu_angka(
          "Standar deviasi", fmt_number(st$sd, digits = 1),
          "Variasi kunjungan antarbulan", ikon = "chart-bar"
        ),
        
        kartu_angka("Bulan tertinggi", tinggi$nilai, tinggi$catatan, ikon = "arrow-up"),
        
        kartu_angka("Bulan terendah", rendah$nilai, rendah$catatan, ikon = "arrow-down")
      )
    })
    
    output$detail_note <- shiny::renderText({
      s <- selected()
      if (nrow(s) == 0L) return("")
      
      paste0(
        "Total bulanan adalah penjumlahan WNI dan WNA pada bulan yang keduanya lengkap. ",
        "Statistik bulanan menggunakan bulan dengan total lengkap. Sel kosong tidak dianggap nol. ",
        "Perkembangan tahunan ditampilkan pada grafik dan tabel Perkembangan Antar Tahun; ",
        "persentase hanya tersedia jika kedua tahun lengkap dan cakupan datanya sama."
      )
    })
    
    output$detail_plot <- plotly::renderPlotly({
      m <- monthly()
      
      if (all(is.na(m$total))) {
        return(grafik_kosong("Data bulanan destinasi belum tersedia"))
      }
      
      grafik_garis_bulanan(m)
    })
    
    output$detail_table <- shiny::renderUI({
      m <- monthly()
      
      fmt <- function(x) vapply(x, fmt_number, character(1))
      
      tabel_kunjungan(data.frame(
        Bulan = unname(MONTH_LABELS[as.character(m$bulan)]),
        WNI = fmt(m$wni),
        WNA = fmt(m$wna),
        Total = fmt(m$total),
        Status = m$status,
        check.names = FALSE
      ))
    })
    
    output$detail_origin_plot <- plotly::renderPlotly({
      m <- monthly()
      
      if (all(is.na(c(m$wni, m$wna)))) {
        return(grafik_kosong("Data WNI dan WNA belum tersedia"))
      }
      
      df <- data.frame(
        bulan_num = rep(1:12, 2),
        asal = rep(c("WNI", "WNA"), each = 12),
        total = c(m$wni, m$wna)
      ) |>
        dplyr::group_by(.data$bulan_num) |>
        dplyr::mutate(
          persen = hitung_persentase(
            .data$total,
            na.rm = FALSE
          )
        ) |>
        dplyr::ungroup()
      
      grafik_batang_asal(df)
    })
    
    output$origin_summary <- shiny::renderText({
      m <- monthly()
      
      wni <- sum(m$wni, na.rm = TRUE)
      wna <- sum(m$wna, na.rm = TRUE)
      semua <- wni + wna
      
      if (anyNA(m$wni) || anyNA(m$wna) || semua <= 0) {
        return("Komposisi WNI dan WNA tidak dapat diringkas karena ada bulan yang belum lengkap.")
      }
      
      persen <- hitung_persentase(
        c(wni, wna),
        na.rm = FALSE
      )
      
      paste0(
        "WNI ", fmt_number(wni), " (",
        fmt_percent(persen[1], 2), ")",
        " \u00b7 WNA ", fmt_number(wna), " (",
        fmt_percent(persen[2], 2), ")"
      )
    })
    
    output$annual_plot <- plotly::renderPlotly({
      h <- history()
      h <- h[h$lengkap & !is.na(h$total), , drop = FALSE]
      
      if (nrow(h) < 2L) {
        return(grafik_kosong("Belum tersedia dua tahun dengan data destinasi lengkap"))
      }
      
      perubahan_hover <- vapply(h$growth, function(x) {
        if (length(x) == 0L || is.na(x)) "Belum tersedia" else fmt_perubahan(x)
      }, character(1))
      
      hover <- paste0(
        "Tahun ", h$tahun,
        "<br>Jumlah kunjungan: ", vapply(h$total, fmt_number, character(1)),
        "<br>Perkembangan dari tahun sebelumnya: ", perubahan_hover
      )
      
      tahun_pilih <- selected_year()
      warna_batang <- if (
        length(tahun_pilih) == 1L && !is.na(tahun_pilih)
      ) {
        ifelse(h$tahun == as.integer(tahun_pilih), WARNA$primary, WARNA$beige)
      } else {
        WARNA$primary
      }
      
      grafik_batang(
        label = as.character(h$tahun),
        total = h$total,
        warna = warna_batang,
        hovertext = hover,
        xaxis = list(type = "category")
      )
    })
    
    output$annual_table <- shiny::renderUI({
      h <- history()
      if (nrow(h) == 0L) return(NULL)
      
      total_tampil <- ifelse(h$lengkap, h$total, NA_real_)
      
      tabel_kunjungan(data.frame(
        Tahun = h$tahun,
        `Jumlah kunjungan` = vapply(total_tampil, fmt_number, character(1)),
        `Perkembangan (%)` = fmt_perubahan(h$growth),
        Status = h$status,
        check.names = FALSE
      ))
    })
    
    # ----------------------------------------------------------
    # Catatan data
    # ----------------------------------------------------------
    
    output$catatan_data <- shiny::renderText({
      d <- summary_tbl()
      raw <- selected_data()
      
      paste0(
        fmt_number(nrow(d)), " destinasi pada filter aktif; ",
        fmt_number(sum(!d$lengkap)), " di antaranya memiliki sel kosong atau baris tidak lengkap. ",
        "Sel kosong pada tahun terpilih: ", fmt_number(sum(is.na(raw$jumlah))),
        " (tidak dihitung sebagai nol). ",
        "Peringkat dan Top 10 hanya memakai destinasi dengan data lengkap. ",
        "Jumlah tercatat pada tabel destinasi yang belum lengkap tidak digunakan sebagai total final."
      )
    })
  })
}