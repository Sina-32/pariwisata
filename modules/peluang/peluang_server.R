# ============================================================
# PELUANG PENGEMBANGAN - SERVER (Anggota 3)
#
# Memakai fungsi bersama dari aplikasi:
#   helpers.R            : fmt_number, fmt_percent, fmt_perubahan,
#                          safe_sum, filter_year_data, angka_id
#   statistics.R         : calc_descriptive
#   components.R         : kartu_angka
#   visualization.R      : grafik_batang, grafik_kosong, tata_grafik,
#                          WARNA, UKURAN
# dan fungsi destinasi dari destinasi_server.R:
#   dest_annual, dest_year_table, dest_monthly, dest_key,
#   dest_label, dest_bulan_ekstrem, tabel_pilih
#
# Data dinormalisasi secara lokal menjadi kolom "wilayah" oleh
# normalisasi_data_wilayah() dari modul Destinasi. Modul anggota lain tidak diubah.
# ============================================================


# ------------------------------------------------------------
# Fungsi hitung
# ------------------------------------------------------------

# Ringkasan per objek (wilayah / kategori / destinasi) pada satu tahun.
# Kolom: obj, n (destinasi unik), total, persen, kosong, growth,
#        kategori, wilayah, status.
# Ringkasan kelompok untuk Peluang. Fungsi ini bekerja pada kolom
# "wilayah" lokal dan menandai total tidak tersedia
# jika ada sel kosong, baris kurang, atau duplikasi pada kombinasi bulanan.
pel_ringkasan_tahun <- function(data, y, g) {
  kosong <- tibble::tibble(
    obj = character(), n = integer(), total = double(),
    total_tercatat = double(), kosong = integer(),
    lengkap = logical(), cakupan_objek = character(),
    cakupan_bulan = character()
  )

  d <- normalisasi_data_wilayah(data)
  if (is.null(d) || nrow(d) == 0L) return(kosong)

  d <- d[!is.na(d$tahun) & d$tahun == as.integer(y), , drop = FALSE]
  if (nrow(d) == 0L) return(kosong)

  d <- d[
    !is.na(d[[g]]) & trimws(as.character(d[[g]])) != "" &
      !is.na(d$destinasi) & trimws(as.character(d$destinasi)) != "" &
      !is.na(d$wilayah) & trimws(as.character(d$wilayah)) != "",
    , drop = FALSE
  ]
  if (nrow(d) == 0L) return(kosong)

  per_destinasi_kategori <- d |>
    dplyr::group_by(.data$destinasi, .data$wilayah, .data$kategori) |>
    dplyr::summarise(
      n_baris = dplyr::n(),
      n_kombinasi = dplyr::n_distinct(paste(.data$bulan_num, .data$asal, sep = "|||")),
      n_kosong = sum(is.na(.data$jumlah)),
      kombinasi_valid = isTRUE(all(
        !is.na(.data$kategori) & trimws(as.character(.data$kategori)) != "" &
          !is.na(.data$bulan_num) & .data$bulan_num %in% 1:12 &
          !is.na(.data$asal) & .data$asal %in% c("WNI", "WNA")
      )),
      total_tercatat = safe_sum(.data$jumlah),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      lengkap = .data$n_baris == 24L &
        .data$n_kombinasi == 24L &
        .data$n_kosong == 0L &
        .data$kombinasi_valid
    )

  hasil <- per_destinasi_kategori |>
    dplyr::mutate(kunci_destinasi = paste(.data$destinasi, .data$wilayah, sep = "|||")) |>
    dplyr::group_by(.data[[g]]) |>
    dplyr::summarise(
      obj = as.character(dplyr::first(.data[[g]])),
      n = dplyr::n_distinct(.data$kunci_destinasi),
      lengkap = all(.data$lengkap),
      total_tercatat = if (any(.data$n_baris <= 0L)) NA_real_ else safe_sum(.data$total_tercatat),
      total = if (all(.data$lengkap)) safe_sum(.data$total_tercatat) else NA_real_,
      kosong = sum(.data$n_kosong),
      cakupan_objek = paste(sort(unique(paste(
        .data$kunci_destinasi, .data$kategori, sep = "|||"
      ))), collapse = ";"),
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(.data$total))

  bulan <- d |>
    dplyr::group_by(.data[[g]]) |>
    dplyr::summarise(
      cakupan_bulan = paste(sort(unique(stats::na.omit(.data$bulan_num))), collapse = ","),
      .groups = "drop"
    )

  hasil |>
    dplyr::left_join(bulan, by = stats::setNames(g, g)) |>
    dplyr::select(
      .data$obj, .data$n, .data$total, .data$total_tercatat,
      .data$kosong, .data$lengkap, .data$cakupan_objek, .data$cakupan_bulan
    )
}

# Perubahan kelompok dihitung hanya jika kedua tahun lengkap dan
# kumpulan destinasi-kategori serta bulan pengamatannya sama.
pel_growth_kelompok <- function(data, g, y) {
  sekarang <- pel_ringkasan_tahun(data, y, g)
  sebelumnya <- pel_ringkasan_tahun(data, as.integer(y) - 1L, g)

  sekarang$growth <- NA_real_
  if (nrow(sekarang) == 0L || nrow(sebelumnya) == 0L) return(sekarang)

  idx <- match(sekarang$obj, sebelumnya$obj)
  ada <- !is.na(idx)
  ok <- rep(FALSE, nrow(sekarang))
  ok[ada] <- sekarang$lengkap[ada] &
    sebelumnya$lengkap[idx[ada]] &
    sekarang$cakupan_objek[ada] == sebelumnya$cakupan_objek[idx[ada]] &
    sekarang$cakupan_bulan[ada] == sebelumnya$cakupan_bulan[idx[ada]] &
    !is.na(sebelumnya$total[idx[ada]]) &
    sebelumnya$total[idx[ada]] > 0
  ok[is.na(ok)] <- FALSE

  sekarang$growth[ok] <- 100 * (
    sekarang$total[ok] - sebelumnya$total[idx[ok]]
  ) / sebelumnya$total[idx[ok]]
  sekarang
}

# Ringkasan per objek pada tahun terpilih.
pel_grup <- function(data, a, y, g) {
  d <- normalisasi_data_wilayah(data)

  if (g == "destinasi") {
    t <- dest_year_table(a, y)
    if (nrow(t) == 0L) return(NULL)

    t <- t[order(is.na(t$total), -t$total), , drop = FALSE]
    valid_total <- t$total[t$lengkap & !is.na(t$total)]
    semua_lengkap <- all(t$lengkap)
    persen <- rep(NA_real_, nrow(t))
    if (semua_lengkap && length(valid_total) > 0L && sum(valid_total) > 0) {
      persen <- 100 * t$total / sum(valid_total)
    }

    return(list(
      tabel = tibble::tibble(
        obj = dest_label(t),
        n = 1L,
        total = ifelse(t$lengkap, t$total, NA_real_),
        persen = persen,
        kosong = t$n_kosong,
        growth = t$growth,
        kategori = t$kategori,
        wilayah = t$wilayah,
        status = t$status
      ),
      catatan = paste(
        "Total dan peringkat destinasi hanya ditampilkan jika seluruh kombinasi",
        "bulan dan asal wisatawan lengkap serta tidak terduplikasi."
      )
    ))
  }

  t <- pel_growth_kelompok(d, g, y)
  if (nrow(t) == 0L) return(NULL)

  t$persen <- NA_real_
  if (all(t$lengkap) && all(!is.na(t$total)) && sum(t$total) > 0) {
    t$persen <- 100 * t$total / sum(t$total)
  }

  t$kategori <- NA_character_
  t$wilayah <- NA_character_
  t$status <- ifelse(
    t$lengkap,
    "Lengkap",
    paste0("Tidak lengkap; sel kosong: ", t$kosong,
           " atau kombinasi bulan/asal belum lengkap")
  )

  list(
    tabel = tibble::tibble(
      obj = t$obj,
      n = t$n,
      total = t$total,
      persen = t$persen,
      kosong = t$kosong,
      growth = t$growth,
      kategori = t$kategori,
      wilayah = t$wilayah,
      status = t$status
    ),
    catatan = paste(
      "Total, kontribusi, dan perubahan hanya dihitung jika data tiap destinasi",
      "lengkap serta cakupan bulan dan destinasi pada dua tahun sebanding."
    )
  )
}

# Indikasi singkat berdasarkan angka tabel (bukan penilaian kelayakan).
pel_indikasi <- function(t, g) {
  if (nrow(t) == 0L) return(character())

  rata <- ifelse(!is.na(t$total) & t$n > 0, t$total / t$n, NA_real_)
  med_n <- if (length(t$n) > 0L) stats::median(t$n, na.rm = TRUE) else NA_real_
  rata_valid <- rata[!is.na(rata) & is.finite(rata)]
  med_rata <- if (length(rata_valid) > 0L) stats::median(rata_valid) else NA_real_
  total_valid <- t$total[!is.na(t$total) & is.finite(t$total)]
  maks <- if (length(total_valid) > 0L) max(total_valid) else NA_real_

  vapply(seq_len(nrow(t)), function(i) {
    z <- c(
      if (!is.na(t$growth[i]) && t$growth[i] > 0) "Kunjungan meningkat",
      if (!is.na(t$growth[i]) && t$growth[i] < 0) "Kunjungan menurun",
      if (g != "destinasi" && !is.na(med_n) && t$n[i] < med_n) "Jumlah destinasi relatif sedikit",
      if (g != "destinasi" && !is.na(rata[i]) && !is.na(med_rata) &&
          rata[i] > med_rata) "Rata-rata kunjungan per destinasi di atas median",
      if (!is.na(t$total[i]) && !is.na(maks) && t$total[i] == maks) "Kunjungan tertinggi",
      if (!isTRUE(t$status[i] == "Lengkap") && !is.na(t$status[i])) "Data belum lengkap; indikator kunjungan dibatasi"
    )
    if (length(z) == 0L) "Tidak ada indikasi khusus" else paste(z, collapse = "; ")
  }, character(1))
}

# Statistik pembanding satu wilayah / kategori pada satu tahun.
# exclude = kunci destinasi yang dikeluarkan (untuk usulan destinasi lama).
pel_stats <- function(raw, kolom, obj, exclude = NULL) {
  raw <- normalisasi_data_wilayah(raw)
  if (is.null(raw) || nrow(raw) == 0L) {
    return(list(n = 0L, total = NA_real_, mean = NA_real_, kosong = 0L, lengkap = FALSE))
  }

  x <- raw[!is.na(raw[[kolom]]) & raw[[kolom]] == obj, , drop = FALSE]

  if (!is.null(exclude) && length(exclude) == 1L && !is.na(exclude) && nzchar(exclude)) {
    x <- x[dest_key(x) != exclude, , drop = FALSE]
  }

  if (nrow(x) == 0L) {
    return(list(n = 0L, total = NA_real_, mean = NA_real_, kosong = 0L, lengkap = FALSE))
  }

  per_destinasi_kategori <- x |>
    dplyr::group_by(.data$destinasi, .data$wilayah, .data$kategori) |>
    dplyr::summarise(
      n_baris = dplyr::n(),
      n_kombinasi = dplyr::n_distinct(paste(.data$bulan_num, .data$asal, sep = "|||")),
      n_kosong = sum(is.na(.data$jumlah)),
      kombinasi_valid = isTRUE(all(
        !is.na(.data$kategori) & trimws(as.character(.data$kategori)) != "" &
          !is.na(.data$bulan_num) & .data$bulan_num %in% 1:12 &
          !is.na(.data$asal) & .data$asal %in% c("WNI", "WNA")
      )),
      total = safe_sum(.data$jumlah),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      lengkap = .data$n_baris == 24L & .data$n_kombinasi == 24L &
        .data$n_kosong == 0L & .data$kombinasi_valid
    )

  n <- dplyr::n_distinct(paste(x$destinasi, x$wilayah, sep = "|||"))
  lengkap <- nrow(per_destinasi_kategori) > 0L && all(per_destinasi_kategori$lengkap)
  total <- if (lengkap) safe_sum(per_destinasi_kategori$total) else NA_real_

  list(
    n = n,
    total = total,
    mean = if (n > 0L && !is.na(total)) total / n else NA_real_,
    kosong = sum(is.na(x$jumlah)),
    lengkap = lengkap
  )
}

# Grafik garis beberapa seri per tahun (gaya grafik global).
pel_grafik_garis <- function(df) {
  
  warna <- c(
    "Destinasi" = WARNA$primary,
    "Wilayah" = WARNA$primary,
    "Kategori" = WARNA$gold,
    "Rata-rata destinasi lain di wilayah" = WARNA$secondary,
    "Rata-rata destinasi lain di kategori" = WARNA$gold
  )
  
  p <- plotly::plot_ly()
  
  for (s in unique(df$seri)) {
    x <- df[df$seri == s, , drop = FALSE]
    w <- if (s %in% names(warna)) unname(warna[s]) else WARNA$brown
    
    p <- plotly::add_trace(
      p,
      x = as.character(x$tahun),
      y = x$total,
      type = "scatter",
      mode = "lines+markers",
      name = s,
      line = list(color = w, width = UKURAN$line_width),
      marker = list(color = w, size = UKURAN$point_size),
      hovertext = paste0(s, "<br>Tahun ", x$tahun, "<br>", angka_id(x$total), " kunjungan"),
      hoverinfo = "text"
    )
  }
  
  tata_grafik(p, xaxis = list(type = "category"))
}


# ------------------------------------------------------------
# Server
# ------------------------------------------------------------

peluang_server <- function(id, data, selected_year) {
  shiny::moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    data_wilayah <- shiny::reactive(normalisasi_data_wilayah(data()))
    a <- shiny::reactive(dest_annual(data_wilayah()))
    
    year <- shiny::reactive({
      y <- selected_year()
      shiny::req(length(y) == 1L, !is.na(y))
      as.integer(y)
    })
    
    d_tahun <- shiny::reactive(filter_year_data(data_wilayah(), year()))
    
    
    # ==========================================================
    # A. ANALISIS PELUANG
    # ==========================================================
    
    grup <- shiny::reactive({
      shiny::req(input$group)
      pel_grup(data_wilayah(), a(), year(), input$group)
    })
    
    tabel_ind <- shiny::reactive({
      g <- grup()
      shiny::req(!is.null(g))
      t <- g$tabel
      t$ind <- pel_indikasi(t, input$group)
      t
    })
    
    nama_objek <- function(g) {
      switch(
        g,
        wilayah = "wilayah",
        kategori = "kategori wisata",
        destinasi = "destinasi"
      )
    }
    
    output$overview <- shiny::renderUI({
      t <- tabel_ind()
      
      shiny::div(
        class = "kj-kartu-baris",
        
        kartu_angka("Tahun analisis", year(), "Mengikuti pilihan tahun global", ikon = "chart-line"),
        
        kartu_angka(
          "Objek tercatat", fmt_number(nrow(t)),
          paste("Jumlah", nama_objek(input$group), "pada tahun analisis"),
          ikon = "map-marker-alt"
        ),
        
        kartu_angka(
          "Kunjungan meningkat", fmt_number(sum(t$growth > 0, na.rm = TRUE)),
          "Objek dengan perubahan positif", ikon = "arrow-up"
        ),
        
        kartu_angka(
          "Kunjungan menurun", fmt_number(sum(t$growth < 0, na.rm = TRUE)),
          "Objek dengan perubahan negatif", ikon = "arrow-down"
        )
      )
    })
    
    output$grafik <- plotly::renderPlotly({
      t <- tabel_ind()
      t <- t[!is.na(t$total), , drop = FALSE]
      
      if (nrow(t) == 0L) {
        return(grafik_kosong("Data untuk grafik belum tersedia"))
      }
      
      if (input$group == "destinasi") {
        top <- utils::head(t[order(-t$total), , drop = FALSE], 10)
        
        return(
          grafik_batang(
            label = factor(top$obj, levels = rev(top$obj)),
            total = top$total,
            mendatar = TRUE,
            yaxis = list(automargin = TRUE)
          )
        )
      }
      
      plotly::plot_ly(
        x = t$n,
        y = t$total,
        type = "scatter",
        mode = "markers+text",
        text = t$obj,
        textposition = "top center",
        textfont = list(size = UKURAN$chart_axis),
        cliponaxis = FALSE,
        marker = list(color = WARNA$primary, size = UKURAN$point_size + 3),
        hovertext = paste0(
          t$obj, "<br>", t$n, " destinasi<br>",
          angka_id(t$total), " kunjungan"
        ),
        hoverinfo = "text"
      ) |>
        tata_grafik(
          xaxis = list(
            title = list(
              text = "Jumlah destinasi tercatat",
              font = list(size = UKURAN$chart_axis),
              standoff = 20
            ),
            tickformat = ",d",
            rangemode = "tozero"
          )
        )
    })
    
    output$opportunities <- DT::renderDT({
      t <- tabel_ind()
      g <- input$group
      
      if (g == "destinasi") {
        df <- data.frame(
          `Objek analisis` = t$obj,
          Kategori = t$kategori,
          `Total kunjungan` = t$total,
          `Kontribusi (%)` = t$persen,
          `Perubahan (%)` = t$growth,
          Indikasi = t$ind,
          check.names = FALSE
        )
      } else {
        df <- data.frame(
          `Objek analisis` = t$obj,
          `Jumlah destinasi` = t$n,
          `Total kunjungan` = t$total,
          `Rata-rata per destinasi` = ifelse(t$n > 0, t$total / t$n, NA_real_),
          `Kontribusi (%)` = t$persen,
          `Perubahan (%)` = t$growth,
          Indikasi = t$ind,
          check.names = FALSE
        )
      }
      
      # Kolom perubahan hanya tampil jika ada tahun yang sebanding
      if (all(is.na(df[["Perubahan (%)"]]))) df[["Perubahan (%)"]] <- NULL
      
      tabel_pilih(
        df,
        int = c("Jumlah destinasi", "Total kunjungan", "Rata-rata per destinasi"),
        pct = "Perubahan (%)",
        share = "Kontribusi (%)",
        options = list(
          pageLength = 10,
          scrollX = TRUE,
          order = list(),
          language = list(zeroRecords = "Tidak ada data")
        )
      )
    })
    
    output$group_detail <- shiny::renderUI({
      t <- tabel_ind()
      i <- input$opportunities_rows_selected
      
      if (length(i) != 1L || i > nrow(t)) {
        return(
          shiny::p(
            class = "kj-catatan",
            style = "margin-top: 12px;",
            "Pilih satu baris pada tabel untuk melihat angka dasar indikasi."
          )
        )
      }
      
      x <- t[i, , drop = FALSE]
      
      growth_nilai <- if (is.na(x$growth)) "Tidak tersedia" else fmt_perubahan(x$growth)
      
      kartu <- if (input$group == "destinasi") {
        list(
          kartu_angka(
            "Total kunjungan",
            fmt_number(x$total),
            if (isTRUE(t$lengkap[i])) "Data destinasi lengkap" else "Tidak dihitung sebagai total final karena data belum lengkap",
            ikon = "users"
          ),
          kartu_angka("Kategori", x$kategori, NULL, ikon = "layer-group"),
          kartu_angka("Wilayah", x$wilayah, NULL, ikon = "map-marker-alt"),
          kartu_angka("Perubahan", growth_nilai, "Dibanding tahun sebelumnya", ikon = "chart-line"),
          kartu_angka("Status data", x$status, NULL, ikon = "chart-bar")
        )
      } else {
        list(
          kartu_angka("Total kunjungan", fmt_number(x$total), "Jumlah seluruh destinasi", ikon = "users"),
          kartu_angka("Jumlah destinasi", fmt_number(x$n), "Nama destinasi + wilayah yang unik", ikon = "map-marker-alt"),
          kartu_angka(
            "Rata-rata per destinasi",
            fmt_number(if (x$n > 0) x$total / x$n else NA_real_),
            "Total kunjungan dibagi jumlah destinasi",
            ikon = "chart-bar"
          ),
          kartu_angka("Perubahan", growth_nilai, "Dibanding tahun sebelumnya", ikon = "chart-line"),
          kartu_angka("Status data", x$status, "Total hanya dihitung saat data lengkap", ikon = "chart-bar"),
          kartu_angka("Sel kosong", fmt_number(x$kosong), "Tidak dihitung sebagai nol", ikon = "chart-bar")
        )
      }
      
      shiny::tagList(
        shiny::p(
          style = "margin: 16px 0 8px; font-weight: 600;",
          paste("Angka dasar:", x$obj)
        ),
        shiny::div(class = "kj-kartu-baris", kartu)
      )
    })
    
    output$catatan_peluang <- shiny::renderText({
      g <- grup()
      
      paste(c(
        paste0(
          "Sel kosong pada tahun ", year(), ": ",
          fmt_number(sum(is.na(d_tahun()$jumlah))),
          " (tidak dihitung sebagai nol)."
        ),
        if (!is.null(g) && nzchar(g$catatan)) g$catatan
      ), collapse = " ")
    })
    
    
    # ==========================================================
    # B. USULAN PENGEMBANGAN
    # ==========================================================
    
    # Daftar destinasi pada tahun analisis (untuk usulan destinasi lama)
    current_dest <- shiny::reactive(dest_year_table(a(), year()))
    
    output$proposal_fields <- shiny::renderUI({
      s <- current_dest()
      
      if (identical(input$type, "lama")) {
        shiny::tagList(
          shiny::selectInput(
            ns("target"),
            "Destinasi terkait",
            choices = stats::setNames(s$key, dest_label(s)),
            width = "100%"
          ),
          shiny::uiOutput(ns("target_info"))
        )
      } else {
        d <- d_tahun()
        
        shiny::fluidRow(
          shiny::column(
            6,
            shiny::selectInput(
              ns("area"),
              "Wilayah",
              choices = sort(unique(stats::na.omit(d$wilayah))),
              width = "100%"
            )
          ),
          shiny::column(
            6,
            shiny::selectInput(
              ns("category"),
              "Kategori wisata",
              choices = sort(unique(stats::na.omit(as.character(d$kategori)))),
              width = "100%"
            )
          )
        )
      }
    })
    
    # Wilayah dan kategori diambil otomatis dari destinasi terkait
    output$target_info <- shiny::renderUI({
      shiny::req(input$target)
      s <- current_dest()
      x <- s[s$key == input$target, , drop = FALSE]
      shiny::req(nrow(x) == 1L)
      
      shiny::fluidRow(
        shiny::column(
          6,
          shiny::selectInput(
            ns("area_lama"),
            "Wilayah",
            choices = x$wilayah,
            width = "100%"
          )
        ),
        shiny::column(
          6,
          shiny::selectInput(
            ns("category_lama"),
            "Kategori wisata",
            choices = strsplit(x$kategori, " / ", fixed = TRUE)[[1]],
            width = "100%"
          )
        )
      )
    })
    
    # Penyimpanan lokal: satu file RDS per usulan, sehingga usulan
    # tidak hilang ketika sesi aplikasi berakhir.
    store <- file.path("data", "usulan")
    tick <- shiny::reactiveVal(0L)
    
    proposals <- shiny::reactive({
      tick()
      
      files <- list.files(store, pattern = "^usulan-.*[.]rds$", full.names = TRUE)
      
      z <- lapply(files, function(f) {
        tryCatch(readRDS(f), error = function(e) NULL)
      })
      
      d <- dplyr::bind_rows(z)
      if (nrow(d) > 0L) {
        d <- normalisasi_data_wilayah(d)
      }
      
      if (nrow(d) > 0L && "dibuat" %in% names(d)) {
        d <- d[order(d$dibuat, decreasing = TRUE, na.last = TRUE), , drop = FALSE]
      }
      
      d
    })
    
    shiny::observeEvent(input$save, {
      nm <- trimws(input$name)
      desc <- trimws(input$description)
      
      if (length(nm) != 1L || length(desc) != 1L || !nzchar(nm) || !nzchar(desc)) {
        shiny::showNotification("Isi nama dan deskripsi usulan.", type = "error")
        return()
      }
      
      target <- ""
      
      if (identical(input$type, "lama")) {
        s <- current_dest()
        x <- s[s$key == input$target, , drop = FALSE]
        
        if (nrow(x) != 1L) {
          shiny::showNotification("Pilih destinasi terkait.", type = "error")
          return()
        }
        
        target <- x$key
        area <- x$wilayah
        cat <- input$category_lama
      } else {
        area <- input$area
        cat <- input$category
      }
      
      if (length(area) != 1L || length(cat) != 1L || !nzchar(area) || !nzchar(cat)) {
        shiny::showNotification("Pilih wilayah dan kategori.", type = "error")
        return()
      }
      
      ok <- tryCatch({
        dir.create(store, recursive = TRUE, showWarnings = FALSE)
        f <- tempfile("usulan-", tmpdir = store, fileext = ".rds")
        
        saveRDS(
          tibble::tibble(
            nama = nm,
            jenis = input$type,
            wilayah = area,
            kategori = cat,
            target = target,
            deskripsi = desc,
            tahun = year(),
            dibuat = Sys.time()
          ),
          f
        )
        TRUE
      }, error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error")
        FALSE
      })
      
      if (ok) {
        tick(tick() + 1L)
        shiny::updateTextInput(session, "name", value = "")
        shiny::updateTextAreaInput(session, "description", value = "")
        shiny::showNotification("Usulan tersimpan.")
      }
    })
    
    output$proposals <- DT::renderDT({
      d <- proposals()
      
      if (nrow(d) == 0L) {
        return(
          tabel_interaktif(
            data.frame(Keterangan = "Belum ada usulan"),
            options = list(dom = "t")
          )
        )
      }
      
      tabel_pilih(
        data.frame(
          `Nama usulan` = d$nama,
          `Jenis usulan` = ifelse(d$jenis == "baru", "Destinasi baru", "Pengembangan destinasi lama"),
          Wilayah = d$wilayah,
          `Kategori wisata` = d$kategori,
          `Destinasi terkait` = ifelse(
            nzchar(d$target),
            sub("|||", " \u2014 ", d$target, fixed = TRUE),
            "\u2014"
          ),
          check.names = FALSE
        ),
        options = list(pageLength = 5, scrollX = TRUE)
      )
    })
    
    chosen <- shiny::reactive({
      d <- proposals()
      i <- input$proposals_rows_selected
      
      if (nrow(d) == 0L || length(i) != 1L || i > nrow(d)) return(NULL)
      
      d[i, , drop = FALSE]
    })
    
    output$proposal_detail <- shiny::renderUI({
      p <- chosen()
      
      if (is.null(p)) {
        return(
          shiny::p(
            class = "kj-catatan",
            "Pilih satu usulan pada daftar untuk melihat detail dan statistik pembanding."
          )
        )
      }
      
      y <- p$tahun[1]
      raw <- data_wilayah()
      raw <- raw[raw$tahun == y, , drop = FALSE]
      
      lama <- identical(p$jenis[1], "lama")
      ex <- if (lama) p$target[1] else NULL
      
      w <- pel_stats(raw, "wilayah", p$wilayah[1], ex)
      k <- pel_stats(raw, "kategori", p$kategori[1], ex)
      
      perubahan <- function(g, obj) {
        if (g == "destinasi") return("Tidak tersedia")
        ch <- pel_growth_kelompok(data_wilayah(), g, y)
        v <- ch$growth[match(obj, ch$obj)]
        if (length(v) == 0L || is.na(v)) "Tidak tersedia" else fmt_perubahan(v)
      }
      
      kartu <- if (lama) {
        tab <- dest_year_table(a(), y)
        s <- tab[tab$key == p$target[1], , drop = FALSE]
        raw_d <- raw[dest_key(raw) == p$target[1], , drop = FALSE]
        m <- dest_monthly(raw_d)
        st <- calc_descriptive(m$total)
        tinggi <- dest_bulan_ekstrem(m, max)
        rendah <- dest_bulan_ekstrem(m, min)
        tab_valid <- tab[tab$lengkap & !is.na(tab$total), , drop = FALSE]
        tab_valid <- tab_valid[order(-tab_valid$total, tab_valid$destinasi, tab_valid$wilayah), , drop = FALSE]
        tab_valid$peringkat <- dplyr::min_rank(dplyr::desc(tab_valid$total))
        peringkat <- tab_valid$peringkat[match(p$target[1], tab_valid$key)]
        if (length(peringkat) == 0L || is.na(peringkat)) peringkat <- NA_integer_
        
        growth <- if (nrow(s) == 1L && isTRUE(s$lengkap[1]) && !is.na(s$growth[1])) fmt_perubahan(s$growth[1]) else "Tidak tersedia"
        total_destinasi <- if (nrow(s) == 1L && isTRUE(s$lengkap[1])) s$total[1] else NA_real_
        total_wni <- if (all(!is.na(m$wni))) safe_sum(m$wni) else NA_real_
        total_wna <- if (all(!is.na(m$wna))) safe_sum(m$wna) else NA_real_
        
        list(
          shiny::div(
            class = "kj-kartu-baris",
            kartu_angka(
              "Total kunjungan", fmt_number(total_destinasi),
              if (isTRUE(s$lengkap[1])) paste("Tahun", y) else "Data destinasi belum lengkap",
              ikon = "users"
            ),
            kartu_angka("Rata-rata bulanan", fmt_number(st$mean), paste("Dari", st$n, "bulan tercatat"), ikon = "chart-bar"),
            kartu_angka("Bulan tertinggi", tinggi$nilai, tinggi$catatan, ikon = "arrow-up"),
            kartu_angka("Bulan terendah", rendah$nilai, rendah$catatan, ikon = "arrow-down"),
            kartu_angka("Kunjungan WNI", fmt_number(total_wni), NULL, ikon = "users"),
            kartu_angka("Kunjungan WNA", fmt_number(total_wna), NULL, ikon = "users"),
            kartu_angka("Perubahan tahunan", growth, paste("Dibanding", y - 1L), ikon = "chart-line"),
            kartu_angka(
              "Peringkat",
              if (is.na(peringkat)) "Tidak tersedia" else paste(peringkat, "dari", nrow(tab_valid)),
              "Berdasarkan total kunjungan", ikon = "chart-line"
            )
          ),
          shiny::p(
            style = "margin: 16px 0 8px; font-weight: 600;",
            "Perbandingan dengan destinasi lain"
          ),
          shiny::div(
            class = "kj-kartu-baris",
            kartu_angka("Destinasi lain di wilayah", fmt_number(w$n), p$wilayah[1], ikon = "map-marker-alt"),
            kartu_angka("Rata-rata destinasi lain di wilayah", fmt_number(w$mean), "Total dibagi jumlah destinasi", ikon = "chart-bar"),
            kartu_angka("Destinasi lain di kategori", fmt_number(k$n), p$kategori[1], ikon = "layer-group"),
            kartu_angka("Rata-rata destinasi lain di kategori", fmt_number(k$mean), "Total dibagi jumlah destinasi", ikon = "chart-bar")
          )
        )
      } else {
        list(
          shiny::div(
            class = "kj-kartu-baris",
            kartu_angka("Destinasi di wilayah", fmt_number(w$n), p$wilayah[1], ikon = "map-marker-alt"),
            kartu_angka("Total kunjungan wilayah", fmt_number(w$total), paste("Tahun", y), ikon = "users"),
            kartu_angka("Rata-rata per destinasi (wilayah)", fmt_number(w$mean), "Total dibagi jumlah destinasi", ikon = "chart-bar"),
            kartu_angka("Perubahan wilayah", perubahan("wilayah", p$wilayah[1]), paste("Dibanding", y - 1L), ikon = "chart-line"),
            kartu_angka("Destinasi di kategori", fmt_number(k$n), p$kategori[1], ikon = "layer-group"),
            kartu_angka("Total kunjungan kategori", fmt_number(k$total), paste("Tahun", y), ikon = "users"),
            kartu_angka("Rata-rata per destinasi (kategori)", fmt_number(k$mean), "Total dibagi jumlah destinasi", ikon = "chart-bar"),
            kartu_angka("Perubahan kategori", perubahan("kategori", p$kategori[1]), paste("Dibanding", y - 1L), ikon = "chart-line")
          )
        )
      }
      
      shiny::tagList(
        shiny::p(style = "font-weight: 600; font-size: 16px; margin-bottom: 4px;", p$nama[1]),
        shiny::p(p$deskripsi[1]),
        shiny::p(
          class = "kj-catatan",
          paste(
            if (lama) "Pengembangan destinasi lama" else "Destinasi baru",
            paste("Tahun data:", y),
            paste("Wilayah:", p$wilayah[1]),
            paste("Kategori:", p$kategori[1]),
            if (lama) paste("Destinasi terkait:", sub("|||", " \u2014 ", p$target[1], fixed = TRUE)),
            sep = " \u00b7 "
          )
        ),
        kartu,
        shiny::p(
          class = "kj-catatan",
          if (lama) {
            paste(
              "Angka wilayah dan kategori mengecualikan destinasi yang sedang diusulkan.",
              "Sel kosong tidak dianggap nol."
            )
          } else {
            paste(
              "Angka di atas adalah data pembanding dari destinasi yang sudah tercatat,",
              "bukan prediksi kunjungan destinasi baru."
            )
          }
        )
      )
    })
    
    output$history_plot <- plotly::renderPlotly({
      p <- chosen()
      
      if (is.null(p)) {
        return(grafik_kosong("Pilih usulan untuk melihat grafik"))
      }
      
      raw <- data_wilayah()
      a_all <- a()
      lama <- identical(p$jenis[1], "lama")
      
      df <- dplyr::bind_rows(lapply(sort(unique(raw$tahun)), function(y) {
        r <- raw[raw$tahun == y, , drop = FALSE]
        
        if (lama) {
          x <- a_all[a_all$tahun == y & a_all$key == p$target[1], , drop = FALSE]
          
          tibble::tibble(
            tahun = y,
            seri = c(
              "Destinasi",
              "Rata-rata destinasi lain di wilayah",
              "Rata-rata destinasi lain di kategori"
            ),
            total = c(
              if (nrow(x) && isTRUE(x$lengkap[1])) x$total[1] else NA_real_,
              pel_stats(r, "wilayah", p$wilayah[1], p$target[1])$mean,
              pel_stats(r, "kategori", p$kategori[1], p$target[1])$mean
            )
          )
        } else {
          tibble::tibble(
            tahun = y,
            seri = c("Wilayah", "Kategori"),
            total = c(
              pel_stats(r, "wilayah", p$wilayah[1])$total,
              pel_stats(r, "kategori", p$kategori[1])$total
            )
          )
        }
      }))
      
      df <- df[!is.na(df$total), , drop = FALSE]
      
      if (length(unique(df$tahun)) < 2L) {
        return(grafik_kosong("Belum tersedia data dua tahun untuk grafik"))
      }
      
      pel_grafik_garis(df)
    })
  })
}
