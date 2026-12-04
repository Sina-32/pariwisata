# Statistik khusus modul destinasi. Identitas: nama + kapanewon.
# Kombinasi ganda tidak dijumlahkan tanpa konfirmasi sumber.
dest_cells <- function(d) {
  grid <- expand.grid(
    bulan_num = 1:12,
    asal = c("WNI", "WNA"),
    stringsAsFactors = FALSE
  )

  grid$total <- vapply(seq_len(nrow(grid)), function(i) {
    x <- d$jumlah[which(d$bulan_num == grid$bulan_num[i] & d$asal == grid$asal[i])]
    if (length(x) == 1L && is.finite(x) && x >= 0) as.numeric(x) else NA_real_
  }, numeric(1))

  grid
}

dest_annual <- function(d) {
  d |>
    dplyr::group_by(tahun, destinasi, kapanewon) |>
    dplyr::group_modify(function(x, key) {
      cells <- dest_cells(x)
      cats <- sort(unique(as.character(x$kategori[!is.na(x$kategori)])))
      valid <- nrow(x) == 24L && all(!is.na(cells$total)) && length(cats) == 1L
      tibble::tibble(
        kategori = paste(cats, collapse = " / "),
        total = if (valid) sum(cells$total) else NA_real_,
        lengkap = valid,
        status = if (length(cats) != 1L) "Kategori ambigu" else if (valid) "Lengkap" else "Tidak lengkap / ganda"
      )
    }) |>
    dplyr::ungroup()
}

dest_growth <- function(current, previous) {
  ifelse(!is.na(current) & !is.na(previous) & previous > 0,
         100 * (current - previous) / previous, NA_real_)
}

destinasi_server <- function(id, data, selected_year) {
  shiny::moduleServer(id, function(input, output, session) {

    annual <- shiny::reactive(dest_annual(data()))
    selected_data <- shiny::reactive(filter_year_data(data(), selected_year()))

    fmt_growth <- function(x) {
      ifelse(
        is.na(x),
        "—",
        paste0(
          ifelse(x > 0, "+", ""),
          scales::label_number(accuracy = 0.01, big.mark = ".", decimal.mark = ",")(x),
          "%"
        )
      )
    }

    short_labels <- function(x, max_n = 3) {
      x <- unique(stats::na.omit(as.character(x)))
      if (length(x) <= max_n) return(x)
      c(x[seq_len(max_n)], paste0("+", length(x) - max_n, " lainnya"))
    }

    month_value_subtitle <- function(months, number_value = NULL) {
      months <- unique(stats::na.omit(as.character(months)))
      if (!length(months)) {
        return(list(value = "—", subtitle = if (is.null(number_value)) NULL else fmt_number(number_value)))
      }
      if (length(months) == 1L) {
        return(list(value = months[1], subtitle = if (is.null(number_value)) NULL else fmt_number(number_value)))
      }
      list(
        value = paste(length(months), "bulan"),
        subtitle = paste(months, collapse = ", ")
      )
    }

    card <- function(label, value, subtitle = NULL, extra_class = "") {
      shiny::column(
        4,
        shiny::div(
          class = paste("stat-card", extra_class),
          shiny::div(class = "stat-label", label),
          shiny::div(class = "stat-value", value),
          shiny::div(class = "stat-subtitle", subtitle)
        )
      )
    }

    empty_plot <- function(msg) {
      ggplot2::ggplot() +
        ggplot2::labs(title = msg) +
        base_plot_theme()
    }

    shiny::observeEvent(selected_data(), {
      d <- selected_data()
      for (pair in list(c("category_filter", "kategori"), c("area_filter", "kapanewon"))) {
        choices <- c("Semua", sort(unique(stats::na.omit(as.character(d[[pair[2]]])))))
        old <- shiny::isolate(input[[pair[1]]])
        shiny::updateSelectInput(
          session, pair[1],
          choices = choices,
          selected = if (length(old) && old %in% choices) old else "Semua"
        )
      }
    })

    summary <- shiny::reactive({
      a <- annual()
      y <- selected_year()
      shiny::req(length(y) == 1L, !is.na(y))

      d <- a |>
        dplyr::filter(tahun == y)

      prev <- a |>
        dplyr::filter(tahun == y - 1L) |>
        dplyr::select(destinasi, kapanewon, previous = total)

      d <- dplyr::left_join(d, prev, by = c("destinasi", "kapanewon"))
      d$growth <- dest_growth(d$total, d$previous)

      if (length(input$category_filter) && input$category_filter != "Semua") {
        keys <- selected_data() |>
          dplyr::filter(kategori == input$category_filter) |>
          dplyr::distinct(destinasi, kapanewon)
        d <- dplyr::semi_join(d, keys, by = c("destinasi", "kapanewon"))
      }

      if (length(input$area_filter) && input$area_filter != "Semua") {
        d <- d |>
          dplyr::filter(kapanewon == input$area_filter)
      }

      d$rank <- dplyr::min_rank(dplyr::desc(d$total))
      d$id <- paste(d$destinasi, d$kapanewon, sep = "|||")
      d$label <- paste(d$destinasi, "—", d$kapanewon)
      d |>
        dplyr::arrange(is.na(rank), rank, destinasi, kapanewon)
    })

    shiny::observeEvent(summary(), {
      d <- summary()
      old <- shiny::isolate(input$destination_detail)
      shiny::updateSelectInput(
        session,
        "destination_detail",
        choices = stats::setNames(d$id, d$label),
        selected = if (length(old) && old %in% d$id) old else utils::head(d$id, 1)
      )
    })

    output$overview <- shiny::renderText({
      d <- summary()
      paste0(nrow(d), " destinasi | ", sum(d$lengkap), " lengkap | ", sum(!d$lengkap), " belum dapat diperingkat")
    })

    output$top_plot <- shiny::renderPlot({
      all_complete <- summary() |>
        dplyr::filter(lengkap)
      d <- all_complete |>
        utils::head(10)

      if (!nrow(d)) return(empty_plot("Tidak ada data lengkap"))

      total_all <- sum(all_complete$total, na.rm = TRUE)
      d$share <- if (is.finite(total_all) && total_all > 0) d$total / total_all else NA_real_
      d$label <- factor(d$label, levels = rev(d$label))
      d$label_text <- paste0(
        scales::label_number(big.mark = ".", decimal.mark = ",")(d$total),
        " • ",
        scales::label_percent(accuracy = 0.1, decimal.mark = ",")(d$share)
      )

      ggplot2::ggplot(d, ggplot2::aes(label, total)) +
        ggplot2::geom_col(fill = "#795548", width = 0.68) +
        ggplot2::geom_text(
          ggplot2::aes(label = label_text),
          hjust = -0.05,
          size = 3.2,
          color = "#49382B"
        ) +
        ggplot2::coord_flip(clip = "off") +
        ggplot2::scale_y_continuous(
          labels = scales::label_number(big.mark = ".", decimal.mark = ","),
          expand = ggplot2::expansion(mult = c(0, 0.22))
        ) +
        ggplot2::labs(x = NULL, y = "Jumlah kunjungan") +
        base_plot_theme()
    })

    output$lowest_destination <- shiny::renderUI({
      d <- summary() |>
        dplyr::filter(lengkap)
      if (!nrow(d)) return(shiny::p("Tidak ada data lengkap."))

      low <- d[d$total == min(d$total), , drop = FALSE]
      names_short <- short_labels(low$label, max_n = 3)

      shiny::tagList(
        shiny::div(class = "lowest-value", fmt_number(low$total[1])),
        shiny::div(class = "lowest-meta", paste(nrow(low), "destinasi memiliki nilai terendah")),
        shiny::div(class = "lowest-names", paste(names_short, collapse = " • ")),
        shiny::div(
          class = "dest-note",
          "Hanya menghitung destinasi dengan data tahunan lengkap."
        )
      )
    })

    output$destination_table <- DT::renderDT({
      d <- summary()
      t <- data.frame(
        Peringkat = ifelse(is.na(d$rank), "—", as.character(d$rank)),
        Destinasi = d$destinasi,
        Kategori = d$kategori,
        Kapanewon = d$kapanewon,
        `Total Kunjungan` = ifelse(is.na(d$total), "—", scales::label_number(big.mark = ".", decimal.mark = ",")(d$total)),
        `Growth (%)` = fmt_growth(d$growth),
        Status = d$status,
        check.names = FALSE
      )

      DT::datatable(
        t,
        rownames = FALSE,
        selection = "single",
        class = "display compact stripe hover",
        options = list(
          pageLength = 10,
          pagingType = "simple_numbers",
          scrollX = TRUE,
          autoWidth = TRUE,
          order = list(list(0, "asc")),
          language = list(
            search = "Cari:",
            zeroRecords = "Tidak ada destinasi",
            lengthMenu = "Tampilkan _MENU_ data"
          )
        )
      )
    })

    shiny::observeEvent(input$destination_table_rows_selected, {
      i <- input$destination_table_rows_selected
      d <- summary()
      if (length(i) == 1L && i <= nrow(d)) {
        shiny::updateSelectInput(session, "destination_detail", selected = d$id[i])
      }
    })

    selected <- shiny::reactive({
      d <- summary()
      if (!length(input$destination_detail)) return(d[0, ])
      d[d$id == input$destination_detail, , drop = FALSE]
    })

    detail_data <- shiny::reactive({
      s <- selected()
      d <- selected_data()
      if (!nrow(s)) return(d[0, ])
      d |>
        dplyr::filter(destinasi == s$destinasi[1], kapanewon == s$kapanewon[1])
    })

    cells <- shiny::reactive(dest_cells(detail_data()))

    monthly <- shiny::reactive({
      d <- cells()
      wni <- d$total[d$asal == "WNI"]
      wna <- d$total[d$asal == "WNA"]
      tibble::tibble(
        bulan_num = 1:12,
        bulan = factor(MONTHS_ID, levels = MONTHS_ID),
        wni = wni,
        wna = wna,
        total = ifelse(is.na(wni) | is.na(wna), NA_real_, wni + wna)
      )
    })

    output$detail_stats <- shiny::renderUI({
      s <- selected()
      if (!nrow(s)) return(shiny::p("Pilih destinasi."))

      m <- monthly()
      valid <- m[!is.na(m$total), , drop = FALSE]
      st <- calc_descriptive(valid$total)

      high_months <- if (nrow(valid)) {
        unname(MONTH_LABELS[as.character(valid$bulan[valid$total == max(valid$total)])])
      } else character()
      low_months <- if (nrow(valid)) {
        unname(MONTH_LABELS[as.character(valid$bulan[valid$total == min(valid$total)])])
      } else character()

      high_display <- month_value_subtitle(high_months, if (nrow(valid)) max(valid$total) else NULL)
      low_display <- month_value_subtitle(low_months, if (nrow(valid)) min(valid$total) else NULL)

      shiny::tagList(
        shiny::fluidRow(
          class = "dest-stats-row",
          card("Total tahunan", ifelse(is.na(s$total), "—", fmt_number(s$total))),
          card("Mean bulanan", ifelse(is.na(st$mean), "—", fmt_number(st$mean, 1))),
          card("Median bulanan", ifelse(is.na(st$median), "—", fmt_number(st$median, 1))),
          card("Standar deviasi", ifelse(is.na(st$sd), "—", fmt_number(st$sd, 1))),
          card("Bulan tertinggi", high_display$value, high_display$subtitle, "is-text is-compact"),
          card("Bulan terendah", low_display$value, low_display$subtitle, "is-text is-compact"),
          card("Growth tahunan", fmt_growth(s$growth), paste("vs", s$tahun - 1), "is-compact"),
          card("Bulan lengkap", paste0(nrow(valid), "/12"), NULL, "is-compact"),
          card("Jumlah bulan dianalisis", as.character(st$n), NULL, "is-compact")
        ),
        shiny::div(
          class = "dest-note",
          "Statistik bulanan dihitung dari bulan yang memiliki data WNI dan WNA valid."
        )
      )
    })

    output$detail_plot <- shiny::renderPlot({
      m <- monthly()
      if (all(is.na(m$total))) return(empty_plot("Tidak ada bulan lengkap"))
      plot_monthly_trend(m, "Kunjungan bulanan (bulan lengkap)")
    })

    output$detail_origin_plot <- shiny::renderPlot({
      d <- cells()
      if (all(is.na(d$total))) return(empty_plot("Data WNI/WNA tidak tersedia"))
      ggplot2::ggplot(d, ggplot2::aes(bulan_num, total, fill = asal)) +
        ggplot2::geom_col(position = "dodge", na.rm = TRUE) +
        ggplot2::scale_x_continuous(breaks = 1:12, labels = MONTHS_ID) +
        ggplot2::scale_fill_manual(values = c(WNI = "#795548", WNA = "#C9A66B")) +
        ggplot2::scale_y_continuous(labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +
        ggplot2::labs(x = NULL, y = "Kunjungan", fill = "Asal") +
        base_plot_theme()
    })

    output$origin_summary <- shiny::renderText({
      m <- monthly()
      m <- m[!is.na(m$total), , drop = FALSE]
      if (!nrow(m)) return("Komposisi tidak tersedia.")

      a <- sum(m$wni)
      b <- sum(m$wna)
      total_ab <- a + b
      p_wni <- if (total_ab > 0) a / total_ab else NA_real_
      p_wna <- if (total_ab > 0) b / total_ab else NA_real_

      paste0(
        nrow(m), " bulan lengkap · WNI ", fmt_number(a),
        " (", scales::label_percent(accuracy = 0.01, decimal.mark = ",")(p_wni), ")",
        " · WNA ", fmt_number(b),
        " (", scales::label_percent(accuracy = 0.01, decimal.mark = ",")(p_wna), ")"
      )
    })

    history <- shiny::reactive({
      s <- selected()
      a <- annual()
      if (!nrow(s)) return(a[0, ])
      a |>
        dplyr::filter(destinasi == s$destinasi[1], kapanewon == s$kapanewon[1]) |>
        dplyr::arrange(tahun)
    })

    output$annual_display <- shiny::renderUI({
      d <- history()
      if (!nrow(d)) return(shiny::p("Pilih destinasi."))

      valid <- d[!is.na(d$total), , drop = FALSE]
      if (nrow(valid) < 2L) {
        if (nrow(valid) == 1L) {
          return(
            shiny::div(
              class = "dest-note",
              shiny::div(style = "font-weight:600;", paste("Total kunjungan", valid$tahun[1])),
              shiny::div(style = "font-size:26px;font-weight:700;margin:6px 0;", fmt_number(valid$total[1])),
              shiny::p("Baru ada satu tahun lengkap, jadi growth belum dapat dibandingkan.", style = "margin:0;")
            )
          )
        }
        return(shiny::div(class = "dest-note", "Belum ada total tahunan lengkap yang dapat dibandingkan."))
      }

      shiny::plotOutput(session$ns("annual_plot"), height = "280px")
    })

    output$annual_plot <- shiny::renderPlot({
      d <- history()
      shiny::req(sum(!is.na(d$total)) >= 2L)

      ggplot2::ggplot(d, ggplot2::aes(factor(tahun), total)) +
        ggplot2::geom_col(fill = "#795548", width = 0.45, na.rm = TRUE) +
        ggplot2::geom_text(
          ggplot2::aes(label = ifelse(is.na(total), "", scales::label_number(big.mark = ".", decimal.mark = ",")(total))),
          vjust = -0.45,
          size = 3.4,
          na.rm = TRUE
        ) +
        ggplot2::scale_x_discrete(drop = FALSE) +
        ggplot2::scale_y_continuous(
          labels = scales::label_number(big.mark = ".", decimal.mark = ","),
          expand = ggplot2::expansion(mult = c(0, 0.15))
        ) +
        ggplot2::labs(x = NULL, y = "Kunjungan") +
        base_plot_theme()
    })

    output$annual_table <- DT::renderDT({
      d <- history()
      prev <- d$total[match(d$tahun - 1, d$tahun)]
      growth <- dest_growth(d$total, prev)
      t <- data.frame(
        Tahun = d$tahun,
        Kategori = d$kategori,
        `Total Kunjungan` = ifelse(is.na(d$total), "—", scales::label_number(big.mark = ".", decimal.mark = ",")(d$total)),
        `Growth (%)` = fmt_growth(growth),
        Status = d$status,
        check.names = FALSE
      )
      DT::datatable(
        t,
        rownames = FALSE,
        selection = "none",
        filter = "none",
        class = "compact stripe",
        options = list(dom = "t", ordering = FALSE, scrollX = TRUE)
      )
    })

    output$detail_table <- DT::renderDT({
      m <- monthly()
      t <- data.frame(
        Bulan = as.character(m$bulan),
        WNI = m$wni,
        WNA = m$wna,
        Total = m$total,
        Status = ifelse(is.na(m$total), "Tidak lengkap", "Lengkap")
      )
      DT::datatable(
        t,
        rownames = FALSE,
        options = list(dom = "t", ordering = FALSE)
      ) |>
        DT::formatRound(c("WNI", "WNA", "Total"), 0, mark = ".", dec.mark = ",")
    })

    output$detail_note <- shiny::renderText({
      s <- selected()
      if (!nrow(s)) return("Pilih destinasi.")
      paste0(
        "Status data: ", s$status,
        ". Nilai kosong tidak dianggap nol. Growth hanya dihitung jika tahun sebelumnya lengkap dan totalnya positif."
      )
    })

    output$quality_note <- shiny::renderText({
      d <- summary()
      paste0(
        nrow(d), " destinasi pada filter aktif; ",
        sum(!d$lengkap), " di antaranya belum lengkap atau ambigu. ",
        "Peringkat hanya memakai total tahunan lengkap."
      )
    })
  })
}
