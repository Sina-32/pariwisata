
destinasi_server <- function(id, data, selected_year) {
  shiny::moduleServer(id, function(input, output, session) {
    
    # ==========================================================
    # 1. DATA DAN FILTER
    # ==========================================================
    
    selected_data <- shiny::reactive({
      filter_year_data(data(), selected_year())
    })
    
    shiny::observeEvent(data(), {
      d <- data()
      
      categories <- sort(unique(
        stats::na.omit(as.character(d$kategori))
      ))
      
      areas <- sort(unique(
        stats::na.omit(as.character(d$kapanewon))
      ))
      
      shiny::updateSelectInput(
        session,
        "category_filter",
        choices = c("Semua", categories),
        selected = "Semua"
      )
      
      shiny::updateSelectInput(
        session,
        "area_filter",
        choices = c("Semua", areas),
        selected = "Semua"
      )
    }, ignoreInit = FALSE)
    
    filtered_data <- shiny::reactive({
      d <- selected_data()
      
      if (
        !is.null(input$category_filter) &&
        input$category_filter != "Semua"
      ) {
        d <- dplyr::filter(
          d,
          .data$kategori == input$category_filter
        )
      }
      
      if (
        !is.null(input$area_filter) &&
        input$area_filter != "Semua"
      ) {
        d <- dplyr::filter(
          d,
          .data$kapanewon == input$area_filter
        )
      }
      
      d
    })
    
    
    # ==========================================================
    # 2. RINGKASAN DESTINASI
    # ==========================================================
    
    destination_summary <- shiny::reactive({
      summary <- destination_totals(filtered_data())
      
      if (nrow(summary) > 0) {
        summary$id <- paste(
          summary$destinasi,
          summary$kategori,
          summary$kapanewon,
          sep = "|||"
        )
        
        summary$label <- paste(
          summary$destinasi,
          "—",
          summary$kategori,
          "—",
          summary$kapanewon
        )
      }
      
      summary
    })
    
    shiny::observeEvent(destination_summary(), {
      summary <- destination_summary()
      
      choices <- if (nrow(summary) == 0) {
        character(0)
      } else {
        stats::setNames(
          summary$id,
          summary$label
        )
      }
      
      shiny::updateSelectInput(
        session,
        "destination_detail",
        choices = choices,
        selected = if (length(choices)) {
          unname(choices[1])
        } else {
          character(0)
        }
      )
    }, ignoreInit = FALSE)
    
    
    # ==========================================================
    # 3. DESTINASI DENGAN DATA LENGKAP
    # ==========================================================
    
    complete_destinations <- shiny::reactive({
      destination_summary() |>
        dplyr::filter(
          .data$lengkap,
          !is.na(.data$total)
        ) |>
        dplyr::arrange(dplyr::desc(.data$total))
    })
    
    
    # ==========================================================
    # 4. GRAFIK TOP 10 DESTINASI
    # ==========================================================
    
    output$top_plot <- shiny::renderPlot({
      summary <- complete_destinations()
      
      if (nrow(summary) == 0) {
        return(
          ggplot2::ggplot() +
            ggplot2::labs(
              title = "Belum ada destinasi dengan data lengkap"
            ) +
            base_plot_theme()
        )
      }
      
      plot_top_destinations(summary)
    })
    
    
    # ==========================================================
    # 5. DESTINASI DENGAN KUNJUNGAN TERENDAH
    # ==========================================================
    
    output$lowest_destination <- shiny::renderUI({
      summary <- complete_destinations()
      
      if (nrow(summary) == 0) {
        return(
          shiny::p(
            "Belum dapat ditentukan karena tidak ada destinasi dengan data lengkap."
          )
        )
      }
      
      lowest <- summary |>
        dplyr::arrange(.data$total) |>
        dplyr::slice(1)
      
      shiny::tagList(
        shiny::h4(lowest$destinasi[1]),
        shiny::p(
          paste("Kategori:", lowest$kategori[1])
        ),
        shiny::p(
          paste("Kapanewon:", lowest$kapanewon[1])
        ),
        shiny::h3(fmt_number(lowest$total[1]))
      )
    })
    
    
    # ==========================================================
    # 6. TABEL PERBANDINGAN DAN PERINGKAT DESTINASI
    # ==========================================================
    
    output$destination_table <- DT::renderDT({
      summary <- destination_summary()
      
      if (nrow(summary) == 0) {
        return(
          DT::datatable(
            data.frame(
              Pesan = "Tidak ada destinasi untuk filter yang dipilih."
            ),
            rownames = FALSE
          )
        )
      }
      
      # Peringkat hanya untuk destinasi dengan data lengkap.
      ranked_rows <- which(
        summary$lengkap & !is.na(summary$total)
      )
      
      summary$Peringkat <- NA_integer_
      
      if (length(ranked_rows) > 0) {
        summary$Peringkat[ranked_rows] <-
          dplyr::dense_rank(
            dplyr::desc(summary$total[ranked_rows])
          )
      }
      
      # Menentukan status kualitas data.
      summary <- summary |>
        dplyr::mutate(
          Status = dplyr::if_else(
            .data$lengkap,
            "Lengkap",
            "Perlu diperiksa"
          )
        ) |>
        dplyr::arrange(
          is.na(.data$Peringkat),
          .data$Peringkat
        ) |>
        dplyr::select(
          Peringkat,
          Destinasi = destinasi,
          Kategori = kategori,
          Kapanewon = kapanewon,
          `Jumlah tercatat` = total,
          `Nilai kosong` = nilai_kosong,
          Status
        )
      
      DT::datatable(
        summary,
        rownames = FALSE,
        filter = "top",
        options = list(
          pageLength = 10,
          scrollX = TRUE
        )
      )
    })
    
    
    # ==========================================================
    # 7. MEMILIH DESTINASI UNTUK MELIHAT DETAIL
    # ==========================================================
    
    selected_destination <- shiny::reactive({
      summary <- destination_summary()
      
      if (
        nrow(summary) == 0 ||
        is.null(input$destination_detail) ||
        input$destination_detail == ""
      ) {
        return(NULL)
      }
      
      summary[
        summary$id == input$destination_detail,
        ,
        drop = FALSE
      ]
    })
    
    
    # ==========================================================
    # 8. DATA DESTINASI TERPILIH
    # ==========================================================
    
    detail_data <- shiny::reactive({
      selected <- selected_destination()
      
      if (is.null(selected) || nrow(selected) == 0) {
        return(filtered_data()[0, , drop = FALSE])
      }
      
      d <- filtered_data()
      
      dplyr::filter(
        d,
        .data$destinasi == selected$destinasi[1],
        .data$kategori == selected$kategori[1],
        .data$kapanewon == selected$kapanewon[1]
      )
    })
    
    
    # ==========================================================
    # 9. RINGKASAN KUNJUNGAN BULANAN DESTINASI
    # ==========================================================
    
    detail_monthly <- shiny::reactive({
      d <- detail_data()
      
      if (nrow(d) == 0) {
        return(tibble::tibble(
          bulan = factor(MONTHS_ID, levels = MONTHS_ID),
          bulan_num = 1:12,
          total = NA_real_,
          nilai_kosong = NA_integer_
        ))
      }
      
      d |>
        dplyr::group_by(
          .data$bulan,
          .data$bulan_num
        ) |>
        dplyr::summarise(
          total = safe_sum(.data$jumlah),
          nilai_kosong = sum(is.na(.data$jumlah)),
          .groups = "drop"
        ) |>
        dplyr::right_join(
          tibble::tibble(
            bulan = factor(MONTHS_ID, levels = MONTHS_ID),
            bulan_num = 1:12
          ),
          by = c("bulan", "bulan_num")
        ) |>
        dplyr::arrange(.data$bulan_num)
    })
    
    
    # ==========================================================
    # DATA KUNJUNGAN WNI DAN WNA PER BULAN
    # ==========================================================
    
    detail_origin_monthly <- shiny::reactive({
      
      d <- detail_data()
      
      if (nrow(d) == 0) {
        return(
          tibble::tibble(
            bulan_num = integer(),
            total = double(),
            asal = character()
          )
        )
      }
      
      d |>
        dplyr::filter(
          .data$asal %in% c("WNI", "WNA")
        ) |>
        dplyr::group_by(
          .data$bulan_num,
          .data$asal
        ) |>
        dplyr::summarise(
          total = safe_sum(.data$jumlah),
          .groups = "drop"
        ) |>
        tidyr::complete(
          bulan_num = 1:12,
          asal = c("WNI", "WNA")
        ) |>
        dplyr::arrange(
          .data$bulan_num,
          .data$asal
        )
    })
    
    # ==========================================================
    # 10. KARTU STATISTIK DETAIL DESTINASI
    # ==========================================================
    
    output$detail_stats <- shiny::renderUI({
      
      monthly <- detail_monthly()
      
      # Mengambil bulan dengan nilai kunjungan yang tersedia.
      available <- monthly |>
        dplyr::filter(
          !is.na(.data$total),
          is.finite(.data$total),
          .data$nilai_kosong == 0
        )
      
      if (nrow(available) == 0) {
        return(
          shiny::p(
            "Pilih destinasi yang memiliki data kunjungan untuk melihat statistik."
          )
        )
      }
      
      # Statistik deskriptif kunjungan bulanan.
      stats <- calc_descriptive(available$total)
      
      # Bulan dengan kunjungan tertinggi.
      highest <- available[
        which.max(available$total),
        ,
        drop = FALSE
      ]
      
      # Bulan dengan kunjungan terendah.
      lowest <- available[
        which.min(available$total),
        ,
        drop = FALSE
      ]
      
      # Mengubah singkatan bulan menjadi nama bulan Indonesia.
      highest_month <- unname(
        MONTH_LABELS[as.character(highest$bulan)]
      )
      
      lowest_month <- unname(
        MONTH_LABELS[as.character(lowest$bulan)]
      )
      
      shiny::tagList(
        
        # Baris pertama kartu statistik.
        shiny::fluidRow(
          
          shiny::column(
            4,
            shiny::wellPanel(
              shiny::h5("Total Kunjungan Tercatat"),
              shiny::h3(
                fmt_number(safe_sum(available$total))
              )
            )
          ),
          
          shiny::column(
            4,
            shiny::wellPanel(
              shiny::h5("Rata-rata Bulanan"),
              shiny::h3(
                fmt_number(stats$mean)
              )
            )
          ),
          
          shiny::column(
            4,
            shiny::wellPanel(
              shiny::h5("Median Bulanan"),
              shiny::h3(
                fmt_number(stats$median)
              )
            )
          )
        ),
        
        # Baris kedua kartu statistik.
        shiny::fluidRow(
          
          shiny::column(
            4,
            shiny::wellPanel(
              shiny::h5("Standar Deviasi"),
              shiny::h3(
                fmt_number(stats$sd)
              )
            )
          ),
          
          shiny::column(
            4,
            shiny::wellPanel(
              shiny::h5("Kunjungan Tertinggi"),
              shiny::h3(highest_month),
              shiny::p(
                fmt_number(highest$total)
              )
            )
          ),
          
          shiny::column(
            4,
            shiny::wellPanel(
              shiny::h5("Kunjungan Terendah"),
              shiny::h3(lowest_month),
              shiny::p(
                fmt_number(lowest$total)
              )
            )
          )
        ),
        
        shiny::p(
          paste0(
            "Statistik dihitung berdasarkan ",
            nrow(available),
            " dari 12 bulan yang memiliki nilai kunjungan."
          )
        )
      )
    })
    
    
    # ==========================================================
    # 11. GRAFIK PERKEMBANGAN KUNJUNGAN BULANAN
    # ==========================================================
    
    output$detail_plot <- shiny::renderPlot({
      monthly <- detail_monthly()
      
      if (all(is.na(monthly$total))) {
        return(
          ggplot2::ggplot() +
            ggplot2::labs(
              title = "Pilih destinasi untuk melihat detail bulanan"
            ) +
            base_plot_theme()
        )
      }
      
      plot_monthly_trend(
        monthly,
        "Kunjungan bulanan destinasi terpilih"
      )
    })
    
    
    # ==========================================================
    # GRAFIK PERBANDINGAN WNI DAN WNA
    # ==========================================================
    
    output$detail_origin_plot <- shiny::renderPlot({
      
      monthly <- detail_origin_monthly()
      
      if (
        nrow(monthly) == 0 ||
        all(is.na(monthly$total))
      ) {
        return(
          ggplot2::ggplot() +
            ggplot2::labs(
              title = "Data WNI dan WNA belum tersedia"
            ) +
            base_plot_theme()
        )
      }
      
      plot_profile_monthly(monthly)
    })
    
    
    # ==========================================================
    # 12. TABEL DETAIL KUNJUNGAN BULANAN
    # ==========================================================
    
    output$detail_table <- DT::renderDT({
      monthly <- detail_monthly()
      
      result <- data.frame(
        Bulan = as.character(monthly$bulan),
        `Jumlah tercatat` = monthly$total,
        `Nilai kosong` = monthly$nilai_kosong,
        check.names = FALSE
      )
      
      DT::datatable(
        result,
        rownames = FALSE,
        options = list(
          dom = "t",
          ordering = FALSE
        )
      )
    })
    
    
    # ==========================================================
    # 13. CATATAN DETAIL KUNJUNGAN
    # ==========================================================
    
    output$detail_note <- shiny::renderText({
      d <- detail_data()
      
      if (nrow(d) == 0) {
        return("Belum ada detail destinasi untuk ditampilkan.")
      }
      
      missing <- sum(is.na(d$jumlah))
      
      if (missing > 0) {
        return(
          paste0(
            "Grafik menggunakan nilai yang tersedia; terdapat ",
            fmt_number(missing),
            " nilai kosong."
          )
        )
      }
      
      "Seluruh nilai bulanan untuk destinasi terpilih tersedia."
    })
    
    
    # ==========================================================
    # 14. CATATAN KUALITAS DATA
    # ==========================================================
    
    output$quality_note <- shiny::renderText(
      quality_note(selected_data())
    )
    
  })
}
