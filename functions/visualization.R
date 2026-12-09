
# ============================================================
# FUNGSI VISUALISASI BERSAMA
# Semua grafik memakai data yang telah difilter modul.
# ============================================================


# ============================================================
# STANDAR DESAIN GRAFIK
# ============================================================

APP_FONT <- "Lato"

JUDUL_SUMBU_DEFAULT <- "Jumlah kunjungan tercatat"

WARNA <- list(
  primary     = "#5B2C12",
  secondary   = "#8E5B3A",
  success     = "#5E7A4B",
  muted       = "#77706B",
  card        = "#FFFFFF",
  description = "#5C524B",
  title       = "#3E1E0C",
  grid        = "#EEEEEE",
  axis        = "#4A3426",
  gold        = "#C8963E",
  brown       = "#44210D",
  beige       = "#D9C3A5",
  dark_gold   = "#A8742A"
)

UKURAN <- list(
  chart_text        = 12,
  chart_axis        = 11,
  chart_title       = 13,
  chart_tooltip     = 13,
  panel_description = 14,
  line_width        = 2.5,
  point_size        = 9
)

PALET_UTAMA <- unlist(WARNA[c(
  "primary", "gold", "success", "secondary",
  "dark_gold", "beige", "brown", "title"
)], use.names = FALSE)

# ============================================================
# 1. TEMA DASAR GRAFIK
# ============================================================


base_plot_theme <- function() {
  
  ggplot2::theme_minimal(
    base_size = UKURAN$chart_text
  ) +
    
    ggplot2::theme(
      
      text = ggplot2::element_text(
        color = WARNA$axis
      ),
      
      plot.title = ggplot2::element_text(
        face = "bold",
        size = UKURAN$chart_title
      ),
      
      plot.subtitle = ggplot2::element_text(
        color = WARNA$muted
      ),
      
      axis.title = ggplot2::element_text(
        color = WARNA$axis,
        size = UKURAN$chart_axis
      ),
      
      axis.text = ggplot2::element_text(
        size = UKURAN$chart_text
      ),
      
      panel.grid.major = ggplot2::element_line(
        color = WARNA$grid
      ),
      
      panel.grid.minor = ggplot2::element_blank(),
      
      legend.position = "bottom",
      legend.justification = "center",
      
      legend.text = ggplot2::element_text(
        size = UKURAN$chart_text
      )
    )
}

# ============================================================
# 2. GRAFIK TREN KUNJUNGAN BULANAN
# ============================================================

plot_monthly_trend <- function(
    monthly,
    title = "Tren kunjungan bulanan"
) {
  
  ggplot2::ggplot(
    monthly,
    ggplot2::aes(
      x = .data$bulan_num,
      y = .data$total,
      group = 1
    )
  ) +
    
    ggplot2::geom_line(
      color = WARNA$primary,
      linewidth = 1
    ) +
    
    ggplot2::geom_point(
      color = WARNA$primary,
      size = 2.5
    ) +
    
    ggplot2::scale_x_continuous(
      breaks = 1:12,
      labels = MONTHS_ID
    ) +
    
    ggplot2::scale_y_continuous(
      labels = scales::label_number(
        big.mark = ".",
        decimal.mark = ","
      ),
      breaks = scales::breaks_pretty(n = 8)
    ) +
    
    ggplot2::labs(
      title = title,
      x = NULL,
      y = "Jumlah kunjungan tercatat"
    ) +
    
    base_plot_theme()
}


# ============================================================
# 3. GRAFIK DESTINASI DENGAN KUNJUNGAN TERTINGGI
# ============================================================

plot_top_destinations <- function(
    data,
    title = "10 destinasi dengan kunjungan tertinggi"
) {
  
  if (nrow(data) == 0) {
    return(
      ggplot2::ggplot() +
        ggplot2::labs(
          title = "Belum ada data lengkap"
        ) +
        base_plot_theme()
    )
  }
  
  data <- data |>
    dplyr::slice_max(
      order_by = .data$total,
      n = 10,
      with_ties = FALSE
    ) |>
    dplyr::mutate(
      label = factor(
        .data$destinasi,
        levels = rev(.data$destinasi)
      )
    )
  
  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = .data$label,
      y = .data$total
    )
  ) +
    
    ggplot2::geom_col(
      fill = WARNA$primary,
      width = if (nrow(data) <= 3) 0.30 else 0.72
    ) +
    
    ggplot2::coord_flip() +
    
    ggplot2::scale_y_continuous(
      labels = scales::label_number(
        big.mark = ".",
        decimal.mark = ","
      ),
      breaks = scales::breaks_pretty(n = 8)
    ) +
    
    ggplot2::labs(
      title = title,
      x = NULL,
      y = "Jumlah kunjungan tercatat"
    ) +
    
    base_plot_theme()
}

# ============================================================
# 4. GRAFIK PROFIL WISATAWAN BULANAN
# ============================================================

plot_profile_monthly <- function(data) {
  
  if (nrow(data) == 0) {
    return(
      ggplot2::ggplot() +
        ggplot2::labs(
          title = "Data profil wisatawan belum tersedia"
        ) +
        base_plot_theme()
    )
  }
  
  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = .data$bulan_num,
      y = .data$total,
      fill = .data$asal
    )
  ) +
    
    ggplot2::geom_col(
      width = if (
        length(unique(data$bulan_num)) <= 3
      ) 0.30 else 0.90
    ) +
    
    ggplot2::scale_x_continuous(
      breaks = 1:12,
      labels = MONTHS_ID
    ) +
    
    ggplot2::scale_y_continuous(
      labels = scales::label_number(
        big.mark = ".",
        decimal.mark = ","
      ),
      breaks = scales::breaks_pretty(n = 8)
    ) +
    
    ggplot2::scale_fill_manual(
      values = c(
        "WNI" = WARNA$primary,
        "WNA" = WARNA$gold
      )
    ) +
    
    ggplot2::labs(
      title = "Komposisi WNI dan WNA setiap bulan",
      x = NULL,
      y = "Jumlah kunjungan tercatat",
      fill = "Kelompok"
    ) +
    
    base_plot_theme()
}

# ============================================================
# 5. GRAFIK DONUT
# ============================================================

plot_donut <- function(
    data,
    label_col = "kelompok",
    title = "Komposisi kunjungan"
) {
  
  if (nrow(data) == 0 || all(is.na(data$total))) {
    return(
      ggplot2::ggplot() +
        ggplot2::labs(
          title = "Data belum tersedia"
        ) +
        base_plot_theme()
    )
  }
  
  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = 2,
      y = .data$total,
      fill = .data[[label_col]]
    )
  ) +
    
    ggplot2::geom_col(
      width = 0.9,
      color = WARNA$card
    ) +
    
    ggplot2::coord_polar(
      theta = "y"
    ) +
    
    ggplot2::xlim(
      0.5,
      2.5
    ) +
    
    ggplot2::scale_fill_manual(
      values = PALET_UTAMA
    ) +
    
    ggplot2::labs(
      title = title,
      fill = NULL
    ) +
    
    ggplot2::theme_void(
      base_size = UKURAN$chart_text
    ) +
    
    ggplot2::theme(
      
      plot.title = ggplot2::element_text(
        face = "bold",
        size = UKURAN$chart_title
      ),
      
      legend.position = "bottom",
      
      legend.justification = "center",
      
      legend.text = ggplot2::element_text(
        size = UKURAN$chart_text
      )
    )
}

# ============================================================
# TEMPLATE VISUALISASI PLOTLY
# ============================================================
tata_grafik <- function(
    p,
    xaxis = list(),
    yaxis = list(),
    mendatar = FALSE,
    judul_sumbu = JUDUL_SUMBU_DEFAULT
) {
  
  sumbu_angka <- list(
    title = list(
      text = judul_sumbu,
      font = list(size = UKURAN$chart_axis),
      standoff = 20
    ),
    tickformat = ",d",
    tickmode = "auto",
    nticks = 9,
    automargin = TRUE
  )
  
  sumbu_x <- list(
    title = "",
    fixedrange = TRUE,
    tickfont = list(size = UKURAN$chart_text)
  )
  
  sumbu_y <- list(
    title = "",
    fixedrange = TRUE,
    tickfont = list(size = UKURAN$chart_text),
    gridcolor = WARNA$grid,
    zeroline = FALSE
  )
  
  if (mendatar) {
    sumbu_x <- utils::modifyList(sumbu_x, sumbu_angka)
  } else {
    sumbu_y <- utils::modifyList(sumbu_y, sumbu_angka)
  }
  
  p |>
    plotly::layout(
      separators = ",.",
      
      hovermode = "closest",
      
      hoverlabel = list(
        bgcolor = WARNA$card,
        bordercolor = WARNA$primary,
        font = list(
          family = APP_FONT,
          color = WARNA$title,
          size = UKURAN$chart_tooltip
        )
      ),
      
      font = list(
        family = APP_FONT,
        color = WARNA$axis,
        size = UKURAN$chart_text
      ),
      
      margin = list(
        l = 80,
        r = 10,
        t = 25,
        b = 50
      ),
      
      xaxis = utils::modifyList(sumbu_x, xaxis),
      yaxis = utils::modifyList(sumbu_y, yaxis),
      
      legend = list(
        orientation = "h",
        x = 0.5,
        xanchor = "center",
        y = -0.2,
        yanchor = "top",
        font = list(size = UKURAN$chart_text)
      )
    ) |>
    plotly::config(
      displayModeBar = FALSE,
      responsive = TRUE
    )
}


# Template grafik garis

grafik_garis <- function(
    x,
    y,
    hovertext = NULL,
    xaxis = list(),
    yaxis = list(),
    judul_sumbu = JUDUL_SUMBU_DEFAULT
) {
  
  if (is.null(hovertext)) {
    hovertext <- paste0(x, "<br>", angka_id(y))
  }
  
  plotly::plot_ly(
    x = x,
    y = y,
    type = "scatter",
    mode = "lines+markers",
    
    line = list(
      color = WARNA$primary,
      width = UKURAN$line_width
    ),
    
    marker = list(
      color = WARNA$primary,
      size = UKURAN$point_size
    ),
    
    hovertext = hovertext,
    hoverinfo = "text"
  ) |>
    tata_grafik(
      xaxis = xaxis,
      yaxis = yaxis,
      judul_sumbu = judul_sumbu
    )
}

# Template grafik garis berkelompok
grafik_garis_berkelompok <- function(
    x,
    y,
    kelompok,
    warna = PALET_UTAMA,
    hovertext = NULL,
    xaxis = list(),
    yaxis = list(),
    judul_sumbu = JUDUL_SUMBU_DEFAULT
) {
  
  if (is.null(hovertext)) {
    hovertext <- paste0(
      x,
      " - ",
      kelompok,
      "<br>",
      angka_id(y)
    )
  }
  
  plotly::plot_ly(
    x = x,
    y = y,
    
    color = kelompok,
    colors = warna,
    
    type = "scatter",
    mode = "lines+markers",
    
    line = list(
      width = UKURAN$line_width
    ),
    
    marker = list(
      size = UKURAN$point_size
    ),
    
    connectgaps = FALSE,
    
    hovertext = hovertext,
    hoverinfo = "text"
  ) |>
    tata_grafik(
      xaxis = xaxis,
      yaxis = yaxis,
      judul_sumbu = judul_sumbu
    )
}

# Template grafik batang

grafik_batang <- function(
    label,
    total,
    warna = WARNA$primary,
    hovertext = NULL,
    mendatar = FALSE,
    xaxis = list(),
    yaxis = list(),
    judul_sumbu = JUDUL_SUMBU_DEFAULT
) {
  
  if (is.null(hovertext)) {
    hovertext <- paste0(
      label,
      "<br>",
      angka_id(total)
    )
  }
  
  p <- plotly::plot_ly(
    x = if (mendatar) total else label,
    y = if (mendatar) label else total,
    type = "bar",
    orientation = if (mendatar) "h" else "v",
    
    marker = list(color = warna),
    
    text = angka_id(total),
    textposition = "outside",
    cliponaxis = FALSE,
    
    hovertext = hovertext,
    hoverinfo = "text"
  ) |>
    tata_grafik(
      mendatar = mendatar,
      xaxis = xaxis,
      yaxis = yaxis,
      judul_sumbu = judul_sumbu
    ) |>
    plotly::layout(
      bargap = if (length(label) <= 3) {
        0.70
      } else if (mendatar) {
        0.25
      } else {
        0.35
      }
    )
  
  if (mendatar) {
    p <- p |>
      plotly::layout(
        margin = list(
          l = 10,
          r = 70,
          t = 25,
          b = 60
        )
      )
  }
  
  p
}


# Template grafik batang berkelompok

grafik_batang_berkelompok <- function(
    x,
    y,
    kelompok,
    warna = PALET_UTAMA,
    hovertext = NULL,
    xaxis = list(),
    yaxis = list(),
    judul_sumbu = JUDUL_SUMBU_DEFAULT
) {
  
  if (is.null(hovertext)) {
    hovertext <- paste0(
      x,
      " - ",
      kelompok,
      "<br>",
      angka_id(y)
    )
  }
  
  plotly::plot_ly(
    x = x,
    y = y,
    color = kelompok,
    colors = warna,
    
    type = "bar",
    hovertext = hovertext,
    hoverinfo = "text"
  ) |>
    plotly::layout(
      barmode = "group",
      bargap = if (
        length(unique(x)) <= 3
      ) 0.65 else 0.30
    ) |>
    tata_grafik(
      xaxis = xaxis,
      yaxis = yaxis,
      judul_sumbu = judul_sumbu
    )
}

# Template grafik batang bertumpuk horizontal
grafik_batang_bertumpuk <- function(
    label,
    persen,
    kelompok,
    warna = PALET_UTAMA,
    hovertext = NULL
) {
  
  plotly::plot_ly(
    x = persen,
    y = label,
    
    color = kelompok,
    colors = warna,
    
    type = "bar",
    orientation = "h",
    
    text = ifelse(
      persen >= 5,
      paste0(round(persen), "%"),
      ""
    ),
    
    textposition = "inside",
    insidetextanchor = "middle",
    
    textfont = list(
      family = APP_FONT,
      size = UKURAN$chart_text,
      color = WARNA$card
    ),
    
    hovertext = hovertext,
    hoverinfo = "text"
    
  ) |>
    tata_grafik(
      mendatar = TRUE,
      
      xaxis = list(
        range = c(0, 100),
        visible = FALSE
      ),
      
      yaxis = list(
        type = "category",
        automargin = TRUE,
        showgrid = FALSE,
        ticks = "outside",
        ticklen = 15,
        tickcolor = "rgba(0,0,0,0)"
      )
    ) |>
    plotly::layout(
      barmode = "stack",
      bargap = 0.30,
      
      margin = list(
        l = 10,
        r = 10,
        t = 15,
        b = 40
      ),
      
      legend = list(
        traceorder = "normal",
        y = -0.05
      )
    )
}

# Grafik kosong berisi pesan.
grafik_kosong <- function(pesan) {
  plotly::plot_ly(type = "scatter", mode = "markers") |>
    plotly::layout(
      xaxis = list(visible = FALSE),
      yaxis = list(visible = FALSE),
      annotations = list(list(
        text = pesan, showarrow = FALSE,
        font = list(
          family = APP_FONT,
          size = UKURAN$panel_description,
          color = WARNA$description
        )
      ))
    ) |>
    plotly::config(
      displayModeBar = FALSE,
      responsive = TRUE
    )
}