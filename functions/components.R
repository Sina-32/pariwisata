kartu_angka <- function(
    judul,
    nilai,
    catatan = NULL,
    ikon = NULL
) {
  
  shiny::div(
    class = "kj-kartu",
    
    shiny::div(
      class = "kj-kartu-header",
      
      shiny::span(
        class = "kj-kartu-judul",
        judul
      ),
      
      if (!is.null(ikon)) {
        shiny::span(
          class = "kj-kartu-ikon",
          shiny::icon(ikon)
        )
      }
    ),
    
    shiny::strong(
      class = "kj-kartu-nilai",
      nilai
    ),
    
    if (!is.null(catatan)) {
      shiny::span(
        class = "kj-kartu-catatan",
        catatan
      )
    }
  )
}

# Tabel sederhana dari data.frame berisi teks (bisa digulir ke samping di layar kecil).
tabel_kunjungan <- function(df) {
  shiny::div(
    class = "kj-tabel-wrap",
    shiny::tags$table(
      class = "kj-tabel",
      shiny::tags$thead(shiny::tags$tr(lapply(names(df), shiny::tags$th))),
      shiny::tags$tbody(lapply(seq_len(nrow(df)), function(i) {
        shiny::tags$tr(lapply(df[i, ], function(x) shiny::tags$td(as.character(x))))
      }))
    )
  )
}


# Tabel interaktif dengan standar pagination global

tabel_interaktif <- function(df, options = list()) {
  
  DT::datatable(
    df,
    rownames = FALSE,
    class = "kj-tabel",
    
    options = utils::modifyList(
      PAGINATION_DEFAULT,
      
      utils::modifyList(
        list(
          searching = FALSE,
          ordering = FALSE,
          dom = 't<"kj-tabel-foot"ip>',
          scrollX = FALSE,
          autoWidth = FALSE
        ),
        options
      )
    )
  )
}