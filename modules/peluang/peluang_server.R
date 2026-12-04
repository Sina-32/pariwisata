# Reuse validated annual destination totals from Analisis Destinasi v2.
pel_key <- function(d) paste(d$destinasi,d$kapanewon,sep='|||')
pel_num <- function(x) if(length(x)==0 || is.na(x[1])) '—' else fmt_number(x)
pel_pct <- function(x) if(length(x)==0 || is.na(x[1])) '—' else paste0(if(x[1]>0) '+' else '',fmt_percent(x[1],2))
pel_group <- function(a,y,g) {
  now <- a[a$tahun==y,,drop=FALSE]; prev <- a[a$tahun==y-1,,drop=FALSE]
  now$key <- pel_key(now); prev$key <- pel_key(prev)
  now$obj <- if(g=='destinasi') paste(now$destinasi,now$kapanewon,sep=' — ') else now[[g]]
  prev$obj <- if(g=='destinasi') paste(prev$destinasi,prev$kapanewon,sep=' — ') else prev[[g]]
  objs <- sort(unique(now$obj[!is.na(now$obj)]))
  if(!length(objs)) return(tibble::tibble(obj=character(),n=integer(),valid=integer(),total=numeric(),observed=numeric(),growth=numeric()))
  dplyr::bind_rows(lapply(objs,function(o){
    x <- now[now$obj==o,,drop=FALSE]; p <- prev[prev$obj==o,,drop=FALSE]
    total <- if(all(x$lengkap)) sum(x$total) else NA_real_
    comparable <- nrow(p)>0 && setequal(x$key,p$key) && all(p$lengkap) && all(x$lengkap)
    tibble::tibble(obj=o,n=nrow(x),valid=sum(x$lengkap),total=total,observed=if(any(x$lengkap)) sum(x$total[x$lengkap]) else NA_real_,growth=if(comparable) dest_growth(total,sum(p$total)) else NA_real_)
  }))
}
pel_stats <- function(a,y,g,o,exclude=NULL){
  x <- a[a$tahun==y & !is.na(a[[g]]) & a[[g]]==o,,drop=FALSE]
  if(!is.null(exclude)) x <- x[pel_key(x)!=exclude,,drop=FALSE]
  n <- nrow(x); valid <- sum(x$lengkap)
  t <- if(n && n==valid) sum(x$total) else NA_real_
  list(n=n,valid=valid,total=t,mean=if(n) t/n else NA_real_)
}
peluang_server <- function(id,data,selected_year){
  shiny::moduleServer(id,function(input,output,session){
    pel_language <- list(search='Cari:',lengthMenu='Tampilkan _MENU_',info='_START_–_END_ dari _TOTAL_ data',infoEmpty='Tidak ada data',zeroRecords='Tidak ada hasil',paginate=list(previous='‹',`next`='›'))
    pel_render <- "function(data,type,row,meta){if(type !== 'display') return data; if(data === null || data === '') return '—'; var n=Number(data); if(!Number.isFinite(n)) return '—'; var pct=meta.col===4 || meta.col===5; return (meta.col===5 && n>0?'+':'')+n.toLocaleString('id-ID',{minimumFractionDigits:pct?2:0,maximumFractionDigits:pct?2:0})+(pct?'%':'');}"
    a <- shiny::reactive(dest_annual(data()))
    year <- shiny::reactive({ y <- as.integer(selected_year()); shiny::req(length(y)==1L, !is.na(y)); y })
    current <- shiny::reactive(a()[a()$tahun==year(),,drop=FALSE])
    kpi <- function(label,value,sub=NULL) shiny::div(class='pel-kpi',shiny::tags$small(label),shiny::tags$strong(value),shiny::tags$small(sub))
    group <- shiny::reactive({shiny::req(input$group); pel_group(a(),year(),input$group)})
    indications <- shiny::reactive({
      d <- group(); med <- if(nrow(d)) stats::median(d$n) else NA_real_
      d$ind <- vapply(seq_len(nrow(d)),function(i){
        z <- c(if(!is.na(d$growth[i]) && d$growth[i]>0) 'Kunjungan meningkat',if(!is.na(d$growth[i]) && d$growth[i]<0) 'Kunjungan menurun',if(input$group!='destinasi' && d$n[i]<med) 'Destinasi relatif sedikit',if(!is.na(d$total[i]) && d$total[i]==max(d$total,na.rm=TRUE)) 'Kunjungan tertinggi')
        if(is.na(d$total[i])) z <- c(z,'Data belum lengkap'); if(!length(z)) z <- 'Tidak ada indikasi khusus'
        paste(z,collapse='; ')
      },character(1)); d
    })
    output$overview <- shiny::renderUI({d<-group(); shiny::div(class='pel-grid',kpi('Tahun',year()),kpi('Objek tercatat',nrow(d)),kpi('Objek lengkap',sum(!is.na(d$total))),kpi('Growth positif',sum(d$growth>0,na.rm=TRUE)))})
    output$scatter <- shiny::renderPlot({d<-group(); d<-d[!is.na(d$observed),,drop=FALSE]; d$total<-d$observed; shiny::validate(shiny::need(nrow(d)>0,'Belum ada kelompok dengan data lengkap.'))
      if(input$group=='destinasi') {d<-utils::head(d[order(-d$total),],10); ggplot2::ggplot(d,ggplot2::aes(stats::reorder(obj,total),total))+ggplot2::geom_col(fill='#795548')+ggplot2::coord_flip()+ggplot2::labs(x=NULL,y='Kunjungan')+base_plot_theme()}
      else ggplot2::ggplot(d,ggplot2::aes(n,total))+ggplot2::geom_point(color='#795548',size=3)+ggplot2::geom_text(ggplot2::aes(label=obj),vjust=-0.8,size=3,check_overlap=TRUE)+ggplot2::scale_x_continuous(expand=ggplot2::expansion(mult=c(.06,.15)))+ggplot2::labs(x='Jumlah destinasi tercatat',y='Kunjungan tercatat (destinasi lengkap)')+ggplot2::scale_y_continuous(labels=scales::label_number(big.mark='.',decimal.mark=','))+base_plot_theme()
    })
    output$opportunities <- DT::renderDT({d<-indications(); denom<-sum(d$observed,na.rm=TRUE); share<-if(denom>0) 100*d$observed/denom else rep(NA_real_,nrow(d)); t<-data.frame(Objek=d$obj,Destinasi=d$n,Lengkap=d$valid,'Kunjungan tercatat'=d$observed,'Kontribusi (%)'=share,'Growth (%)'=d$growth,Indikasi=d$ind,check.names=FALSE); DT::datatable(t,rownames=FALSE,selection='single',options=list(pageLength=10,pagingType='simple_numbers',language=pel_language, columnDefs=list(list(targets=c(3,4,5),render=DT::JS(pel_render)))))})
    output$group_detail <- shiny::renderUI({d<-indications(); i<-input$opportunities_rows_selected; if(length(i)!=1 || i>nrow(d)) return(NULL); x<-d[i,]; shiny::div(class='pel-grid',kpi(x$obj,pel_num(x$observed),'Kunjungan dari destinasi lengkap'),kpi('Destinasi lengkap',paste0(x$valid,'/',x$n)),kpi('Rata-rata per destinasi',pel_num(if(x$n>0) x$total/x$n else NA_real_)),kpi('Growth',pel_pct(x$growth)))})
    output$proposal_fields <- shiny::renderUI({d<-current(); if(identical(input$type,'lama')) shiny::selectInput(session$ns('target'),'Destinasi terkait',stats::setNames(pel_key(d),paste(d$destinasi,d$kapanewon,sep=' — ')),width='100%') else shiny::fluidRow(shiny::column(6,shiny::selectInput(session$ns('area'),'Kapanewon',sort(unique(d$kapanewon)),width='100%')),shiny::column(6,shiny::selectInput(session$ns('category'),'Kategori wisata',sort(unique(d$kategori[d$lengkap])),width='100%')))})
    # Local persistent storage, one RDS per proposal; no shared data file rewritten.
    store <- file.path('data','usulan'); tick<-shiny::reactiveVal(0L)
    proposals <- shiny::reactive({tick(); files<-list.files(store,pattern='^usulan-.*[.]rds$',full.names=TRUE); z<-lapply(files,function(f) tryCatch(readRDS(f),error=function(e) NULL)); dplyr::bind_rows(z)})
    shiny::observeEvent(input$save,{
      d<-current(); nm<-trimws(input$name); desc<-trimws(input$description)
      if(length(nm)!=1L || length(desc)!=1L || !nzchar(nm)||!nzchar(desc)){shiny::showNotification('Isi nama dan deskripsi usulan.',type='error');return()}
      target<-''; area<-input$area; cat<-input$category
      if(identical(input$type,'lama')){x<-d[pel_key(d)==input$target,,drop=FALSE]; if(nrow(x)!=1 || grepl(' / ',x$kategori,fixed=TRUE)){shiny::showNotification('Pilih destinasi dengan kategori yang jelas.',type='error');return()}; target<-input$target; area<-x$kapanewon; cat<-x$kategori}
      if(length(area)!=1 || length(cat)!=1 || !nzchar(area)||!nzchar(cat)){shiny::showNotification('Pilih wilayah dan kategori.',type='error');return()}
      ok<-tryCatch({dir.create(store,recursive=TRUE,showWarnings=FALSE); f<-tempfile('usulan-',tmpdir=store,fileext='.rds'); saveRDS(tibble::tibble(nama=nm,jenis=input$type,wilayah=area,kategori=cat,target=target,deskripsi=desc,tahun=year()),f); TRUE},error=function(e){shiny::showNotification(conditionMessage(e),type='error');FALSE})
      if(ok){tick(tick()+1L);shiny::updateTextInput(session,'name',value='');shiny::updateTextAreaInput(session,'description',value='');shiny::showNotification('Usulan tersimpan.')}
    })
    output$proposals <- DT::renderDT({d<-proposals(); if(!nrow(d)) return(DT::datatable(data.frame(Keterangan='Belum ada usulan'),rownames=FALSE,selection='none',options=list(dom='t'))); DT::datatable(data.frame(Nama=d$nama,Jenis=ifelse(d$jenis=='baru','Destinasi baru','Pengembangan lama'),Wilayah=d$wilayah,Kategori=d$kategori,Destinasi=sub('\\|\\|\\|.*$','',d$target)),rownames=FALSE,selection='single',options=list(pageLength=5,language=pel_language,pagingType='simple_numbers'))})
    chosen<-shiny::reactive({d<-proposals(); i<-input$proposals_rows_selected; shiny::req(length(i)==1,i<=nrow(d)); d[i,,drop=FALSE]})
    output$proposal_detail<-shiny::renderUI({p<-chosen(); aa<-a(); y<-p$tahun[1]; ex<-if(p$jenis=='lama') p$target else NULL; w<-pel_stats(aa,y,'kapanewon',p$wilayah,ex); c<-pel_stats(aa,y,'kategori',p$kategori,ex)
      cards<-list(kpi('Destinasi wilayah',w$n,paste(w$valid,'lengkap')),kpi('Total wilayah',pel_num(w$total)),kpi('Rata-rata wilayah',pel_num(w$mean)),kpi('Destinasi kategori',c$n,paste(c$valid,'lengkap')),kpi('Total kategori',pel_num(c$total)),kpi('Rata-rata kategori',pel_num(c$mean)))
      if(p$jenis=='lama') {x<-aa[aa$tahun==y,,drop=FALSE]; x<-x[pel_key(x)==p$target,,drop=FALSE]; raw<-data(); raw<-raw[raw$tahun==y & pel_key(raw)==p$target,,drop=FALSE]; cells<-dest_cells(raw); wn<-cells$total[cells$asal=='WNI']; wa<-cells$total[cells$asal=='WNA']; m<-wn+wa; v<-which(!is.na(m)); prev<-aa[aa$tahun==y-1 & pel_key(aa)==p$target,,drop=FALSE]; total<-if(nrow(x)) x$total else NA_real_; growth<-if(nrow(prev)) dest_growth(total,prev$total) else NA_real_; cards<-c(list(kpi('Total destinasi',pel_num(total)),kpi('Rata-rata bulanan',pel_num(if(length(v)) mean(m[v]) else NA_real_)),kpi('Bulan tertinggi',if(length(v)) paste(MONTHS_ID[v[m[v]==max(m[v])]],collapse=', ') else '—'),kpi('Bulan terendah',if(length(v)) paste(MONTHS_ID[v[m[v]==min(m[v])]],collapse=', ') else '—'),kpi('WNI',pel_num(if(length(v)) sum(wn[v]) else NA_real_)),kpi('WNA',pel_num(if(length(v)) sum(wa[v]) else NA_real_),paste(length(v),'bulan lengkap')),kpi('Growth',pel_pct(growth))),cards)}
      shiny::tagList(shiny::h5(p$nama),shiny::p(p$deskripsi),shiny::p(class='pel-caption',paste('Tahun analisis:',y,'·',p$wilayah,'·',p$kategori)),shiny::div(class='pel-grid',cards),shiny::div(class='pel-note',if(p$jenis=='baru') 'Angka pembanding bukan prediksi kunjungan destinasi baru.' else 'Angka wilayah dan kategori mengecualikan destinasi yang sedang diusulkan.'))})
    hist<-shiny::reactive({p<-chosen(); aa<-a(); ys<-sort(unique(aa$tahun)); dplyr::bind_rows(lapply(ys,function(y){if(p$jenis=='lama'){x<-aa[aa$tahun==y & pel_key(aa)==p$target,,drop=FALSE];return(tibble::tibble(tahun=y,seri='Destinasi',total=if(nrow(x)) x$total else NA_real_))};tibble::tibble(tahun=y,seri=c('Wilayah','Kategori'),total=c(pel_stats(aa,y,'kapanewon',p$wilayah)$total,pel_stats(aa,y,'kategori',p$kategori)$total))}))})
    output$history_ui<-shiny::renderUI({chosen();shiny::h5('Riwayat kunjungan tercatat')})
    output$history_plot<-shiny::renderPlot({d<-hist();shiny::validate(shiny::need(length(unique(d$tahun[!is.na(d$total)]))>=2,'Belum tersedia dua tahun lengkap untuk grafik.'));ggplot2::ggplot(d,ggplot2::aes(tahun,total,color=seri,group=seri))+ggplot2::geom_line(na.rm=TRUE)+ggplot2::geom_point(na.rm=TRUE)+ggplot2::scale_x_continuous(breaks=sort(unique(d$tahun)))+ggplot2::scale_color_manual(values=c(Destinasi='#795548',Wilayah='#795548',Kategori='#C9A66B'))+ggplot2::labs(x=NULL,y='Kunjungan',color=NULL)+base_plot_theme()})
  })
}
