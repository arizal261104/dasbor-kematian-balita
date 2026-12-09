# =============================================================================
# server.R: logika interaktif setiap halaman
# =============================================================================

function(input, output, session) {

  # ---------------------------------------------------------------------------
  # Navigasi (tombol sidebar mengirim input$nav lewat app.js)
  # ---------------------------------------------------------------------------
  observeEvent(input$nav, {
    if (input$nav %in% halaman_id) updateTabsetPanel(session, "halaman", selected = input$nav)
  })

  # ---------------------------------------------------------------------------
  # Home: peta interaktif dan profil negara
  # ---------------------------------------------------------------------------
  satuan_pendek <- c(Y = "per 1.000 kelahiran hidup", X1 = "US$ PPP per orang", X2 = "% penduduk", X3 = "% penduduk",
                     X4 = "% anak 12–23 bln", X5 = "per 1.000 perempuan 15–19 th")
  output$peta_ringkasan <- renderPlotly({
    v <- if (is.null(input$ring_peta)) "Y" else input$ring_peta
    d <- dat; z <- d[[v]]; nm <- kamus$pendek[kamus$kode == v]
    cb <- list(orientation = "h", thickness = 9, len = 0.42, x = 0.5, xanchor = "center", y = 0.04, yanchor = "bottom", outlinewidth = 0,
               tickfont = list(size = 10, color = pal$muted),
               title = list(text = paste0(nm, " (", satuan_pendek[[v]], ")"), side = "top", font = list(size = 11, color = pal$muted)))
    if (peta_log[[v]]) {
      tv <- peta_tick[[v]]; z <- log10(z); cb$tickvals <- log10(tv); cb$ticktext <- fmt(tv, 0)
    }
    hov <- sprintf("<b>%s</b><br>%s: %s %s<br>Pendapatan: %s", d$negara, nm, fmt(d[[v]], if (v == "X1") 0 else 1),
                   satuan_pendek[[v]], tolower(as.character(d$income_id)))
    terpilih <- isolate(input$ring_negara); if (is.null(terpilih) || !nzchar(terpilih)) terpilih <- "IDN"
    tanpa_warna <- list(c(0, "rgba(0,0,0,0)"), c(1, "rgba(0,0,0,0)"))
    plot_ly(type = "choropleth", source = "peta_ring", locations = d$kode, locationmode = "ISO-3", z = z, text = hov, hoverinfo = "text",
            colorscale = skala_seq, marker = list(line = list(color = "#FFFFFF", width = 0.5)), colorbar = cb) |>
      add_trace(type = "choropleth", inherit = FALSE, locations = terpilih, locationmode = "ISO-3", z = 1, showscale = FALSE, hoverinfo = "skip",
                colorscale = tanpa_warna, marker = list(line = list(color = pal$rust, width = 3.2))) |>
      layout(geo = list(projection = list(type = "natural earth"), showframe = FALSE, showcoastlines = FALSE,
                        showland = TRUE, landcolor = "#EFE6E1", showcountries = TRUE, countrycolor = "#FFFFFF",
                        showocean = FALSE, bgcolor = "rgba(0,0,0,0)", lataxis = list(range = c(-58, 84))),
             margin = list(l = 0, r = 0, t = 0, b = 0), paper_bgcolor = "rgba(0,0,0,0)", separators = ",.",
             font = list(family = huruf, color = pal$ink), showlegend = FALSE,
             hoverlabel = list(bgcolor = pal$ink, bordercolor = pal$ink, font = list(family = huruf, color = "#FFFFFF", size = 12))) |>
      config(displaylogo = FALSE, displayModeBar = FALSE, scrollZoom = TRUE, topojsonURL = "topojson/")
  })
  # klik di peta mengganti negara terpilih
  observeEvent(event_data("plotly_click", source = "peta_ring"), {
    ev <- event_data("plotly_click", source = "peta_ring")
    if (is.null(ev) || (!is.null(ev$curveNumber) && ev$curveNumber != 0)) return()
    kd <- if (!is.null(ev$location)) ev$location else dat$kode[ev$pointNumber + 1]
    if (length(kd) == 1 && kd %in% dat$kode) updateSelectizeInput(session, "ring_negara", selected = kd)
  })
  # garis oranye mengikuti negara terpilih tanpa menggambar ulang peta (zoom tetap)
  observeEvent(input$ring_negara, {
    req(input$ring_negara %in% dat$kode)
    plotlyProxy("peta_ringkasan", session) |>
      plotlyProxyInvoke("restyle", list(locations = list(list(input$ring_negara)), z = list(list(1))), list(1))
  }, ignoreInit = TRUE)

  output$profil_negara <- renderUI({
    kd <- input$ring_negara; req(kd %in% dat$kode)
    r <- dat[dat$kode == kd, ]; y <- r$Y
    urut <- sum(dat$Y < y) + 1
    banding_median <- if (abs(y / y_median - 1) < 0.05) "Hampir sama dengan" else if (y > y_median) "Lebih tinggi dari" else "Lebih rendah dari"
    sdg <- sprintf(if (y <= ambang_sdg) "Sudah berada di bawah ambang SDG 3.2 (%d per 1.000)." else "Masih di atas ambang SDG 3.2 (%d per 1.000).", ambang_sdg)
    baris <- lapply(c("X1", "X2", "X3", "X4", "X5"), function(k) {
      p <- persentil(k, r[[k]])
      div(class = "pf-baris", span(class = "pf-nama", kamus$pendek[kamus$kode == k]),
          div(class = "pf-trek", span(style = sprintf("width:%.0f%%", 100 * p))),
          span(class = "pf-nilai", fmt_nilai(k, r[[k]]), if (k == "X5") tags$small("per 1.000")))
    })
    tagList(
      div(div(class = "profil-nama", r$negara),
          div(class = "profil-meta",
              span(class = "pil-income", span(class = "pil-titik", style = sprintf("background:%s", warna_income[as.character(r$income_id)])),
                   paste("Pendapatan", tolower(as.character(r$income_id)))),
              span(r$region_id))),
      div(class = "profil-angka", tags$b(fmt(y, 1)), span("kematian balita per", tags$br(), "1.000 kelahiran hidup")),
      p(class = "profil-banding", HTML(sprintf("%s median %d negara (%s). Peringkat <b>%d</b> dari %d, dihitung dari kematian balita terendah. %s",
                                               banding_median, n_obs, fmt(y_median, 1), urut, n_obs, sdg))),
      div(class = "pf-daftar", baris),
      p(class = "pf-kaki", sprintf("Batang menunjukkan persentil negara di antara %d negara (penuh = tertinggi); garis tengah adalah median.", n_obs))
    )
  })

  # Home: grafik temuan "Belanja kesehatan dan kematian balita" (sama dengan infografis/grafik_kurva_belanja.html)
  output$plot_temuan_kurva <- renderPlotly({
    tik_x <- c(30, 100, 300, 1000, 3000, 10000); tik_y <- c(2, 5, 10, 25, 50, 100)
    p <- plot_ly()
    for (l in lab_income) {
      d <- dat[dat$income_id == l, ]
      p <- add_trace(p, x = d$X1, y = d$Y, type = "scatter", mode = "markers", name = l, text = d$negara,
                     marker = list(color = warna_income[[l]], size = 8, opacity = 0.8, line = list(color = "#FFFFFF", width = 0.8)),
                     hovertemplate = "<b>%{text}</b><br>Belanja kesehatan: US$%{x:,.0f}<br>Kematian balita: %{y:.1f} per 1.000<extra></extra>")
    }
    i <- dat[dat$kode == "IDN", ]
    p <- p |>
      add_trace(x = x1_kurva, y = y_kurva_B1, type = "scatter", mode = "lines", name = "Kurva model B1",
                line = list(color = "#231815", width = 2.6), hovertemplate = "Kurva B1<br>US$%{x:,.0f}: %{y:.1f}<extra></extra>") |>
      add_trace(x = i$X1, y = i$Y, type = "scatter", mode = "markers", showlegend = FALSE, hoverinfo = "skip",
                marker = list(size = 15, color = "rgba(0,0,0,0)", line = list(color = "#231815", width = 2.2)))
    # bentuk pada sumbu log memakai nilai asli; anotasi memakai log10 (aturan plotly)
    bentuk <- list(
      list(type = "rect", xref = "x", yref = "paper", x0 = titik_balik_B1, x1 = 20000, y0 = 0, y1 = 1,
           fillcolor = "rgba(154,52,18,0.09)", line = list(width = 0), layer = "below"),
      list(type = "line", xref = "x", yref = "paper", x0 = titik_balik_B1, x1 = titik_balik_B1, y0 = 0, y1 = 1,
           line = list(color = pal$rust_d, width = 1, dash = "dot")),
      list(type = "line", xref = "paper", yref = "y", x0 = 0, x1 = 1, y0 = ambang_sdg, y1 = ambang_sdg,
           line = list(color = pal$ink, width = 1.2, dash = "dash")))
    catat <- list(
      list(xref = "paper", yref = "y", x = 1, y = log10(ambang_sdg), text = sprintf("<b>Batas SDG 3.2 = %d</b>", ambang_sdg),
           showarrow = FALSE, xanchor = "right", yanchor = "bottom", font = list(size = 11, color = pal$ink)),
      list(xref = "paper", yref = "paper", x = 1, y = 1, showarrow = FALSE, xanchor = "right", yanchor = "top", align = "right",
           text = sprintf("<b>Di atas %s (%d negara):</b><br>kurva berbalik naik, tidak ditafsirkan", fmt_usd(titik_balik_B1), n_atas_B1),
           font = list(size = 11, color = pal$rust_d)),
      list(x = log10(i$X1), y = log10(i$Y), text = "<b>Indonesia</b>", showarrow = FALSE, xanchor = "right", yanchor = "top",
           xshift = -6, yshift = -8, font = list(size = 12, color = "#231815"), bgcolor = "rgba(255,255,255,0.75)"))
    gaya(p,
         x = sumbu("Belanja kesehatan per orang, US$ (skala log)", type = "log", range = log10(c(20, 20000)),
                   tickvals = tik_x, ticktext = vapply(tik_x, fmt_usd, character(1))),
         y = sumbu("Kematian balita per 1.000 (log)", type = "log", range = log10(c(1, 150)), tickvals = tik_y, ticktext = tik_y),
         shapes = bentuk, annotations = catat, hovermode = "closest")
  })

  # ---------------------------------------------------------------------------
  # Filter global (berlaku di Data dan Eksplorasi)
  # ---------------------------------------------------------------------------
  data_f <- reactive({
    d <- dat
    if (length(input$f_region)) d <- d[d$region_id %in% input$f_region, ]
    if (length(input$f_income)) d <- d[d$income_id %in% input$f_income, ]
    d
  })
  output$n_aktif <- renderText(sprintf("%d dari %d negara", nrow(data_f()), n_obs))
  cukup <- function(d, n = 3) validate(need(nrow(d) >= n, "Terlalu sedikit negara pada filter ini. Longgarkan filter di kanan atas."))

  # ---------------------------------------------------------------------------
  # Unduhan
  # ---------------------------------------------------------------------------
  kolom_unduh <- c("kode", "negara", "region", "income", vars)
  unduh_csv <- function(d_fun, nama) downloadHandler(
    filename = function() nama,
    content = function(file) write.csv(d_fun()[, kolom_unduh], file, row.names = FALSE, fileEncoding = "UTF-8")
  )
  output$unduh_filter <- unduh_csv(data_f, "data_2023_terfilter.csv")
  output$unduh_lengkap <- unduh_csv(function() dat, "data_2023_bersih.csv")
  output$unduh_lengkap_ringkas <- unduh_csv(function() dat, "data_2023_bersih.csv")

  # ---------------------------------------------------------------------------
  # Halaman Data
  # ---------------------------------------------------------------------------
  output$info_tabel <- renderText(sprintf("%d negara ditampilkan. Klik judul kolom untuk mengurutkan.", nrow(data_f())))
  output$tabel_data <- renderReactable({
    d <- data_f()[, c("kode", "negara", "region_id", "income_id", vars)]
    d$income_id <- as.character(d$income_id); rownames(d) <- NULL
    maks_y <- max(dat$Y)
    angka <- function(nama, digit) colDef(name = nama, align = "right", minWidth = 60,
                                          format = colFormat(digits = digit, separators = TRUE, locales = "id-ID"))
    reactable(
      d, defaultColDef = colDef(minWidth = 64), searchable = TRUE, defaultPageSize = 12, highlight = TRUE, language = bahasa_tabel,
      defaultSorted = "negara", showSortIcon = TRUE,
      columns = list(
        kode = colDef(name = "Kode", width = 62, style = list(fontWeight = 700)),
        negara = colDef(name = "Negara", minWidth = 160, cell = function(v, i)
          div(div(class = "sel-negara", v), div(class = "sel-region", d$region_id[i]))),
        region_id = colDef(show = FALSE),
        income_id = colDef(name = "Pendapatan", minWidth = 120, cell = function(v)
          span(class = "pil-income", span(class = "pil-titik", style = sprintf("background:%s", warna_income[v])), v)),
        X1 = angka("X1", 0), X2 = angka("X2", 1), X3 = angka("X3", 1),
        X4 = angka("X4", 0), X5 = angka("X5", 1),
        Y = colDef(name = "Y", minWidth = 110, align = "left", cell = function(v)
          div(class = "sel-batang", span(class = "sel-isi", style = sprintf("width:%.1f%%", 100 * v / maks_y)),
              span(class = "sel-nilai", fmt(v, 1))))
      )
    )
  })

  # ---------------------------------------------------------------------------
  # Halaman Eksplorasi
  # ---------------------------------------------------------------------------
  output$plot_hist <- renderPlotly({
    d <- data_f(); cukup(d)
    v <- input$eks_var; nilai <- d[[v]]
    if (input$eks_skala == "log") nilai <- log(nilai)
    lab <- paste0(if (input$eks_skala == "log") "ln " else "", nama_var(v))
    h <- hist(nilai, breaks = 24, plot = FALSE)
    rentang <- sprintf("%s\u2013%s", fmt(head(h$breaks, -1), 2), fmt(h$breaks[-1], 2))
    garis <- function(x, warna, dash) list(type = "line", x0 = x, x1 = x, y0 = 0, y1 = 1, yref = "paper", line = list(color = warna, width = 2, dash = dash))
    plot_ly(x = h$mids, y = h$counts, type = "bar", customdata = rentang,
            marker = list(color = pal$rust, line = list(color = "#FFFFFF", width = 1)),
            hovertemplate = paste0(lab, ": %{customdata}<br>Jumlah negara: %{y}<extra></extra>")) |>
      gaya(x = sumbu(lab), y = sumbu("Jumlah negara", dtick = max(1, ceiling(max(h$counts) / 6)), rangemode = "tozero"),
           legenda = FALSE, bargap = 0.06,
           shapes = list(garis(mean(nilai), pal$ink, "dot"), garis(median(nilai), "#00879E", "solid")),
           annotations = list(list(x = 1, y = 1, xref = "paper", yref = "paper", xanchor = "right", yanchor = "top", showarrow = FALSE, align = "right",
                                   text = "<span style='color:#00879E'>\u2014 median</span>   <span style='color:#2A1A16'>\u00b7\u00b7\u00b7 rata-rata</span>",
                                   font = list(size = 11))))
  })
  output$teks_hist <- renderUI({
    d <- data_f(); req(nrow(d) >= 3)
    v <- input$eks_var; nilai <- if (input$eks_skala == "log") log(d[[v]]) else d[[v]]
    s <- skew(nilai)
    arah <- if (abs(s) < 0.5) "hampir simetris" else if (s > 0) "miring ke kanan" else "miring ke kiri"
    HTML(sprintf("Skewness <b>%s</b> (%s). Rata-rata %s dan median %s; n = %d.", fmt_min(s, 2), arah, fmt(mean(nilai), 2), fmt(median(nilai), 2), nrow(d)))
  })

  output$plot_box <- renderPlotly({
    d <- data_f(); cukup(d)
    v <- input$box_var; kel <- input$box_kel
    grup <- if (kel == "income_id") lab_income else sort(unique(dat$region_id))
    warna <- if (kel == "income_id") warna_income else setNames(rep(pal$rust, length(grup)), grup)
    p <- plot_ly()
    for (g in grup) {
      sel <- as.character(d[[kel]]) == g
      if (!any(sel)) next
      p <- add_trace(p, y = d[[v]][sel], x = rep(g, sum(sel)), type = "box", name = g, boxpoints = "all",
                     jitter = 0.4, pointpos = 0, text = d$negara[sel], fillcolor = paste0(warna[[g]], "33"),
                     line = list(color = warna[[g]], width = 2),
                     marker = list(color = warna[[g]], size = 6, opacity = 0.75, line = list(color = "#FFFFFF", width = 1)),
                     hovertemplate = paste0("%{text}<br>", nama_var(v), ": %{y:,.1f}<extra></extra>"))
    }
    gaya(p, x = sumbu(NULL, categoryorder = "array", categoryarray = grup, tickangle = if (kel == "region_id") -25 else 0),
         y = sumbu(nama_var(v), type = if (peta_log[[v]]) "log" else "linear"), legenda = FALSE)
  })
  output$teks_box <- renderUI({
    d <- data_f(); req(nrow(d) >= 3)
    v <- input$box_var; kel <- input$box_kel
    med <- tapply(d[[v]], as.character(d[[kel]]), median)
    HTML(sprintf("Median tertinggi: <b>%s</b> (%s); terendah: <b>%s</b> (%s).%s", names(which.max(med)), fmt_nilai(v, max(med)),
                 names(which.min(med)), fmt_nilai(v, min(med)), if (peta_log[[v]]) " Sumbu tegak berskala log." else ""))
  })

  output$tabel_deskriptif <- renderReactable({
    d <- data_f(); cukup(d)
    t <- do.call(rbind, lapply(vars, function(v) {
      x <- d[[v]]; q <- quantile(x, c(0.25, 0.75), names = FALSE)
      data.frame(var = v, Rata = mean(x), Median = median(x), SD = sd(x), Min = min(x), Q1 = q[1], Q3 = q[2], Maks = max(x), Skew = skew(x))
    }))
    t$var <- label_var[t$var]
    angka <- function(nama, d = 1) colDef(name = nama, align = "right", minWidth = 64, cell = function(v) fmt(v, d))
    reactable(t, sortable = FALSE, compact = TRUE, columns = list(
      var = colDef(name = "Variabel", minWidth = 150, style = list(fontWeight = 600)),
      Rata = angka("Rata-rata"), Median = angka("Median"), SD = angka("Simp. baku"), Min = angka("Min"),
      Q1 = angka("Q1"), Q3 = angka("Q3"), Maks = angka("Maks"), Skew = angka("Skewness", 2)))
  })

  ringkas_region <- reactive({
    d <- data_f(); cukup(d)
    t <- do.call(rbind, lapply(split(d, d$region_id), function(x)
      data.frame(region = x$region_id[1], n = nrow(x), capai = sum(x$Y <= ambang_sdg), median = median(x$Y))))
    t[order(t$capai / t$n), ]
  })
  output$plot_region <- renderPlotly({
    t <- ringkas_region()
    teks <- sprintf("<b>%s</b><br>%d dari %d negara \u2264 %d<br>Median kematian balita: %s", t$region, t$capai, t$n, ambang_sdg, fmt(t$median, 1))
    plot_ly(y = t$region, x = 100 * t$capai / t$n, type = "bar", orientation = "h", name = "Sudah \u2264 25",
            marker = list(color = pal$good), text = sprintf("%d/%d", t$capai, t$n), textposition = "inside",
            insidetextanchor = "start", textfont = list(color = "#FFFFFF", size = 11),
            hovertext = teks, hoverinfo = "text") |>
      add_trace(x = 100 * (t$n - t$capai) / t$n, name = "Masih > 25", marker = list(color = "#E7D9D3"), text = "", hovertext = teks) |>
      gaya(x = sumbu("Persentase negara (%)", range = c(0, 100), ticksuffix = "%"),
           y = sumbu(NULL, categoryorder = "array", categoryarray = t$region), barmode = "stack")
  })
  output$teks_region <- renderUI({
    t <- ringkas_region(); terendah <- t[1, ]
    HTML(sprintf("Bagian negara yang sudah mencapai ≤ %d per 1.000. Capaian terendah di <b>%s</b>: %d dari %d negara (median %s).",
                 ambang_sdg, terendah$region, terendah$capai, terendah$n, fmt(terendah$median, 1)))
  })

  skala_scatter <- reactive({
    sc <- input$eks_sc; x <- input$eks_x
    list(xv = if (sc == "loglog") paste0("log_", x) else x, yv = if (sc == "asli") "Y" else "log_Y")
  })
  output$plot_scatter <- renderPlotly({
    d <- data_f(); cukup(d, 8)
    s <- skala_scatter(); x <- input$eks_x
    xv <- if (grepl("^log_", s$xv)) log(d[[x]]) else d[[x]]
    yv <- if (s$yv == "log_Y") d$log_Y else d$Y
    labx <- if (grepl("^log_", s$xv)) paste0("ln ", nama_var(x)) else nama_var(x)
    laby <- if (s$yv == "log_Y") "ln Kematian balita" else "Kematian balita (per 1.000)"
    p <- plot_ly()
    for (g in lab_income) {
      sel <- d$income_id == g
      if (!any(sel)) next
      p <- add_trace(p, x = xv[sel], y = yv[sel], type = "scatter", mode = "markers", name = g, text = d$negara[sel],
                     marker = list(color = warna_income[[g]], size = 9, opacity = 0.85, line = list(color = "#FFFFFF", width = 1.5)),
                     hovertemplate = paste0("<b>%{text}</b><br>", labx, ": %{x:.2f}<br>", laby, ": %{y:.2f}<extra></extra>"))
    }
    urut <- order(xv)
    lo <- tryCatch(loess(yv ~ xv, span = 0.75), error = function(e) NULL)
    if (!is.null(lo)) p <- add_trace(p, x = xv[urut], y = fitted(lo)[urut], type = "scatter", mode = "lines", name = "Tren loess",
                                     line = list(color = "#00879E", width = 2.5), hoverinfo = "skip")
    gl <- lm(yv ~ xv)
    p <- add_trace(p, x = range(xv), y = predict(gl, data.frame(xv = range(xv))), type = "scatter", mode = "lines",
                   name = "Garis lurus", line = list(color = pal$muted, width = 2, dash = "dash"), hoverinfo = "skip")
    gaya(p, x = sumbu(labx), y = sumbu(laby))
  })
  output$teks_scatter <- renderUI({
    d <- data_f(); req(nrow(d) >= 8)
    s <- skala_scatter(); x <- input$eks_x
    xv <- if (grepl("^log_", s$xv)) log(d[[x]]) else d[[x]]
    yv <- if (s$yv == "log_Y") d$log_Y else d$Y
    rp <- cor(xv, yv); rs <- cor(xv, yv, method = "spearman")
    pesan <- if (abs(rs) - abs(rp) > 0.1) "Spearman jauh lebih kuat: hubungannya melengkung." else "Pearson dan Spearman berdekatan: hubungan mendekati lurus."
    HTML(sprintf("Pearson <b>%s</b>, Spearman <b>%s</b>. %s", fmt_min(rp, 3), fmt_min(rs, 3), pesan))
  })

  output$plot_korelasi <- renderPlotly({
    d <- data_f(); cukup(d, 8)
    urutan <- c("Y", "X1", "X2", "X3", "X4", "X5")
    m <- cor(d[urutan], method = input$eks_kor)
    lab <- paste0(urutan, " ", kamus$pendek[match(urutan, kamus$kode)])
    plot_ly(z = m, x = lab, y = lab, type = "heatmap", colorscale = skala_div, zmin = -1, zmax = 1,
            xgap = 3, ygap = 3, texttemplate = "%{z:.2f}", textfont = list(size = 12, family = huruf),
            colorbar = list(thickness = 10, len = 0.8, outlinewidth = 0, tickfont = list(size = 10, color = pal$muted)),
            hovertemplate = "%{y} \u00d7 %{x}<br>r = %{z:.3f}<extra></extra>") |>
      gaya(x = sumbu(NULL, gridcolor = "rgba(0,0,0,0)", tickangle = -30),
           y = sumbu(NULL, gridcolor = "rgba(0,0,0,0)", autorange = "reversed"), legenda = FALSE)
  })
  output$teks_korelasi <- renderUI({
    d <- data_f(); req(nrow(d) >= 8)
    m <- cor(d[c("Y", paste0("X", 1:5))], method = input$eks_kor)
    r <- m["Y", -1]; kuat <- names(which.max(abs(r)))
    HTML(sprintf("Terkuat dengan Y: <b>%s</b> (r = %s). Pasangan prediktor X2\u2013X3: r = %s.",
                 nama_var(kuat), fmt_min(r[[kuat]], 2), fmt_min(m["X2", "X3"], 2)))
  })

  # ---------------------------------------------------------------------------
  # Halaman Pemilihan bentuk data
  # ---------------------------------------------------------------------------
  output$tabel_bentuk <- renderReactable({
    t <- tab_bentuk; rownames(t) <- NULL
    t$model <- paste0(t$kode, " \u00b7 ", info_bentuk$catatan)
    terbaik <- function(kol, fungsi = which.min) t$kode[fungsi(t[[kol]])]
    sorot <- function(kol, fungsi = which.min) function(value, index) if (t$kode[index] == terbaik(kol, fungsi)) list(background = "#FBE3D8", fontWeight = 700)
    p_sel <- function(value) span(class = if (value >= alpha) "teks-ok" else "teks-gagal", fmt_p(value))
    reactable(t[, c("model", "AIC", "BIC", "CV_RMSE", "CV_MedAPE", "SW_p", "BP_p", "RESET_p", "VIF_maks", "Cook_maks", "Cook_negara")],
              sortable = FALSE, defaultColDef = colDef(minWidth = 64), columns = list(
                model = colDef(name = "Model", minWidth = 190, style = list(fontWeight = 600)),
                AIC = colDef(name = "AIC setara", cell = function(v) fmt(v, 1), style = sorot("AIC")),
                BIC = colDef(name = "BIC setara", cell = function(v) fmt(v, 1), style = sorot("BIC")),
                CV_RMSE = colDef(name = "CV-RMSE (Y)", cell = function(v) fmt(v, 2), style = sorot("CV_RMSE")),
                CV_MedAPE = colDef(name = "CV-MedAPE", cell = function(v) paste0(fmt(v, 1), "%"), style = sorot("CV_MedAPE")),
                SW_p = colDef(name = "SW p", cell = p_sel), BP_p = colDef(name = "BP p", cell = p_sel),
                RESET_p = colDef(name = "RESET p", cell = p_sel),
                VIF_maks = colDef(name = "VIF maks", cell = function(v) fmt(v, 2)),
                Cook_maks = colDef(name = "Cook maks", minWidth = 96, cell = function(v, i) paste0(fmt(v, 3), " \u00b7 ", t$Cook_negara[i])),
                Cook_negara = colDef(show = FALSE)))
  })
  output$plot_boxcox <- renderPlotly({
    p <- plot_ly() |>
      add_trace(x = bc_df$lambda, y = bc_df$ll, type = "scatter", mode = "lines", name = "Log-likelihood",
                line = list(color = pal$rust_d, width = 2.5),
                hovertemplate = "\u03bb = %{x:.2f}<br>log-likelihood = %{y:.1f}<extra></extra>")
    rentang <- range(bc_df$ll)
    gaya(p, x = sumbu("\u03bb (0 = logaritma, 1 = tanpa transformasi)"),
         y = sumbu("Log-likelihood", range = c(rentang[1] - 5, rentang[2] + 8)), legenda = FALSE,
         shapes = list(
           list(type = "rect", x0 = ci_lambda[1], x1 = ci_lambda[2], y0 = 0, y1 = 1, yref = "paper",
                fillcolor = "rgba(228,159,145,0.28)", line = list(width = 0), layer = "below"),
           list(type = "line", x0 = 0, x1 = 0, y0 = 0, y1 = 1, yref = "paper", line = list(color = pal$ink, width = 1.5, dash = "dot")),
           list(type = "line", x0 = lambda_hat, x1 = lambda_hat, y0 = 0, y1 = 1, yref = "paper", line = list(color = pal$rust, width = 1.5))),
         annotations = list(
           list(x = 0, y = 0.06, yref = "paper", text = "log (\u03bb = 0)", showarrow = FALSE, xanchor = "right", xshift = -6,
                font = list(size = 11, color = pal$ink)),
           list(x = ci_lambda[2], y = 0.06, yref = "paper", text = sprintf("CI 95%%, \u03bb terbaik = %s", fmt(lambda_hat, 2)),
                showarrow = FALSE, xanchor = "left", xshift = 6, font = list(size = 11, color = pal$ink))))
  })
  output$plot_skew <- renderPlotly({
    t <- tab_skew; t$lab <- paste0(t$var, " ", kamus$pendek[match(t$var, kamus$kode)])
    t <- t[order(match(t$var, c("Y", "X1", "X5", "X2", "X3", "X4"), nomatch = 9), decreasing = TRUE), ]
    seg_x <- unlist(lapply(seq_len(nrow(t)), function(i) c(t$asli[i], t$log[i], NA)))
    seg_y <- unlist(lapply(seq_len(nrow(t)), function(i) c(t$lab[i], t$lab[i], NA)))
    plot_ly() |>
      add_trace(x = seg_x, y = seg_y, type = "scatter", mode = "lines", line = list(color = "#E3D5CF", width = 3),
                hoverinfo = "skip", showlegend = FALSE) |>
      add_trace(x = t$asli, y = t$lab, type = "scatter", mode = "markers", name = "Skala asli",
                marker = list(color = pal$muted, size = 11, line = list(color = "#FFFFFF", width = 2)),
                hovertemplate = "%{y}<br>Skala asli: %{x:.2f}<extra></extra>") |>
      add_trace(x = t$log, y = t$lab, type = "scatter", mode = "markers", name = "Setelah log",
                marker = list(color = pal$rust_d, size = 11, line = list(color = "#FFFFFF", width = 2)),
                hovertemplate = "%{y}<br>Setelah log: %{x:.2f}<extra></extra>") |>
      gaya(x = sumbu("Skewness"), y = sumbu(NULL, categoryorder = "array", categoryarray = t$lab),
           shapes = list(list(type = "line", x0 = 0, x1 = 0, y0 = 0, y1 = 1, yref = "paper",
                              line = list(color = pal$ink, width = 1, dash = "dot"))))
  })

  # Langkah A: bentuk X5
  output$tabel_x5 <- renderReactable({
    t <- tab_x5
    sorot <- function(kol, fungsi = which.min) function(value, index) if (index == fungsi(t[[kol]])) list(background = "#FBE3D8", fontWeight = 700)
    p_sel <- function(value) span(class = if (value >= alpha) "teks-ok" else "teks-gagal", fmt_p(value))
    reactable(t[, c("Spesifikasi", "Adj_R2", "AIC", "BIC", "CV_RMSE", "RESET_p", "VIF_maks")], sortable = FALSE, compact = TRUE,
              defaultColDef = colDef(minWidth = 62), columns = list(
                Spesifikasi = colDef(name = "Bentuk X5", minWidth = 120, style = list(fontWeight = 600)),
                Adj_R2 = colDef(name = "R\u00b2 adj.", cell = function(v) fmt(v, 4), style = sorot("Adj_R2", which.max)),
                AIC = colDef(cell = function(v) fmt(v, 1), style = sorot("AIC")),
                BIC = colDef(cell = function(v) fmt(v, 1), style = sorot("BIC")),
                CV_RMSE = colDef(name = "CV ln Y", cell = function(v) fmt(v, 4), style = sorot("CV_RMSE")),
                RESET_p = colDef(name = "RESET p", minWidth = 86, cell = p_sel),
                VIF_maks = colDef(name = "VIF maks", cell = function(v) fmt(v, 2))))
  })
  # Langkah C: selisih AIC bila satu variabel ditukar bentuknya
  output$tabel_swap <- renderReactable({
    t <- data.frame(Bentuk = rownames(tab_swap), tab_swap, check.names = FALSE, row.names = NULL)
    sel <- function(v) if (is.na(v)) span(class = "teks-redup", "\u2014") else
      span(class = if (v <= -2) "teks-ok" else if (v >= 2) "teks-gagal" else NULL, fmt_tanda(v, 1))
    kol <- setNames(lapply(colnames(tab_swap), function(v) colDef(name = v, align = "right", cell = sel)), colnames(tab_swap))
    reactable(t, sortable = FALSE, compact = TRUE, defaultColDef = colDef(minWidth = 60),
              columns = c(list(Bentuk = colDef(name = "", minWidth = 100, style = list(fontWeight = 600))), kol))
  })
  # Langkah D: delapan kombinasi akhir dan dua pembanding
  output$tabel_delapan <- renderReactable({
    t <- tab_kombinasi; utama <- !t$Kode %in% c("R0", "B1-awal")
    sorot <- function(kol, fungsi = which.min) function(value, index) {
      if (utama[index] && t[[kol]][index] == fungsi(t[[kol]][utama])) list(background = "#FBE3D8", fontWeight = 700)
    }
    p_sel <- function(value) span(class = if (value >= alpha) "teks-ok" else "teks-gagal", fmt_p(value))
    reactable(t[, c("Kode", "Pasangan", "Spesifikasi", "Adj_R2", "AIC", "BIC", "CV_RMSE", "p_F_kuadrat", "RESET_p", "VIF_maks")],
              sortable = FALSE, compact = TRUE, defaultColDef = colDef(minWidth = 62),
              rowStyle = function(index) if (!utama[index]) list(color = pal$muted, fontStyle = "italic"),
              columns = list(
                Kode = colDef(width = 74, style = list(fontWeight = 700)),
                Pasangan = colDef(name = "Pasangan", width = 96, align = "center"),
                Spesifikasi = colDef(minWidth = 230),
                Adj_R2 = colDef(name = "R\u00b2 adj.", cell = function(v) fmt(v, 4), style = sorot("Adj_R2", which.max)),
                AIC = colDef(cell = function(v) fmt(v, 1), style = sorot("AIC")),
                BIC = colDef(cell = function(v) fmt(v, 1), style = sorot("BIC")),
                CV_RMSE = colDef(name = "CV ln Y", cell = function(v) fmt(v, 4), style = sorot("CV_RMSE")),
                p_F_kuadrat = colDef(name = "F parsial X1\u00b2", minWidth = 92, cell = function(v) if (is.na(v)) "\u2014" else fmt_p(v)),
                RESET_p = colDef(name = "RESET p", cell = p_sel),
                VIF_maks = colDef(name = "VIF maks", cell = function(v) span(class = if (v >= 10) "teks-gagal" else NULL, fmt(v, 2)))))
  })
  output$teks_cvj <- renderUI({
    pil <- cvj$pilih
    HTML(sprintf("Validasi silang jujur: bila pemilihan satu dari delapan model ikut diulang di tiap lipatan, RMSE = <b>%s</b> (G6: %s). G6 terpilih di %d dari %d lipatan, G8 di %d.",
                 fmt(cvj$rmse, 4), fmt(tab8$CV_RMSE[tab8$Kode == "G6"], 4), pil[["G6"]], sum(pil), pil[["G8"]]))
  })

  bentuk_aktif <- reactive(if (is.null(input$bentuk_pilih)) "M4" else input$bentuk_pilih)
  output$plot_resid_bentuk <- renderPlotly({
    m <- model_bentuk[[bentuk_aktif()]]
    plot_resfit(m, warna = pal$rust_d, ylab = "Residual")
  })
  output$plot_qq_bentuk <- renderPlotly(plot_qq(model_bentuk[[bentuk_aktif()]], warna = pal$rust_d))
  output$teks_resid_bentuk <- renderUI({
    k <- bentuk_aktif(); b <- tab_bentuk[k, ]
    HTML(sprintf("<b>%s</b> (%s): Shapiro-Wilk p = %s, Breusch-Pagan p = %s.", k,
                 info_bentuk$catatan[info_bentuk$kode == k], fmt_p(b$SW_p), fmt_p(b$BP_p)))
  })

  # ---------------------------------------------------------------------------
  # Grafik diagnostik yang dipakai ulang
  # ---------------------------------------------------------------------------
  plot_resfit <- function(m, warna, ylab = "Residual") {
    plot_ly(x = fitted(m), y = residuals(m), type = "scatter", mode = "markers", text = dat$negara,
            marker = list(color = warna, size = 8, opacity = 0.75, line = list(color = "#FFFFFF", width = 1)),
            hovertemplate = "<b>%{text}</b><br>Prediksi: %{x:.2f}<br>Residual: %{y:.2f}<extra></extra>") |>
      gaya(x = sumbu("Nilai prediksi"), y = sumbu(ylab), legenda = FALSE,
           shapes = list(list(type = "line", x0 = 0, x1 = 1, xref = "paper", y0 = 0, y1 = 0,
                              line = list(color = pal$ink, width = 1, dash = "dot"))))
  }
  plot_qq <- function(m, warna) {
    r <- rstandard(m); o <- order(r); teori <- qnorm(ppoints(length(r)))
    batas <- range(c(teori, r))
    plot_ly() |>
      add_trace(x = batas, y = batas, type = "scatter", mode = "lines", line = list(color = pal$ink, width = 1, dash = "dot"),
                hoverinfo = "skip", showlegend = FALSE) |>
      add_trace(x = teori, y = r[o], type = "scatter", mode = "markers", text = dat$negara[o], showlegend = FALSE,
                marker = list(color = warna, size = 8, opacity = 0.75, line = list(color = "#FFFFFF", width = 1)),
                hovertemplate = "<b>%{text}</b><br>Kuantil teoretis: %{x:.2f}<br>Residual baku: %{y:.2f}<extra></extra>") |>
      gaya(x = sumbu("Kuantil normal teoretis"), y = sumbu("Residual terstandar"), legenda = FALSE)
  }

  # ---------------------------------------------------------------------------
  # Halaman Pemodelan: estimasi model
  # ---------------------------------------------------------------------------
  model_aktif <- reactive(if (is.null(input$model_pilih)) "B1" else input$model_pilih)
  koef_tabel <- reactive({
    k <- model_aktif(); m <- model[[k]]; s <- summary(m)$coefficients; ci <- confint(m, level = 1 - alpha)
    data.frame(param = rownames(s), est = s[, 1], se = s[, 2], t = s[, 3], p = s[, 4], lo = ci[, 1], hi = ci[, 2],
               stringsAsFactors = FALSE, row.names = NULL)
  })
  nama_param <- function(x) {
    x <- gsub("I\\((.*)\\^2\\)", "\\1\u00b2", x); x <- gsub("I\\((.*)\\^3\\)", "\\1\u00b3", x)
    x <- gsub("log_X1", "ln X1", x); x <- gsub("log_X5", "ln X5", x); x <- gsub("_c", "\u1D9C", x, fixed = TRUE)
    x <- gsub("(Intercept)", "Intersep", x, fixed = TRUE)
    x
  }
  output$model_strip <- renderUI({
    k <- model_aktif(); b <- banding[k, ]; m <- model[[k]]
    item <- function(lab, nilai, sub = NULL) div(class = "strip-item", span(class = "strip-label", lab),
                                                  span(class = "strip-nilai", nilai), if (!is.null(sub)) span(class = "strip-sub", sub))
    div(class = "strip",
        div(class = "strip-model", span(class = "titik-model", style = sprintf("background:%s", warna_model[[k]])),
            div(tags$b(paste0(k, " \u00b7 ", info_model[k, "judul"])), span(info_model[k, "peran"]))),
        item("R\u00b2", fmt(b$R2, 4)), item("R\u00b2 adj.", fmt(b$R2_adj, 4)), item("RSE", fmt(b$RSE, 4)),
        item("F simultan", fmt(b$F, 2), paste("p =", fmt_p(b$F_p))),
        item("Obs. / parameter", sprintf("%d / %d", n_obs, b$k)))
  })
  output$model_tafsir <- renderUI({
    k <- model_aktif(); b <- banding[k, ]; m <- model[[k]]
    df1 <- b$k - 1; df2 <- df.residual(m); sel <- 100 * (b$R2 - b$R2_adj); rasio <- n_obs / b$k
    item <- function(ikon, nama, nilai, isi, vonis = NULL, waspada = FALSE)
      div(class = "tafsir-item",
          div(class = "tafsir-atas", ikon_tile(ikon), div(span(class = "tafsir-nama", nama), span(class = "tafsir-nilai", nilai))),
          p(HTML(isi)),
          if (!is.null(vonis)) span(class = paste("tafsir-vonis", if (waspada) "waspada" else "baik"), icon(if (waspada) "triangle-exclamation" else "check"), vonis))
    div(class = "kartu tafsir",
        div(class = "kartu-kepala", div(h3(class = "kartu-judul", "Interpretasi nilai statistik"),
            p(class = "kartu-sub", sprintf("Arti setiap ukuran kebaikan model %s. Respons model adalah ln Y, yaitu logaritma natural angka kematian balita.", k)))),
        div(class = "tafsir-grid",
            item("chart-pie", "Koefisien determinasi (R²)", fmt(b$R2, 4),
                 sprintf("Model menjelaskan <b>%s%%</b> variasi ln Y antarnegara. Sisanya, %s%%, tidak dijelaskan oleh model, yaitu pengaruh faktor di luar model dan variasi acak.",
                         fmt(100 * b$R2, 1), fmt(100 - 100 * b$R2, 1))),
            item("sliders", "R² terkoreksi", fmt(b$R2_adj, 4),
                 sprintf("R² yang dikoreksi menurut banyaknya suku prediktor (%d). Selisihnya dengan R² hanya <b>%s poin persentase</b>, %s",
                         df1, fmt(sel, 2),
                         if (sel < 2) "sehingga tingginya R² bukan akibat banyaknya prediktor." else "sehingga sebagian R² mungkin hanya akibat banyaknya prediktor.")),
            item("ruler", "Galat baku residual (RSE)", fmt(b$RSE, 4),
                 sprintf("Simpangan baku residual pada skala ln Y. Pada skala asli, nilai aktual umumnya berada dalam faktor pengali sekitar <b>%s</b> dari nilai prediksi (sekitar %s%% di atas atau di bawahnya). Semakin kecil, semakin tepat.",
                         fmt(exp(b$RSE), 2), fmt(100 * (exp(b$RSE) - 1), 0))),
            item("flask", "Uji simultan (F)", fmt(b$F, 2),
                 sprintf("H<sub>0</sub>: seluruh koefisien prediktor bernilai nol. Dengan derajat bebas (%d; %d), p = %s %s",
                         df1, df2, fmt_p(b$F_p),
                         if (b$F_p < alpha) "< 0,05, sehingga H<sub>0</sub> ditolak: prediktor secara bersama-sama berpengaruh signifikan terhadap ln Y." else "≥ 0,05, sehingga H<sub>0</sub> gagal ditolak."),
                 if (b$F_p < alpha) "Signifikan" else "Tidak signifikan", waspada = b$F_p >= alpha),
            item("hashtag", "Observasi per parameter", sprintf("%d / %d", n_obs, b$k),
                 sprintf("%d negara dipakai untuk mengestimasi %d parameter (termasuk intersep), atau sekitar <b>%s observasi per parameter</b>, dengan derajat bebas residual %d. Sebagai acuan umum, 10–15 observasi per parameter sudah memadai.",
                         n_obs, b$k, fmt(rasio, 1), df2),
                 if (rasio >= 10) "Memadai" else "Terbatas", waspada = rasio < 10)))
  })
  output$model_persamaan <- renderUI({
    t <- koef_tabel(); k <- model_aktif()
    angka <- function(v) if (abs(v) < 1e-3) gsub(".", ",", formatC(v, format = "e", digits = 3), fixed = TRUE) else fmt(v, 4)
    suku <- vapply(seq_len(nrow(t))[-1], function(i) {
      v <- t$est[i]
      sprintf("<span class='suku'>%s %s\u00b7%s</span>", if (v < 0) "\u2212" else "+", angka(abs(v)), nama_param(t$param[i]))
    }, character(1))
    catatan_pusat <- if (k != "RLB") sprintf("<p class='persamaan-catatan'>\u1D9C = dipusatkan pada rata-rata %d negara (X \u2212 X\u0304).</p>", n_obs) else ""
    HTML(sprintf("<div class='persamaan'><span class='persamaan-kiri'>ln \u0176 =</span> <span class='suku'>%s</span> %s</div>%s",
                 angka(t$est[1]), paste(suku, collapse = " "), catatan_pusat))
  })
  output$teks_uji_t <- renderUI({
    t <- koef_tabel()[-1, ]; df2 <- df.residual(model[[model_aktif()]])
    HTML(sprintf("Pita abu-abu = tidak signifikan (|t| < %s, df = %d). Signifikan: <b>%s</b>.", fmt(qt(1 - alpha / 2, df2), 3), df2,
                 paste(nama_param(t$param[t$p < alpha]), collapse = ", ")))
  })
  output$plot_t <- renderPlotly({
    t <- koef_tabel()[-1, ]; df2 <- df.residual(model[[model_aktif()]]); tk <- qt(1 - alpha / 2, df2)
    t$lab <- nama_param(t$param); t$sig <- t$p < alpha
    t <- t[order(t$t), ]
    plot_ly(x = t$t, y = t$lab, type = "bar", orientation = "h",
            marker = list(color = ifelse(t$sig, pal$rust_d, pal$neutral), line = list(color = "#FFFFFF", width = 2)),
            customdata = paste0("Estimasi ", vapply(t$est, function(v) format(signif(v, 4)), ""),
                                "<br>SE ", vapply(t$se, function(v) format(signif(v, 3)), ""), "<br>p = ", fmt_p(t$p)),
            hovertemplate = "<b>%{y}</b><br>t = %{x:.2f}<br>%{customdata}<extra></extra>") |>
      gaya(x = sumbu("Statistik t"), y = sumbu(NULL, categoryorder = "array", categoryarray = t$lab), legenda = FALSE,
           shapes = list(
             list(type = "rect", x0 = -tk, x1 = tk, y0 = 0, y1 = 1, yref = "paper", fillcolor = "rgba(205,191,185,0.18)", line = list(width = 0), layer = "below"),
             list(type = "line", x0 = 0, x1 = 0, y0 = 0, y1 = 1, yref = "paper", line = list(color = pal$ink, width = 1))))
  })
  output$tabel_koef <- renderReactable({
    t <- koef_tabel()
    t$param <- nama_param(t$param)
    angka_ci <- function(v) {
      if (abs(v) < 1e-6) return(gsub(".", ",", formatC(v, format = "e", digits = 2), fixed = TRUE))
      x <- gsub(".", ",", formatC(v, format = "fg", digits = 4), fixed = TRUE)
      sub("^-", "\u2212", trimws(x))
    }
    angka <- function(v) if (abs(v) < 1e-3 && v != 0) gsub(".", ",", formatC(v, format = "e", digits = 3), fixed = TRUE) else fmt_min(v, 4)
    kol <- list(
      param = colDef(name = "Suku", minWidth = 110, style = list(fontWeight = 600)),
      est = colDef(name = "Estimasi", align = "right", minWidth = 86, cell = angka),
      se = colDef(show = FALSE), t = colDef(show = FALSE),
      lo = colDef(name = "CI 95%", align = "right", minWidth = 150,
                  cell = function(v, i) paste0("[", angka_ci(t$lo[i]), "; ", angka_ci(t$hi[i]), "]")),
      hi = colDef(show = FALSE),
      p = colDef(name = "p", align = "right", minWidth = 80, cell = function(v) span(class = if (v < alpha) "teks-ok" else "teks-redup", fmt_p(v))))
    # Efek pada Y asli: suku ln (per kenaikan 1%) dan X2-X4 (per kenaikan 1 poin persen); suku X1 dan kuadrat tidak tunggal
    suku <- sub("\u1D9C$", "", t$param)
    t$efek <- ifelse(suku %in% c("ln X1", "ln X5"), 100 * (1.01^t$est - 1), ifelse(suku %in% c("X2", "X3", "X4"), 100 * (exp(t$est) - 1), NA))
    kol$efek <- colDef(name = "Efek pada Y", align = "right", minWidth = 92,
                       cell = function(v) if (is.na(v)) "\u2014" else paste0(fmt_tanda(v, 2), "%"))
    urutan <- intersect(c("param", "est", "lo", "p", "efek", "se", "t", "hi"), names(t))
    reactable(t[, urutan], defaultColDef = colDef(minWidth = 64), sortable = FALSE, columns = kol[urutan], compact = TRUE)
  })
  output$model_asumsi <- renderUI({
    k <- model_aktif(); a <- asumsi[[k]]
    kotak <- function(ikon, judul, uji, nilai, lolos, ket) {
      div(class = paste("asumsi", if (lolos) "is-ok" else "is-gagal"),
          div(class = "asumsi-atas", ikon_tile(ikon),
              span(class = paste("status", if (lolos) "ok" else "gagal"), icon(if (lolos) "check" else "xmark"),
                   if (lolos) "Terpenuhi" else "Tidak terpenuhi")),
          h4(judul), div(class = "asumsi-uji", uji), div(class = "asumsi-nilai", nilai), p(ket))
    }
    div(class = "asumsi-baris",
        kotak("bell", "Normalitas", "Shapiro-Wilk", sprintf("W = %s \u00b7 p = %s", fmt(a$SW_W, 4), fmt_p(a$SW_p)), a$SW_p >= alpha,
              sprintf("Jarque-Bera p = %s", fmt_p(a$JB_p))),
        kotak("arrows-left-right-to-line", "Homoskedastisitas", "Breusch-Pagan", sprintf("BP = %s \u00b7 p = %s", fmt(a$BP, 3), fmt_p(a$BP_p)),
              a$BP_p >= alpha, "Varians residual konstan bila p \u2265 0,05"),
        kotak("link", "Non-multikolinearitas", "VIF maksimum", sprintf("VIF = %s", fmt(a$VIF_maks, 2)), a$VIF_maks < 10,
              sprintf("Tertinggi pada %s", nama_param(names(which.max(a$VIF))))),
        kotak("wave-square", "Linearitas", "Ramsey RESET", sprintf("F = %s \u00b7 p = %s", fmt(a$RESET, 3), fmt_p(a$RESET_p)),
              a$RESET_p >= alpha, if (a$RESET_p >= alpha && a$RESET_p < 0.1) "Lolos tipis: p hanya sedikit di atas 0,05" else "Kelengkungan yang belum tertangkap bila p < 0,05"))
  })
  output$plot_resfit <- renderPlotly(plot_resfit(model[[model_aktif()]], warna = warna_model[[model_aktif()]]))
  output$plot_qq <- renderPlotly(plot_qq(model[[model_aktif()]], warna = warna_model[[model_aktif()]]))
  output$plot_vif <- renderPlotly({
    v <- asumsi[[model_aktif()]]$VIF; lab <- nama_param(names(v)); o <- order(v)
    plot_ly(x = v[o], y = lab[o], type = "bar", orientation = "h",
            marker = list(color = ifelse(v[o] >= 10, pal$bad, warna_model[[model_aktif()]]), line = list(color = "#FFFFFF", width = 2)),
            hovertemplate = "%{y}<br>VIF = %{x:.2f}<extra></extra>") |>
      gaya(x = sumbu("VIF", range = c(0, max(11, max(v) * 1.1))), y = sumbu(NULL, categoryorder = "array", categoryarray = lab[o]),
           legenda = FALSE, shapes = list(list(type = "line", x0 = 10, x1 = 10, y0 = 0, y1 = 1, yref = "paper",
                                               line = list(color = pal$bad, width = 1.5, dash = "dash"))))
  })

  # ---------------------------------------------------------------------------
  # Halaman Simulator
  # ---------------------------------------------------------------------------
  observeEvent(input$sim_negara, {
    kd <- input$sim_negara
    r <- if (nzchar(kd)) dat[dat$kode == kd, ] else data.frame(X1 = median(dat$X1), X2 = median(dat$X2), X3 = median(dat$X3),
                                                                X4 = median(dat$X4), X5 = median(dat$X5))
    updateSliderInput(session, "sim_lx1", value = round(log(r$X1), 2))
    updateSliderInput(session, "sim_x2", value = round(r$X2, 1)); updateSliderInput(session, "sim_x3", value = round(r$X3, 1))
    updateSliderInput(session, "sim_x4", value = round(r$X4)); updateSliderInput(session, "sim_x5", value = round(r$X5, 1))
  }, ignoreInit = TRUE)

  profil <- reactive({
    req(input$sim_lx1)
    list(X1 = exp(input$sim_lx1), X2 = input$sim_x2, X3 = input$sim_x3, X4 = input$sim_x4, X5 = input$sim_x5)
  })
  profil_d <- debounce(profil, 120)
  negara_cocok <- reactive({
    kd <- input$sim_negara; if (is.null(kd) || !nzchar(kd)) return(NULL)
    r <- dat[dat$kode == kd, ]; p <- profil()
    sama <- abs(log(p$X1) - log(r$X1)) < 0.006 && abs(p$X2 - r$X2) < 0.06 && abs(p$X3 - r$X3) < 0.06 &&
      abs(p$X4 - r$X4) < 0.6 && abs(p$X5 - r$X5) < 0.06
    if (sama) r else NULL
  })
  output$sim_x1_label <- renderText(fmt_usd(profil()$X1))

  output$plot_kurva <- renderPlotly({
    p <- profil_d(); mods <- input$sim_model
    validate(need(length(mods) > 0, "Pilih minimal satu model di panel Tampilan."))
    skala_y <- input$sim_skala; ubah <- if (skala_y == "y") exp else identity
    x1g <- sort(unique(c(exp(seq(log(min(dat$X1)), log(max(dat$X1)), length.out = 160)),
                         seq(min(dat$X1), max(dat$X1), length.out = 160))))
    nd <- siapkan_profil(x1g, p$X2, p$X3, p$X4, p$X5)
    fig <- plot_ly() |>
      add_trace(x = dat$X1, y = ubah(dat$log_Y), type = "scatter", mode = "markers", name = "Data negara",
                text = dat$negara, marker = list(color = "#D9CBC4", size = 7, opacity = 0.6),
                hovertemplate = "<b>%{text}</b><br>X1: %{x:,.0f}<br>Aktual: %{y:.2f}<extra>prediktor lain berbeda</extra>")
    nd0 <- siapkan_profil(p$X1, p$X2, p$X3, p$X4, p$X5)
    for (k in mods) {
      pr <- prediksi(k, nd)
      w <- warna_model[[k]]
      if (isTRUE(input$sim_pi)) {
        fig <- fig |> add_trace(x = c(x1g, rev(x1g)), y = ubah(c(pr$pi_hi, rev(pr$pi_lo))), type = "scatter", mode = "lines",
                                fill = "toself", fillcolor = paste0(w, "14"), line = list(width = 0), hoverinfo = "skip",
                                showlegend = FALSE, legendgroup = k)
      }
      fig <- fig |>
        add_trace(x = c(x1g, rev(x1g)), y = ubah(c(pr$ci_hi, rev(pr$ci_lo))), type = "scatter", mode = "lines",
                  fill = "toself", fillcolor = paste0(w, "2E"), line = list(width = 0), hoverinfo = "skip",
                  showlegend = FALSE, legendgroup = k) |>
        add_trace(x = x1g, y = ubah(pr$fit), type = "scatter", mode = "lines", name = k, legendgroup = k,
                  line = list(color = w, width = 2.5),
                  hovertemplate = paste0("<b>", k, "</b><br>X1: %{x:,.0f}<br>Prediksi: %{y:.2f}<extra></extra>"))
      p0 <- prediksi(k, nd0)
      fig <- fig |> add_trace(x = p$X1, y = ubah(p0$fit), type = "scatter", mode = "markers", legendgroup = k, showlegend = FALSE,
                              marker = list(color = w, size = 12, line = list(color = "#FFFFFF", width = 2.5)),
                              hovertemplate = paste0("<b>", k, " di profil ini</b><br>Prediksi: %{y:.2f}<extra></extra>"))
    }
    bentuk <- list(list(type = "line", x0 = p$X1, x1 = p$X1, y0 = 0, y1 = 1, yref = "paper",
                        line = list(color = pal$ink, width = 1.2, dash = "dot")))
    catat <- list()
    if ("B1" %in% mods) {
      bentuk[[2]] <- list(type = "rect", x0 = titik_balik_B1, x1 = max(dat$X1), y0 = 0, y1 = 1, yref = "paper",
                          fillcolor = "rgba(154,52,18,0.06)", line = list(width = 0), layer = "below")
      catat[[1]] <- list(x = if (input$sim_sumbu == "log") log10(titik_balik_B1) else titik_balik_B1, y = 1, yref = "paper",
                         text = "B1 berbalik naik (artefak parabola)", showarrow = FALSE, xanchor = "left", yanchor = "top",
                         xshift = 6, font = list(size = 11, color = pal$rust_d))
    }
    laby <- if (skala_y == "y") "Prediksi kematian balita (per 1.000)" else "Prediksi ln Y"
    fig |> gaya(x = sumbu("Belanja kesehatan per kapita, X1 (US$ PPP)", type = if (input$sim_sumbu == "log") "log" else "linear"),
                y = sumbu(laby, rangemode = "tozero"), shapes = bentuk, annotations = catat, hovermode = "closest")
  })

  output$sim_kartu <- renderUI({
    p <- profil_d(); mods <- input$sim_model; req(length(mods) > 0)
    nd0 <- siapkan_profil(p$X1, p$X2, p$X3, p$X4, p$X5); aktual <- negara_cocok()
    div(class = "prediksi-baris", lapply(mods, function(k) {
      pr <- prediksi(k, nd0); e <- elastisitas(k, p$X1)
      lev_tinggi <- pr$lev > 2 * length(coef(model[[k]])) / n_obs
      div(class = "prediksi", style = sprintf("--warna:%s", warna_model[[k]]),
          div(class = "prediksi-kepala", span(class = "titik-model", style = sprintf("background:%s", warna_model[[k]])),
              tags$b(k), span(info_model[k, "judul"])),
          div(class = "prediksi-nilai", fmt(exp(pr$fit), 1), span("per 1.000")),
          div(class = "prediksi-rinci",
              div(span("CI 95%"), tags$b(sprintf("%s\u2013%s", fmt(exp(pr$ci_lo), 1), fmt(exp(pr$ci_hi), 1)))),
              div(span("PI 95%"), tags$b(sprintf("%s\u2013%s", fmt(exp(pr$pi_lo), 1), fmt(exp(pr$pi_hi), 1)))),
              div(span("Belanja +1%"), tags$b(paste0(fmt_tanda(e, 2), "%")))),
          if (!is.null(aktual)) div(class = "prediksi-aktual", sprintf("Aktual %s: %s (selisih %s)", aktual$kode, fmt(aktual$Y, 1),
                                                                      fmt_tanda(aktual$Y - exp(pr$fit), 1))),
          if (lev_tinggi) div(class = "prediksi-awas", icon("triangle-exclamation"), "Profil jauh dari data (leverage tinggi)"))
    }))
  })
  output$sim_catatan <- renderUI({
    p <- profil_d(); mods <- input$sim_model; pesan <- list()
    if ("B1" %in% mods && p$X1 > titik_balik_B1)
      pesan <- c(pesan, list(sprintf("Belanja %s melewati titik balik B1 (%s). Kenaikan prediksi B1 di sini adalah artefak bentuk parabola, bukan berarti belanja lebih tinggi menaikkan kematian balita.",
                                     fmt_usd(p$X1), fmt_usd(titik_balik_B1))))
    if (!is.null(input$sim_negara) && nzchar(input$sim_negara) && is.null(negara_cocok()))
      pesan <- c(pesan, list("Profil sudah diubah dari nilai asli negara terpilih, jadi nilai aktual tidak ditampilkan."))
    pesan <- c(pesan, list("Semua prediksi bersifat asosiatif. exp(prediksi ln Y) adalah median kondisional, bukan rata-rata."))
    div(class = "catatan-daftar", lapply(pesan, function(t) div(class = "catatan", icon("circle-info"), div(t))))
  })

  # ---------------------------------------------------------------------------
  # Halaman Pemodelan: perbandingan model
  # ---------------------------------------------------------------------------
  output$tabel_banding <- renderReactable({
    t <- banding; rownames(t) <- NULL; t$model <- paste0(t$kode, " \u00b7 ", info_model[t$kode, "judul"])
    sorot <- function(kol, fungsi = which.min) function(value, index)
      if (index == fungsi(t[[kol]])) list(background = "#FBE3D8", fontWeight = 700)
    p_sel <- function(value) span(class = if (value >= alpha) "teks-ok" else "teks-gagal", fmt_p(value))
    t <- t[match(urut_model, t$kode), ]
    reactable(t[, c("model", "k", "R2", "R2_adj", "AIC", "BIC", "CV", "SW_p", "BP_p", "RESET_p", "VIF_maks")],
              sortable = FALSE, defaultColDef = colDef(minWidth = 64), columns = list(
                model = colDef(name = "Model", minWidth = 180, cell = function(v, i)
                  span(class = "sel-model", span(class = "titik-model", style = sprintf("background:%s", warna_model[[t$kode[i]]])), v)),
                k = colDef(name = "k", width = 44, align = "center"),
                R2 = colDef(name = "R\u00b2", cell = function(v) fmt(v, 4), style = sorot("R2", which.max)),
                R2_adj = colDef(name = "R\u00b2 adj.", cell = function(v) fmt(v, 4), style = sorot("R2_adj", which.max)),
                AIC = colDef(cell = function(v) fmt(v, 1), style = sorot("AIC")),
                BIC = colDef(cell = function(v) fmt(v, 1), style = sorot("BIC")),
                CV = colDef(name = "CV ln Y", cell = function(v) fmt(v, 4), style = sorot("CV")),
                SW_p = colDef(name = "SW p", cell = p_sel), BP_p = colDef(name = "BP p", cell = p_sel),
                RESET_p = colDef(name = "RESET p", cell = p_sel),
                VIF_maks = colDef(name = "VIF maks", cell = function(v) fmt(v, 2))))
  })
  output$plot_cv <- renderPlotly({
    t <- banding[order(banding$CV, decreasing = TRUE), ]
    plot_ly(x = t$CV, y = t$kode, type = "bar", orientation = "h", text = fmt(t$CV, 3), textposition = "outside",
            textfont = list(color = pal$ink, size = 12), cliponaxis = FALSE,
            marker = list(color = warna_model[t$kode], line = list(color = "#FFFFFF", width = 2)),
            hovertemplate = "<b>%{y}</b><br>CV-RMSE ln Y = %{x:.4f}<extra></extra>") |>
      gaya(x = sumbu("RMSE validasi silang (skala ln Y)", range = c(0, max(t$CV) * 1.15)),
           y = sumbu(NULL, categoryorder = "array", categoryarray = t$kode), legenda = FALSE)
  })
  output$tabel_uji_f <- renderReactable({
    reactable(tab_uji_f, sortable = FALSE, compact = TRUE, defaultColDef = colDef(minWidth = 60), columns = list(
      Langkah = colDef(minWidth = 180, style = list(fontWeight = 600)),
      dSSE = colDef(name = "\u0394SSE", align = "right", cell = function(v) fmt(v, 3)),
      df = colDef(name = "q", width = 40, align = "center"),
      F = colDef(align = "right", cell = function(v) fmt(v, 2)),
      p = colDef(align = "right", minWidth = 84, cell = function(v) span(class = if (v < alpha) "teks-ok" else "teks-gagal", fmt_p(v)))))
  })
  output$tabel_kandidat <- renderReactable({
    reactable(tab_kandidat, sortable = FALSE, compact = TRUE, defaultColDef = colDef(minWidth = 56), columns = list(
      Kandidat = colDef(minWidth = 120, style = list(fontWeight = 600)),
      Induk = colDef(width = 54, align = "center"),
      F = colDef(align = "right", cell = function(v) fmt(v, 2)),
      p = colDef(align = "right", cell = function(v) fmt_p(v)),
      VIF_maks = colDef(name = "VIF maks", align = "right", cell = function(v)
        span(class = if (v >= 10) "teks-gagal" else NULL, fmt(v, 2))),
      Keputusan = colDef(name = "Alasan ditolak", minWidth = 130, style = list(color = pal$muted, fontSize = "12px"))))
  })

  # ---------------------------------------------------------------------------
  # Halaman Sensitivitas (observasi berpengaruh)
  # ---------------------------------------------------------------------------
  peng_model <- reactive(if (is.null(input$peng_model)) "B1" else input$peng_model)
  keluar <- reactive(if (is.null(input$peng_keluar)) character(0) else input$peng_keluar)
  atur_keluar <- function(kode) updateSelectizeInput(session, "peng_keluar", selected = kode)
  observeEvent(input$peng_semua, atur_keluar(character(0)))
  teratas <- function(n) { cd <- diag_model[[peng_model()]]; cd$kode[order(cd$cook, decreasing = TRUE)[seq_len(n)]] }
  observeEvent(input$peng_top1, atur_keluar(teratas(1)))
  observeEvent(input$peng_top3, atur_keluar(teratas(3)))
  observeEvent(input$peng_4n, {
    cd <- diag_model[[peng_model()]]; atur_keluar(cd$kode[cd$cook > 4 / n_obs])
  })
  ganti_titik <- function(ev) {
    if (is.null(ev) || !length(ev)) return()
    kd <- if (!is.null(ev$customdata) && !is.na(ev$customdata[[1]])) ev$customdata[[1]] else ev$x[[1]]
    kd <- as.character(kd); if (!kd %in% dat$kode) return()
    sek <- keluar()
    atur_keluar(if (kd %in% sek) setdiff(sek, kd) else c(sek, kd))
  }
  observeEvent(input[["plotly_click-cook"]], ganti_titik(event_data("plotly_click", source = "cook", priority = "event")))
  observeEvent(input[["plotly_click-levres"]], ganti_titik(event_data("plotly_click", source = "levres", priority = "event")))

  refit <- reactive({
    k <- peng_model(); ex <- keluar()
    d2 <- dat[!dat$kode %in% ex, ]
    validate(need(nrow(d2) > 20, "Terlalu banyak negara dikeluarkan."))
    m2 <- lm(rumus[[k]], data = d2)   # kolom terpusat tetap memakai rata-rata 176 negara
    list(k = k, m = m2, d = d2, ex = ex)
  })
  ukuran <- function(m, k) {
    s <- summary(m); cf <- s$coefficients
    nama_x2 <- if ("X2" %in% rownames(cf)) "X2" else "X2_c"
    tp <- if (k == "B1") {
      b <- coef(m); rata[["X1"]] - b[["X1_c"]] / (2 * b[["I(X1_c^2)"]])
    } else NA
    list(n = nobs(m), R2 = s$r.squared, RESET_p = resettest(m, power = 2:3, type = "fitted")$p.value,
         p_X2 = cf[nama_x2, 4], b_X2 = cf[nama_x2, 1], tp = tp)
  }
  output$peng_kpi <- renderUI({
    r <- refit(); a <- ukuran(model[[r$k]], r$k); b <- ukuran(r$m, r$k)
    sig <- function(p) if (p < alpha) "signifikan" else "tidak signifikan"
    berubah_x2 <- (a$p_X2 < alpha) != (b$p_X2 < alpha)
    kotak <- function(lab, sebelum, sesudah, sub = NULL, awas = FALSE)
      div(class = paste("banding-kpi", if (awas) "is-awas"), span(class = "strip-label", lab),
          div(class = "banding-nilai", span(class = "sebelum", sebelum), icon("arrow-right"), tags$b(sesudah)),
          if (!is.null(sub)) span(class = "strip-sub", sub))
    div(class = "banding-baris",
        kotak("Negara", n_obs, b$n, if (length(r$ex)) paste(length(r$ex), "dikeluarkan") else "tanpa pengecualian"),
        kotak("R\u00b2", fmt(a$R2, 4), fmt(b$R2, 4)),
        kotak("RESET p", fmt_p(a$RESET_p), fmt_p(b$RESET_p), if (b$RESET_p < alpha) "linearitas tetap ditolak" else "linearitas tidak ditolak",
              awas = (a$RESET_p < alpha) != (b$RESET_p < alpha)),
        kotak("p sanitasi (X2)", fmt_p(a$p_X2), fmt_p(b$p_X2), if (berubah_x2) "kesimpulan berubah!" else sig(b$p_X2), awas = berubah_x2),
        if (r$k == "B1") kotak("Titik balik B1", fmt_usd(a$tp), fmt_usd(b$tp))
        else kotak("Elastisitas di median", paste0(fmt_min(elastisitas(r$k, median(dat$X1)), 3), "%"),
                   paste0(fmt_min(elastisitas(r$k, median(dat$X1), coef(r$m)), 3), "%"), "belanja +1% (X1 = median)"))
  })
  output$teks_cook <- renderUI({
    cd <- diag_model[[peng_model()]]
    HTML(sprintf("30 negara dengan D terbesar dari %d. Garis putus = 4/n = %s; %d negara melewatinya. Maksimum %s (%s), %s 1.",
                 n_obs, fmt(4 / n_obs, 4), sum(cd$cook > 4 / n_obs), fmt(max(cd$cook), 3), cd$negara[which.max(cd$cook)],
                 if (max(cd$cook) < 1) "masih di bawah batas" else "melewati batas"))
  })
  output$plot_cook <- renderPlotly({
    k <- peng_model(); cd <- diag_model[[k]]; ex <- keluar()
    t <- cd[order(cd$cook, decreasing = TRUE)[1:30], ]
    keluar_ <- t$kode %in% ex; atas <- t$cook > 4 / n_obs
    warna <- ifelse(keluar_, "#FFFFFF", ifelse(atas, warna_model[[k]], pal$neutral))
    garis <- ifelse(keluar_, pal$muted, "#FFFFFF")
    sx <- unlist(lapply(t$kode, function(z) c(z, z, NA))); sy <- unlist(lapply(t$cook, function(z) c(0, z, NA)))
    plot_ly(source = "cook") |>
      add_trace(x = sx, y = sy, customdata = sx, type = "scatter", mode = "lines", line = list(color = "#E3D5CF", width = 2), hoverinfo = "none") |>
      add_trace(x = t$kode, y = t$cook, type = "scatter", mode = "markers", customdata = t$kode, text = t$negara,
                marker = list(color = warna, size = 12, line = list(color = garis, width = 2)),
                hovertemplate = "<b>%{text}</b><br>Cook's D = %{y:.4f}<br>Klik untuk keluarkan/masukkan<extra></extra>") |>
      gaya(x = sumbu(NULL, categoryorder = "array", categoryarray = t$kode, tickangle = -45, tickfont = list(size = 10, color = pal$muted)),
           y = sumbu("Cook's distance", rangemode = "tozero"), legenda = FALSE,
           shapes = list(list(type = "line", x0 = 0, x1 = 1, xref = "paper", y0 = 4 / n_obs, y1 = 4 / n_obs,
                              line = list(color = pal$ink, width = 1.2, dash = "dash"))),
           annotations = list(list(x = 1, xref = "paper", y = 4 / n_obs, text = "4/n", showarrow = FALSE, xanchor = "right",
                                   yanchor = "bottom", font = list(size = 11, color = pal$ink)))) |>
      event_register("plotly_click")
  })
  output$plot_levres <- renderPlotly({
    k <- peng_model(); cd <- diag_model[[k]]; ex <- keluar(); p <- length(coef(model[[k]]))
    keluar_ <- cd$kode %in% ex
    plot_ly(source = "levres") |>
      add_trace(x = cd$leverage, y = cd$stud, type = "scatter", mode = "markers", customdata = cd$kode, text = cd$negara,
                marker = list(size = 6 + 60 * sqrt(cd$cook), sizemode = "diameter",
                              color = ifelse(keluar_, "#FFFFFF", warna_model[[k]]), opacity = 0.8,
                              line = list(color = ifelse(keluar_, pal$muted, "#FFFFFF"), width = 1.5)),
                hovertemplate = "<b>%{text}</b><br>Leverage %{x:.3f}<br>Residual student %{y:.2f}<extra></extra>") |>
      gaya(x = sumbu("Leverage (h\u1D62\u1D62)"), y = sumbu("Residual terstudentisasi"), legenda = FALSE,
           shapes = list(
             list(type = "line", x0 = 2 * p / n_obs, x1 = 2 * p / n_obs, y0 = 0, y1 = 1, yref = "paper", line = list(color = pal$ink, width = 1, dash = "dash")),
             list(type = "line", x0 = 0, x1 = 1, xref = "paper", y0 = 2, y1 = 2, line = list(color = pal$ink, width = 1, dash = "dot")),
             list(type = "line", x0 = 0, x1 = 1, xref = "paper", y0 = -2, y1 = -2, line = list(color = pal$ink, width = 1, dash = "dot"))),
           annotations = list(list(x = 2 * p / n_obs, y = 1, yref = "paper", text = "2p/n", showarrow = FALSE, xanchor = "left",
                                   xshift = 4, yanchor = "top", font = list(size = 11, color = pal$ink)))) |>
      event_register("plotly_click")
  })
  output$tabel_peng <- renderReactable({
    r <- refit(); a <- summary(model[[r$k]])$coefficients; b <- summary(r$m)$coefficients
    t <- data.frame(param = nama_param(rownames(a)), est_a = a[, 1], p_a = a[, 4], est_b = b[, 1], p_b = b[, 4], row.names = NULL)
    t$ubah <- ifelse(abs(t$est_a) > 1e-12, 100 * (t$est_b - t$est_a) / abs(t$est_a), NA)
    t$status <- ifelse((t$p_a < alpha) == (t$p_b < alpha), "tetap", ifelse(t$p_b < alpha, "jadi signifikan", "hilang"))
    angka <- function(v) if (abs(v) < 1e-3 && v != 0) gsub(".", ",", formatC(v, format = "e", digits = 3), fixed = TRUE) else fmt_min(v, 4)
    reactable(t, sortable = FALSE, compact = TRUE, defaultColDef = colDef(minWidth = 64), columns = list(
      param = colDef(name = "Suku", minWidth = 80, style = list(fontWeight = 600)),
      est_a = colDef(name = "Est. 176", align = "right", cell = angka),
      p_a = colDef(name = "p 176", align = "right", cell = function(v) fmt_p(v)),
      est_b = colDef(name = "Est. skenario", align = "right", minWidth = 84, cell = angka),
      p_b = colDef(name = "p skenario", align = "right", minWidth = 76, cell = function(v) fmt_p(v)),
      ubah = colDef(name = "\u0394", align = "right", cell = function(v) if (is.na(v)) "\u2014" else paste0(fmt_tanda(v, 1), "%")),
      status = colDef(name = "Status", minWidth = 112, cell = function(v)
        span(class = paste("status", switch(v, tetap = "netral", `jadi signifikan` = "ok", hilang = "gagal")), v))))
  })
  output$peng_teks <- renderUI({
    r <- refit()
    if (!length(r$ex)) return(p(sprintf("Belum ada negara yang dikeluarkan. Negara paling berpengaruh pada model %s adalah %s. Pilih skenario cepat, cari negara, atau klik titik di grafik.",
                                       r$k, dat$negara[dat$kode == teratas(1)])))
    a <- summary(model[[r$k]])$coefficients; b <- summary(r$m)$coefficients
    berubah <- rownames(a)[(a[, 4] < alpha) != (b[, 4] < alpha)]
    ua <- ukuran(model[[r$k]], r$k); ub <- ukuran(r$m, r$k)
    tagList(
      p(sprintf("Tanpa %s, model %s diestimasi ulang pada %d negara.", paste(r$ex, collapse = ", "), r$k, nobs(r$m))),
      p(if (length(berubah)) HTML(sprintf("Kesimpulan signifikansi <b>berubah</b> untuk: %s. Temuan pada suku ini peka terhadap komposisi sampel.",
                                          paste(nama_param(berubah), collapse = ", ")))
        else "Tidak ada suku yang berubah status signifikansinya: kesimpulan model tahan terhadap pengecualian ini."),
      p(sprintf("RESET p berubah dari %s menjadi %s.", fmt_p(ua$RESET_p), fmt_p(ub$RESET_p))),
      p(class = "kartu-catatan", sprintf("Mengeluarkan negara hanya untuk uji sensitivitas. Analisis utama tetap memakai %d negara karena nilai ekstrem itu data nyata.", n_obs)))
  })

  # ---------------------------------------------------------------------------
  # Panduan per halaman
  # ---------------------------------------------------------------------------
  isi_panduan <- list(
    home = c("Pilih variabel di atas peta, lalu klik negara untuk melihat profilnya. Profil juga bisa dipilih lewat kotak pencarian di samping peta.",
             "Bagian Konteks dan SDGs menjelaskan arti angka kematian balita dan Target 3.2.",
             "Temuan utama ditulis dengan bahasa sederhana; tombol di tiap kartu membuka halaman hasil terkait."),
    data = c("Kamus variabel menjelaskan arti, satuan, sebaran, posisi Indonesia, dan kode WDI tiap variabel.",
             "Gunakan filter region dan pendapatan di kanan atas untuk menyaring tabel.",
             "Kotak pencarian menerima nama negara atau kode ISO3. Tombol CSV mengunduh data sesuai filter atau data lengkap."),
    eksplorasi = c("Histogram menunjukkan bentuk sebaran; ganti skala ke log untuk melihat efek transformasi.",
                   "Boxplot membandingkan sebaran antarkelompok pendapatan atau region.",
                   "Pada grafik hubungan, selisih besar antara Pearson dan Spearman menandakan hubungan melengkung. Filter di kanan atas berlaku di seluruh halaman ini."),
    pemodelan = c("Bagian atas merangkum empat langkah pemilihan model hingga B1 terpilih.",
                  "Pilih model (B1, A1, RLB, B0) untuk melihat ukuran kebaikan, koefisien, dan empat uji asumsi klasiknya.",
                  "Rincian teknis (bentuk data, delapan kombinasi, uji F, kandidat yang ditolak) dapat dibuka di bagian paling bawah."),
    simulator = c("Pilih negara untuk mengisi semua penggeser, atau atur sendiri.",
                  "Pita warna adalah interval kepercayaan 95%; centang interval prediksi untuk ketidakpastian satu negara.",
                  sprintf("Area berarsir menandai wilayah di atas titik balik B1 (%s; %d negara) yang tidak ditafsirkan.", fmt_usd(titik_balik_B1), n_atas_B1)),
    pengaruh = c("Klik titik di grafik untuk mengeluarkan atau memasukkan kembali negara.",
                 "Skenario cepat mengikuti uji sensitivitas di laporan (Bab 10.2 dan 17.2).",
                 "Kartu bertanda oranye menunjukkan kesimpulan yang berubah."),
    tentang = c("Identitas proyek, anggota Kelompok 10 beserta NIM, langkah analisis, kesimpulan, dan sumber data.",
                "Rincian lengkap perhitungan ada di laporan Rmd dan PDF.")
  )
  output$panduan_isi <- renderUI({
    h <- if (is.null(input$nav) || !input$nav %in% halaman_id) "home" else input$nav
    judul <- c(home = "Home", data = "Data", eksplorasi = "Eksplorasi", pemodelan = "Pemodelan regresi",
               simulator = "Simulasi prediksi", pengaruh = "Uji sensitivitas", tentang = "Tentang")
    tagList(p(class = "panduan-halaman", judul[[h]]),
            tags$ol(class = "panduan-daftar", lapply(isi_panduan[[h]], tags$li)),
            div(class = "panduan-kaki", icon("keyboard"), "Tekan Esc untuk menutup panduan."))
  })
}
