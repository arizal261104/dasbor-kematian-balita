# =============================================================================
# ui.R: tata letak (sidebar ikon + kartu), tujuh halaman
# =============================================================================

# ---------- Komponen kecil ----------
nav_item <- function(id, label, ikon, aktif = FALSE) {
  tags$button(type = "button", class = paste("navi-item", if (aktif) "is-active"), `data-goto` = id,
              `aria-label` = label, span(class = "navi-ikon", icon(ikon)), span(class = "navi-label", label))
}
kepala <- function(judul1, judul2, sub = NULL, kanan = NULL) {
  div(class = "kepala",
      div(class = "kepala-teks",
          h1(class = "kepala-judul", judul1, tags$br(), tags$em(judul2)),
          if (!is.null(sub)) p(class = "kepala-sub", sub)),
      if (!is.null(kanan)) div(class = "kepala-kanan", kanan))
}
kartu <- function(..., judul = NULL, sub = NULL, aksi = NULL, kelas = "") {
  div(class = paste("kartu", kelas),
      if (!is.null(judul) || !is.null(aksi))
        div(class = "kartu-kepala",
            div(if (!is.null(judul)) h3(class = "kartu-judul", judul),
                if (!is.null(sub)) p(class = "kartu-sub", sub)),
            if (!is.null(aksi)) div(class = "kartu-aksi", aksi)),
      ...)
}
segmen <- function(id, pilihan, terpilih = pilihan[[1]], label = NULL) {
  div(class = "segmen", radioButtons(id, label = label, choices = pilihan, selected = terpilih, inline = TRUE))
}
pilih_kecil <- function(id, pilihan, terpilih) div(class = "pilih-kecil", selectInput(id, NULL, choices = pilihan, selected = terpilih, width = "190px"))
grafik <- function(id, tinggi = "320px") div(class = "grafik", plotlyOutput(id, height = tinggi))
seksi <- function(label, judul, sub = NULL) {
  div(class = "seksi", span(class = "seksi-label", label), h3(judul), if (!is.null(sub)) p(sub))
}
# Ikon SDG resmi PBB: dipakai utuh (tanpa potong, ubah warna, atau bayangan) sesuai SDG Guidelines
nama_sdg <- c("3" = "Kehidupan Sehat dan Sejahtera", "6" = "Air Bersih dan Sanitasi Layak")
ikon_sdg <- function(no, kelas = "sdg-ikon", alt = NULL) {
  tags$img(src = sprintf("img/sdg/sdg-%02d.png", as.integer(no)), class = kelas,
           alt = if (is.null(alt)) sprintf("SDG %s", no) else alt, loading = "lazy")
}
# Foto dari www/img/foto/; bila berkas belum ada, tampil panel ikon sebagai pengganti
foto <- function(berkas, alt, ikon, kelas = "") {
  ada <- file.exists(file.path("www", berkas)); kredit <- unname(kredit_foto[basename(berkas)])
  tags$figure(class = paste("foto", kelas),
              if (ada) tags$img(src = berkas, alt = alt, loading = "lazy")
              else div(class = "foto-cadangan", role = "img", `aria-label` = alt, icon(ikon)),
              if (ada && length(kredit) && !is.na(kredit) && nzchar(kredit)) tags$figcaption(class = "foto-kredit", kredit))
}
# Logo World Bank dipakai bila berkasnya disediakan (lihat www/img/foto/README.txt)
logo_wb <- function(cadangan = "database") {
  if (file.exists("www/img/logo-worldbank.png")) tags$img(src = "img/logo-worldbank.png", class = "logo-wb", alt = "Logo World Bank")
  else ikon_tile(cadangan)
}
logo_institusi <- div(class = "institusi",
  tags$img(src = "img/logo-unair.png", class = "logo-unair", alt = "Logo Universitas Airlangga"),
  span(class = "institusi-nama", "Universitas Airlangga"),
  span(class = "institusi-garis"),
  tags$img(src = "img/logo-ftmm.png", class = "logo-ftmm", alt = "Logo Fakultas Teknologi Maju dan Multidisiplin"))
judul_penelitian <- "Analisis Faktor-Faktor yang Berkaitan dengan Angka Kematian Balita Lintas Negara Tahun 2023 Menggunakan Regresi Linear Berganda dan Regresi Polinomial"

# =============================================================================
# 1. Home
# =============================================================================
sekilas_kartu <- function(tanda, label, nilai, sub, aksi = NULL) {
  div(class = "sekilas-kartu", div(class = "sekilas-tanda", tanda), span(class = "sekilas-label", label),
      span(class = "sekilas-nilai", nilai), span(class = "sekilas-sub", sub), aksi)
}
paham <- function(ikon, judul, isi) div(class = "paham", ikon_tile(ikon), h4(judul), p(isi))

info_faktor <- list(
  X1 = list(ikon = "hand-holding-dollar", sdg = 3, alt = "Tenaga kesehatan memeriksa balita di fasilitas kesehatan",
            isi = "Dana kesehatan per orang membiayai tenaga kesehatan, fasilitas persalinan, obat, dan vaksin. Di negara dengan belanja rendah, tambahan dana sering berarti hadirnya layanan dasar yang sebelumnya belum tersedia."),
  X5 = list(ikon = "person-pregnant", sdg = 3, alt = "Ibu muda bersama bayinya",
            isi = "Kehamilan pada usia 15–19 tahun lebih berisiko bagi ibu dan bayi; bayi lebih sering lahir prematur atau dengan berat badan rendah. Angka ini juga mencerminkan akses pendidikan dan layanan kesehatan reproduksi."),
  X2 = list(ikon = "toilet", sdg = 6, alt = "Fasilitas sanitasi di permukiman",
            isi = "Toilet layak memutus jalur penularan kuman dari tinja ke air, tanah, dan tangan, sehingga diare dan infeksi lebih jarang menyebar di antara balita."),
  X3 = list(ikon = "faucet-drip", sdg = 6, alt = "Anak mengambil air bersih dari keran umum",
            isi = "Air minum yang aman dan mudah dijangkau mengurangi penyakit yang ditularkan lewat air, terutama diare, serta memudahkan keluarga menjaga kebersihan."),
  X4 = list(ikon = "syringe", sdg = 3, alt = "Balita menerima imunisasi",
            isi = "Campak sangat menular dan dapat berakibat fatal pada balita bergizi kurang. Cakupan imunisasi campak juga mencerminkan jangkauan program imunisasi secara umum.")
)
kartu_faktor <- function(k, lebar = FALSE) {
  f <- info_faktor[[k]]; r <- kamus[kamus$kode == k, ]
  div(class = paste("faktor", if (lebar) "lebar"),
      foto(sprintf("img/foto/faktor-%s.jpg", k), f$alt, f$ikon, "foto-faktor"),
      div(class = "faktor-isi",
          span(class = "faktor-kode", k), h4(r$nama), p(f$isi),
          div(class = "faktor-sdg", ikon_sdg(f$sdg, "sdg-mini"), span(sprintf("SDG %s: %s", f$sdg, nama_sdg[[as.character(f$sdg)]])))))
}
temuan <- function(tag, ikon, angka, kecil = NULL, judul, isi, goto, tombol, kelas = "", teks = FALSE) {
  div(class = paste("temuan", kelas),
      div(class = "temuan-atas", ikon_tile(ikon), span(class = "temuan-tag", tag)),
      div(class = paste("temuan-angka", if (teks) "teks"), angka, if (!is.null(kecil)) tags$small(kecil)),
      h4(judul), p(isi),
      tags$button(type = "button", class = "temuan-link", `data-goto` = goto, tombol, icon("arrow-right")))
}
pilihan_neg_ring <- setNames(dat$kode, dat$negara)[order(dat$negara)]
strip_sdg <- div(class = "sdg-strip", role = "img", `aria-label` = "17 Tujuan Pembangunan Berkelanjutan; Tujuan 3 dan 6 disorot",
  lapply(1:17, function(i) span(class = paste("sdg-sel", if (i %in% c(3, 6)) "is-sorot"), ikon_sdg(i, "sdg-strip-ikon"))))
# ----- grafik temuan di Home: sama dengan grafik infografis (infografis/grafik_*.html) -----
# Kesenjangan pendapatan: median Y per kelompok; garis putus-putus = ambang SDG 3.2
skala_kesenjangan <- ceiling(max(median_income) / 20) * 20
elemen_kesenjangan <- div(class = "batang-daftar berambang", style = sprintf("--ambang:%.4f", ambang_sdg / skala_kesenjangan),
  span(class = "ambang-garis", `aria-hidden` = "true"),
  span(class = "ambang-teks", sprintf("Batas SDG 3.2 = %d", ambang_sdg)),
  lapply(lab_income, function(l) div(class = "batang-baris",
    span(class = "batang-label", l, tags$small(sprintf("%d negara", n_income[[l]]))),
    div(class = "batang-trek", span(style = sprintf("width:%.1f%%; background:%s", 100 * median_income[[l]] / skala_kesenjangan, warna_income[l]))),
    span(class = "batang-nilai", fmt(median_income[[l]], 1)))))
# Kontribusi faktor: penurunan R² (poin persen) bila faktor dikeluarkan dari B1; kontribusi < 0,5 diberi tanda abu-abu
nama_faktor <- c(X1 = "Belanja kesehatan", X2 = "Sanitasi", X3 = "Air minum", X4 = "Imunisasi campak", X5 = "Kelahiran remaja")
kontribusi <- sort(100 * turun_R2_B1, decreasing = TRUE)
warna_kontribusi <- c("#7C3116", "#B8492A", "#CC6A45")
elemen_pengaruh <- div(class = "batang-daftar pengaruh",
  lapply(seq_along(kontribusi), function(i) {
    v <- kontribusi[[i]]; besar <- i <= length(warna_kontribusi) && v >= 0.5
    div(class = paste("batang-baris", if (i == 1) "teratas"),
      span(class = "batang-label", nama_faktor[[names(kontribusi)[i]]]),
      div(class = "batang-trek", span(class = if (!besar) "nol",
        style = if (besar) sprintf("width:%.1f%%; background:%s", 100 * v / kontribusi[[1]], warna_kontribusi[i]))),
      span(class = "batang-nilai", fmt(v, 2)))
  }))

hal_home <- tabPanelBody("home",
  # ----- hero -----
  div(class = "hero2",
    div(class = "hero2-teks",
      span(class = "hero2-kicker", span(class = "kicker-ikon", icon("graduation-cap")), "Final Project · Eksplorasi dan Visualisasi Data · Gasal 2026/2027"),
      h2("Faktor apa saja yang berhubungan dengan ", span(class = "sorot", "kematian balita"), " di berbagai negara?"),
      p(class = "hero2-lead", HTML(sprintf(
        "Setiap tahun jutaan anak meninggal sebelum usia lima tahun, sebagian besar karena penyebab yang dapat dicegah. Penelitian ini membandingkan <b>%d negara</b> pada tahun 2023 untuk melihat bagaimana belanja kesehatan, sanitasi, air minum, imunisasi, dan kelahiran remaja berhubungan dengan angka kematian balita.", n_obs))),
      div(class = "hero2-aksi",
        tags$button(type = "button", class = "btn-utama", `data-goto` = "eksplorasi", "Eksplorasi data", icon("arrow-right")),
        tags$button(type = "button", class = "btn-sekunder", `data-goto` = "simulator", icon("sliders"), "Simulasi prediksi")),
      div(class = "hero2-formal", tags$b("Judul penelitian"), judul_penelitian)),
    div(class = "hero2-visual",
      div(class = "hero-bingkai",
        foto("img/foto/hero.jpg", "Anak-anak di Afrika Sub-Sahara", "children", "foto-hero"),
        div(class = "hero-keterangan",
            span(class = "hero-keterangan-label", icon("location-dot"), "Afrika Sub-Sahara"),
            p(HTML(sprintf("<b>%d dari %d negara</b> di kawasan ini masih di atas ambang SDG 3.2. Median kematian balitanya %s per 1.000, sekitar %s kali median seluruh negara (%s).",
                           sum(ssa$Y > ambang_sdg), nrow(ssa), fmt(median(ssa$Y), 1), fmt(median(ssa$Y) / y_median, 1), fmt(y_median, 1)))))),
      div(class = "melayang m1", logo_wb("earth-asia"), div(tags$b(sprintf("%d negara", n_obs)), span("World Bank WDI · 2023"))),
      div(class = "melayang m2 gelap", ikon_sdg(3, "sdg-chip"),
          div(tags$b("Target SDG 3.2"), span(sprintf("%d dari %d negara sudah ≤ %d per 1.000", n_sdg, n_obs, ambang_sdg)))))
  ),

  # ----- informasi dasar -----
  div(class = "sekilas",
    sekilas_kartu(ikon_sdg(3, "sdg-chip", "SDG 3: Kehidupan Sehat dan Sejahtera"), "Topik", "SDG 3.2", "Mengakhiri kematian bayi baru lahir dan balita yang dapat dicegah."),
    sekilas_kartu(logo_wb(), "Data", "World Bank WDI 2023", sprintf("%d negara dengan data lengkap dari %d negara dan wilayah.", n_obs, alur_data[["metadata"]])),
    sekilas_kartu(ikon_tile("diagram-project"), "Metode", "Regresi linear berganda dan polinomial", "Metode statistik untuk mengukur seberapa kuat tiap faktor berkaitan dengan kematian balita."),
    sekilas_kartu(ikon_tile("users"), "Tim", "Kelompok 10 · SD-A1", "S1 Teknologi Sains Data, FTMM, Universitas Airlangga.",
                  tags$button(type = "button", class = "temuan-link", `data-goto` = "tentang", "Lihat anggota tim", icon("arrow-right")))
  ),

  # ----- konteks domain -----
  seksi("Konteks", tagList("Memahami ", span(class = "sorot sorot-lembut", "kematian balita")),
        "Sebelum melihat data, berikut arti indikator ini dan alasan nilainya berbeda jauh antarnegara."),
  div(class = "paham-baris",
    paham("child", "Apa yang diukur?",
          sprintf("Angka kematian balita adalah jumlah anak yang meninggal sebelum usia lima tahun per 1.000 kelahiran hidup. Nilai Indonesia %s berarti sekitar %d dari setiap 1.000 bayi yang lahir hidup diperkirakan meninggal sebelum ulang tahun kelimanya.",
                  fmt(idn$Y, 1), round(idn$Y))),
    paham("virus", "Apa penyebab utamanya?",
          "Sebagian besar kematian balita berasal dari kondisi yang dapat dicegah atau diobati: komplikasi kelahiran prematur dan persalinan, pneumonia, diare, dan malaria. Gizi kurang memperbesar risiko dari penyakit-penyakit tersebut."),
    paham("house-medical", "Mengapa berbeda antarnegara?",
          "Risiko itu bergantung pada lingkungan tempat anak tumbuh: tersedianya layanan kesehatan, air minum dan sanitasi yang layak, cakupan imunisasi, serta usia dan kesehatan ibu saat melahirkan. Kelima faktor dalam penelitian ini mewakili kondisi tersebut.")
  ),
  p(class = "sumber-kecil", "Sumber penyebab kematian balita: WHO, lembar fakta kematian anak di bawah lima tahun."),

  # ----- latar belakang SDGs -----
  seksi("Latar belakang", tagList("SDGs dan ", span(class = "sorot sorot-lembut", "Target 3.2"))),
  div(class = "kartu kartu-sdg",
    div(class = "sdg-utama",
      ikon_sdg(3, "sdg-besar", "SDG 3: Good Health and Well-being"),
      div(class = "sdg-teks",
        p("Tujuan Pembangunan Berkelanjutan (Sustainable Development Goals/SDGs) adalah 17 tujuan global yang disepakati negara anggota PBB untuk dicapai pada tahun 2030. Penelitian ini berfokus pada Tujuan 3, Kehidupan Sehat dan Sejahtera."),
        div(class = "sdg-target", span(class = "sdg-target-label", "Target 3.2"),
            p("Pada tahun 2030, mengakhiri kematian bayi baru lahir dan balita yang dapat dicegah, dengan seluruh negara berupaya menurunkan angka kematian neonatal hingga 12 dan angka kematian balita hingga 25 per 1.000 kelahiran hidup.")),
        div(class = "sdg-capaian",
            div(tags$b(n_sdg), span(sprintf("negara (%s%%) sudah mencapai angka kematian balita ≤ %d per 1.000 pada 2023", fmt(100 * n_sdg / n_obs, 0), ambang_sdg))),
            div(tags$b(n_obs - n_sdg), span("negara masih di atas ambang tersebut"))))),
    div(class = "sdg-bawah",
      strip_sdg,
      p(class = "sdg-catatan", HTML("Dua faktor dalam penelitian ini, akses sanitasi dan air minum, juga berkaitan dengan <b>Tujuan 6: Air Bersih dan Sanitasi Layak</b>.")))
  ),

  # ----- peta interaktif -----
  seksi("Peta sebaran", tagList("Sebaran angka kematian balita ", span(class = "sorot sorot-lembut", "di dunia")),
        "Pilih variabel di atas peta, lalu klik sebuah negara untuk melihat profilnya. Warna yang lebih gelap menunjukkan nilai yang lebih tinggi."),
  div(class = "peta-grid",
    kartu(kelas = "kartu-peta", judul = sprintf("Peta %d negara", n_obs),
          sub = "Abu-abu: negara yang tidak dianalisis. Garis oranye: negara yang dipilih.",
          aksi = segmen("ring_peta", setNames(kamus$kode, kamus$pendek), "Y"),
          div(class = "peta-grafik", plotlyOutput("peta_ringkasan", height = "385px")),
          div(class = "peta-baca", span(icon("hand-pointer"), "Klik negara untuk melihat profilnya"),
              span(icon("magnifying-glass-plus"), "Gulir atau seret untuk memperbesar peta"))),
    kartu(kelas = "kartu-profil",
          div(class = "profil-pilih", selectizeInput("ring_negara", NULL, choices = pilihan_neg_ring, selected = "IDN", width = "100%")),
          uiOutput("profil_negara"))
  ),

  # ----- lima faktor -----
  seksi("Variabel penelitian", tagList("Lima faktor yang ", span(class = "sorot sorot-lembut", "diteliti")),
        "Mengapa kelima faktor ini diduga berhubungan dengan kematian balita? Data setiap faktor dibahas di halaman Data."),
  div(class = "faktor-grid",
    kartu_faktor("X1", lebar = TRUE), kartu_faktor("X5", lebar = TRUE),
    kartu_faktor("X2"), kartu_faktor("X3"), kartu_faktor("X4")),

  # ----- temuan utama (angka dari koefisien B1, lihat global.R: ringkas) -----
  seksi("Hasil", tagList("Temuan ", span(class = "sorot sorot-lembut", "utama"))),
  div(class = "temuan-grid",
    temuan("Belanja kesehatan", "hand-holding-dollar", paste0(fmt_min(efek_X1_kuartil, 0), "%"),
           sprintf("bila belanja naik dari %s ke %s per orang", fmt_usd(kuartil_X1[1]), fmt_usd(kuartil_X1[2])),
           "Belanja kesehatan paling menentukan.",
           sprintf("Negara yang membelanjakan sekitar %s per orang untuk kesehatan diperkirakan memiliki angka kematian balita sekitar %s%% lebih rendah daripada negara yang hanya membelanjakan %s, walaupun kondisi lainnya sama. Dari lima faktor yang diteliti, pengaruh belanja kesehatan paling besar, sekitar %s kali faktor terkuat berikutnya.",
                   fmt_usd(kuartil_X1[2]), fmt(abs(efek_X1_kuartil), 0), fmt_usd(kuartil_X1[1]),
                   fmt(turun_R2_B1[["X1"]] / max(turun_R2_B1[-1]), 0)),
           "pemodelan", "Lihat detail statistik", kelas = "utama lebar"),
    temuan("Kelahiran remaja", "person-pregnant", paste0("+", fmt(ringkas$efek_X5_ganda, 0), "%"), "bila angkanya dua kali lipat",
           "Makin banyak kelahiran remaja, makin tinggi kematian balita.",
           sprintf("Negara dengan angka kelahiran remaja dua kali lipat cenderung memiliki angka kematian balita sekitar %s%% lebih tinggi, walaupun kondisi lainnya sama. Kelahiran remaja juga mencerminkan kondisi lain, seperti pendidikan perempuan dan akses layanan kesehatan reproduksi.",
                   fmt(ringkas$efek_X5_ganda, 0)),
           "pemodelan", "Lihat detail statistik", kelas = "lebar"),
    temuan("Sanitasi", "toilet", paste0(fmt_min(ringkas$efek_X2_10, 0), "%"), "setiap tambahan 10% penduduk yang memiliki toilet layak",
           "Sanitasi lebih baik, kematian balita lebih rendah.",
           sprintf("Contohnya, bila penduduk yang memiliki toilet layak naik dari 80%% menjadi 90%%, angka kematian balita cenderung sekitar %s%% lebih rendah. Sanitasi dan air minum biasanya membaik bersamaan, sehingga peran keduanya sulit dipisahkan.",
                   fmt(abs(ringkas$efek_X2_10), 0)),
           "eksplorasi", "Lihat hubungan antarfaktor"),
    temuan("Air minum dan imunisasi", "faucet-drip", "Tidak signifikan", NULL,
           "Pengaruh tambahannya tidak terlihat dalam data.",
           sprintf("Bukan berarti keduanya tidak penting. Air minum biasanya membaik bersamaan dengan sanitasi, sehingga perannya sudah ikut tercermin di sana. Imunisasi campak sudah menjangkau setidaknya %s%% anak di separuh negara, sehingga perbedaannya antarnegara kecil.",
                   fmt(median(dat$X4), 0)),
           "pemodelan", "Lihat detail statistik", teks = TRUE),
    temuan("Kekuatan model", "bullseye", paste0(fmt(100 * ringkas$R2_B1, 1), "%"), "R² model terbaik (B1)",
           "Lima faktor ini menjelaskan sebagian besar perbedaan antarnegara.",
           sprintf("Dengan lima faktor ini saja, sekitar %s%% perbedaan angka kematian balita antarnegara dapat dijelaskan. Sisanya dipengaruhi hal lain yang tidak diteliti. Hasil ini bisa dicoba sendiri di halaman Simulasi.",
                   fmt(100 * ringkas$R2_B1, 1)),
           "simulator", "Buka simulasi prediksi")
  ),

  # ----- grafik temuan (sama dengan tiga grafik infografis) -----
  seksi("Grafik temuan", tagList("Temuan dalam ", span(class = "sorot sorot-lembut", "grafik")),
        sprintf("Tiga grafik ringkas dari data %d negara dan model B1.", n_obs)),
  div(class = "temuan-grafik",
    kartu(kelas = "grafik-temuan", judul = "Siapa paling berpengaruh?", sub = "Penurunan R² (poin persen) bila faktor dihapus dari model.",
          elemen_pengaruh,
          p(class = "kartu-catatan", sprintf("Belanja kesehatan berperan sekitar %s kali faktor berikutnya. Kelima faktor menjelaskan %s%% perbedaan antarnegara.",
                                             fmt(kontribusi[[1]] / kontribusi[[2]], 0), fmt(100 * ringkas$R2_B1, 1))),
          p(class = "kartu-catatan tambahan", sprintf("Sanitasi dan air minum berkorelasi kuat (r = %s), sehingga tambahan penjelasan dari air minum di luar sanitasi hampir nol.",
                                                      fmt(cor(dat$X2, dat$X3), 2)))),
    kartu(kelas = "grafik-temuan", judul = "Kesenjangan pendapatan",
          div(class = "kesenjangan-ringkas",
              div(class = "kesenjangan-rasio", paste0(fmt(rasio_income, 0), "×")),
              p(sprintf("Median %d dari 1.000 anak di negara berpendapatan rendah meninggal sebelum usia lima tahun, hanya %d di negara berpendapatan tinggi. Garis putus-putus = batas SDG 3.2 (%d).",
                        round(median_income[[1]]), round(median_income[[length(median_income)]]), ambang_sdg))),
          elemen_kesenjangan),
    kartu(kelas = "grafik-temuan lebar", judul = "Belanja kesehatan dan kematian balita",
          sub = sprintf("Faktor lain ditahan pada rata-rata %d negara. Kedua sumbu memakai skala log.", n_obs),
          grafik("plot_temuan_kurva", "330px"),
          p(class = "kartu-catatan", sprintf("Titik = negara (warna = kelompok pendapatan). Garis hitam = kurva model B1: turun tajam saat belanja masih rendah, lalu melandai. Di atas %s (%d dari %d negara, %s%%) kurva berbalik naik. Itu artefak bentuk parabola, bukan berarti belanja tinggi menaikkan kematian balita, sehingga tidak ditafsirkan.",
                                             fmt_usd(titik_balik_B1), n_atas_B1, n_obs, fmt(100 * n_atas_B1 / n_obs, 1))))
  ),

  # ----- keterbatasan -----
  kartu(judul = "Keterbatasan penelitian",
        tags$ul(class = "daftar-batas",
          tags$li(ikon_tile("link"), div(tags$b("Bersifat asosiatif, bukan sebab-akibat. "), "Data hanya mencakup satu tahun, sehingga belum dapat membuktikan bahwa suatu faktor menjadi penyebab langsung.")),
          tags$li(ikon_tile("earth-asia"), div(tags$b("Cakupan data terbatas. "), sprintf("Hanya %d dari %d negara dan wilayah yang datanya lengkap; negara berpendapatan tinggi sedikit kurang terwakili.", n_obs, alur_data[["metadata"]]))),
          tags$li(ikon_tile("chart-simple"), div(tags$b("Prediksi berupa perkiraan umum. "), "Hasil simulasi menggambarkan negara dengan kondisi serupa pada umumnya, bukan angka pasti suatu negara.")),
          tags$li(ikon_tile("crosshairs"), div(tags$b("Semua negara tetap dianalisis. "), "Pencilan (nilai sangat tinggi atau sangat rendah) tidak dihapus karena datanya nyata; dampaknya diperiksa di halaman Kepekaan.")))),

  # ----- pita ajakan ke sisi teknis -----
  div(class = "pita",
    div(class = "pita-teks", h3("Detail analisis statistik"),
        p("Cara model dipilih beserta seluruh hasil uji statistiknya tersedia di halaman Pemodelan.")),
    div(class = "pita-aksi",
        tags$button(type = "button", class = "btn-terang", `data-goto` = "pemodelan", "Buka pemodelan", icon("arrow-right")),
        downloadButton("unduh_lengkap_ringkas", "Unduh data bersih")))
)

# =============================================================================
# 2. Data
# =============================================================================
posisi <- function(k, v) {
  r <- kamus[kamus$kode == k, ]
  if (peta_log[[k]]) (log(v) - log(r$min)) / (log(r$maks) - log(r$min)) else (v - r$min) / (r$maks - r$min)
}
rentang_visual <- function(k) {
  r <- kamus[kamus$kode == k, ]; pc <- function(v) sprintf("%.1f%%", 100 * posisi(k, v))
  div(class = "rentang", title = "Batang: 50% negara di tengah (kuartil 1–3). Garis: median. Titik: Indonesia.",
      div(class = "rentang-trek",
          span(class = "rentang-iqr", style = sprintf("left:%s; width:%.1f%%", pc(r$q1), 100 * (posisi(k, r$q3) - posisi(k, r$q1)))),
          span(class = "rentang-median", style = sprintf("left:%s", pc(r$median))),
          span(class = "rentang-idn", style = sprintf("left:%s", pc(r$idn)))),
      div(class = "rentang-label", span(fmt_nilai(k, r$min)), span(if (peta_log[[k]]) "skala log" else ""), span(fmt_nilai(k, r$maks))))
}
kartu_kamus <- lapply(seq_len(nrow(kamus)), function(i) {
  k <- kamus[i, ]
  fakta <- function(label, isi, kelas = "") div(class = kelas, span(label), tags$b(isi))
  div(class = paste("kamus-kartu", if (k$kode == "Y") "is-y"),
      div(class = "kamus-atas", ikon_tile(k$ikon),
          div(class = "kamus-judul", span(class = "kamus-kode", k$kode), span(class = "kamus-nama", k$nama)),
          span(class = "kamus-peran", k$peran)),
      p(class = "kamus-uraian", k$deskripsi),
      rentang_visual(k$kode),
      div(class = "kamus-fakta",
          fakta("Median", fmt_nilai(k$kode, k$median)),
          fakta("Indonesia", fmt_nilai(k$kode, k$idn)),
          fakta("Terendah", sprintf("%s · %s", k$neg_min, fmt_nilai(k$kode, k$min)), "penuh"),
          fakta("Tertinggi", sprintf("%s · %s", k$neg_maks, fmt_nilai(k$kode, k$maks)), "penuh"),
          fakta("Satuan", k$satuan, "penuh"),
          fakta("Arah yang diharapkan", k$arah, "penuh"),
          div(class = "penuh", span("Kode WDI"), tags$b(span(class = "kode-wdi", k$wdi)))))
})
hal_data <- tabPanelBody("data",
  kepala("Data", "penelitian", "Sumber: World Bank, World Development Indicators. Unit: negara. Tahun: 2023."),
  kartu(judul = "Kamus variabel",
        sub = sprintf("Satu respons dan lima prediktor. Batang menunjukkan sebaran %d negara: bagian tebal memuat separuh negara di tengah, garis tegak adalah median, dan titik adalah posisi Indonesia.", n_obs),
        div(class = "kamus-grid", kartu_kamus)),
  div(class = "grid-sisi",
    div(class = "kolom-sisi",
      kartu(judul = sprintf("Dari %d menjadi %d negara", alur_data[["metadata"]], n_obs),
            div(class = "corong",
                div(class = "corong-baris", span("Negara dan wilayah di metadata WDI"), tags$b(alur_data[["metadata"]])),
                div(class = "corong-baris kecil", span("Wilayah non-berdaulat"), tags$b(paste0("−", alur_data[["wilayah"]]))),
                div(class = "corong-baris kecil", span("Negara kecil tanpa data"), tags$b(paste0("−", alur_data[["kecil"]]))),
                div(class = "corong-baris kecil", span("Negara lain, data tidak lengkap"), tags$b(paste0("−", alur_data[["lain"]]))),
                div(class = "corong-baris is-akhir", span("Dianalisis (listwise deletion)"), tags$b(n_obs))),
            p(class = "kartu-catatan", "Data hilang karena tidak dilaporkan, sehingga tidak diimputasi. Tidak ada duplikasi atau nilai di luar rentang logis, dan tidak ada negara yang dihapus sebagai outlier."))
    ),
    kartu(judul = "Tabel data", sub = textOutput("info_tabel", inline = TRUE),
          aksi = div(class = "grup-tombol",
                     downloadButton("unduh_filter", "CSV sesuai filter", class = "btn-kecil"),
                     downloadButton("unduh_lengkap", "CSV lengkap", class = "btn-kecil")),
          reactableOutput("tabel_data"))
  )
)

# =============================================================================
# 3. Eksplorasi
# =============================================================================
pilihan_var <- setNames(kamus$kode, label_var[kamus$kode])
pilihan_x <- pilihan_var[pilihan_var != "Y"]
hal_eksplorasi <- tabPanelBody("eksplorasi",
  kepala("Eksplorasi", "data"),
  div(class = "grid-2",
    kartu(judul = "Histogram", sub = uiOutput("teks_hist", inline = TRUE),
          aksi = tagList(pilih_kecil("eks_var", pilihan_var, "Y"), segmen("eks_skala", c("Asli" = "asli", "Log" = "log"))),
          grafik("plot_hist", "320px")),
    kartu(judul = "Boxplot per kelompok", sub = uiOutput("teks_box", inline = TRUE),
          aksi = tagList(pilih_kecil("box_var", pilihan_var, "Y"), segmen("box_kel", c("Pendapatan" = "income_id", "Region" = "region_id"))),
          grafik("plot_box", "320px"))
  ),
  div(class = "grid-2 grid-2-lebar",
    kartu(judul = "Statistik deskriptif", sub = "Ukuran pemusatan dan penyebaran untuk negara sesuai filter. Selisih besar antara rata-rata dan median menandakan sebaran yang miring.",
          reactableOutput("tabel_deskriptif")),
    kartu(judul = "Capaian Target SDG 3.2 per region", sub = uiOutput("teks_region", inline = TRUE),
          grafik("plot_region", "300px"))
  ),
  div(class = "grid-2",
    kartu(judul = "Hubungan dengan kematian balita", sub = uiOutput("teks_scatter", inline = TRUE),
          aksi = tagList(pilih_kecil("eks_x", pilihan_x, "X1"),
                         segmen("eks_sc", c("Y vs X" = "asli", "ln Y vs X" = "lny", "ln Y vs ln X" = "loglog"), "asli")),
          grafik("plot_scatter", "340px")),
    kartu(judul = "Korelasi antarvariabel", sub = uiOutput("teks_korelasi", inline = TRUE),
          aksi = segmen("eks_kor", c("Pearson" = "pearson", "Spearman" = "spearman")),
          grafik("plot_korelasi", "340px"))
  )
)

# =============================================================================
# 4. Pemodelan (pemilihan bentuk data, estimasi, asumsi, dan perbandingan model)
# =============================================================================
pilihan_model <- setNames(urut_model, urut_model)
lolos_reset <- banding$kode[banding$RESET_p >= alpha]
langkah_alur <- function(no, judul, isi, fokus = FALSE) {
  div(class = paste("alur-langkah", if (fokus) "is-fokus"), span(class = "alur-no", no), h4(judul), p(isi))
}
alur_model <- div(class = "alur",
  langkah_alur(1, "Menyesuaikan skala data",
               sprintf("Kematian balita, belanja kesehatan, dan kelahiran remaja sangat miring ke kanan, sehingga dipakai dalam bentuk logaritma (ln). Mengganti X5 dengan ln X5 saja menurunkan AIC %s poin.",
                       fmt(tab_x5$AIC[1] - tab_x5$AIC[3], 1))),
  langkah_alur(2, "Model dasar: regresi linear berganda",
               sprintf("RLB menjelaskan %s%% variasi ln Y, tetapi uji RESET menolak bentuk linear (p = %s): masih ada pola melengkung yang belum tertangkap.",
                       fmt(100 * banding["RLB", "R2"], 1), fmt_p(banding["RLB", "RESET_p"]))),
  langkah_alur(3, "Menambah suku kuadrat",
               sprintf("Kuadrat belanja kesehatan ditambahkan pada skala log (A1) dan skala asli (B1). Uji F parsial menunjukkan keduanya signifikan (p = %s dan %s).",
                       fmt_p(tab_uji_f$p[1]), fmt_p(tab_uji_f$p[2]))),
  langkah_alur(4, "Model terpilih: B1",
               sprintf("B1 memiliki AIC, BIC, dan galat validasi silang terendah, serta %s lolos uji RESET (p = %s). Kurvanya berbalik naik di atas %s, sehingga tidak ditafsirkan melewati batas itu.",
                       if (identical(lolos_reset, "B1")) "satu-satunya model yang" else "", fmt_p(banding["B1", "RESET_p"]), fmt_usd(titik_balik_B1)),
               fokus = TRUE)
)
lipat <- function(judul, ...) tags$details(class = "lipat", tags$summary(icon("chevron-right"), judul), div(class = "lipat-isi", ...))

kartu_bentuk <- div(class = "bentuk-baris", lapply(names(rumus_bentuk), function(kd) {
  b <- tab_bentuk[kd, ]; i <- info_bentuk[info_bentuk$kode == kd, ]
  lolos <- function(p) if (p >= alpha) span(class = "status ok", icon("check"), "lolos") else span(class = "status gagal", icon("xmark"), "gagal")
  tags$button(type = "button", class = paste("bentuk-kartu", if (kd == "M4") "is-pilih"),
              `data-input` = "bentuk_pilih", `data-pilih` = kd,
              div(class = "bentuk-atas", span(class = "bentuk-kode", kd), if (kd == "M4") span(class = "lencana", "Terpilih")),
              div(class = "bentuk-rumus", sprintf("%s ~ %s + X2…X4 + ln X5", i$respons, i$x1)),
              div(class = "bentuk-catatan", i$catatan),
              div(class = "bentuk-metrik",
                  div(span("AIC setara"), tags$b(fmt(b$AIC, 1))),
                  div(span("Normalitas"), lolos(b$SW_p)),
                  div(span("Homoskedastis"), lolos(b$BP_p))))
}))
rincian_teknis <- lipat("Rincian teknis pemilihan bentuk data dan model",
  div(class = "blok-judul", h3("Langkah A · Bentuk X5"), span("Hasilnya dipakai di semua langkah berikutnya")),
  div(class = "grid-2",
    kartu(judul = "X5: skala asli, akar, atau ln?",
          sub = sprintf("RLB dengan ln X1. ln X5 menurunkan AIC %s poin dan CV-RMSE dari %s ke %s.",
                        fmt(tab_x5$AIC[1] - tab_x5$AIC[3], 1), fmt(tab_x5$CV_RMSE[1], 4), fmt(tab_x5$CV_RMSE[3], 4)),
          reactableOutput("tabel_x5")),
    kartu(judul = "Langkah C · Transformasi lain per variabel",
          sub = "Selisih AIC terhadap RLB awal (X5 skala asli) bila satu variabel ditukar bentuknya. Hijau = membaik ≥ 2 poin.",
          reactableOutput("tabel_swap"))),
  div(class = "blok-judul", h3("Langkah B · Respons dan bentuk X1"), span("Empat kombinasi, dengan ln X5 di semuanya")),
  kartu_bentuk,
  kartu(judul = "Tabel M1–M4",
        sub = "AIC dan BIC model ln Y diberi koreksi Jacobian (+2∑ ln Y) agar sebanding. CV dihitung pada skala Y asli (10-fold, 20 ulangan).",
        reactableOutput("tabel_bentuk")),
  div(class = "grid-2",
    kartu(judul = "Profil Box-Cox untuk Y",
          sub = sprintf("λ terbaik %s, CI 95%% [%s; %s]. λ = 0 berarti logaritma.", fmt(lambda_hat, 2), fmt(ci_lambda[1], 2), fmt(ci_lambda[2], 2)),
          grafik("plot_boxcox", "280px")),
    kartu(judul = "Kemiringan sebelum dan sesudah log", sub = "Skewness mendekati 0 berarti simetris.", grafik("plot_skew", "280px"))),
  kartu(judul = "Diagnostik residual M1–M4", sub = uiOutput("teks_resid_bentuk", inline = TRUE),
        aksi = span(class = "petunjuk", icon("hand-pointer"), "Klik kartu M1–M4 di atas untuk berganti model"),
        div(class = "grid-2 tanpa-jarak", grafik("plot_resid_bentuk", "270px"), grafik("plot_qq_bentuk", "270px"))),
  div(class = "grid-2",
    kartu(kelas = "kartu-pro", judul = "Yang mendukung M4 (ln Y dan ln X1)",
          tags$ul(
            tags$li(sprintf("AIC dan BIC setara terendah (AIC %s; M3 %s; M2 %s; M1 %s).", fmt(tab_bentuk["M4", "AIC"], 1),
                            fmt(tab_bentuk["M3", "AIC"], 1), fmt(tab_bentuk["M2", "AIC"], 1), fmt(tab_bentuk["M1", "AIC"], 1))),
            tags$li(sprintf("Lolos normalitas dan homoskedastisitas (SW p = %s; BP p = %s), sedangkan M1 dan M2 gagal keduanya.",
                            fmt_p(tab_bentuk["M4", "SW_p"]), fmt_p(tab_bentuk["M4", "BP_p"]))),
            tags$li(sprintf("Skewness Y turun dari %s ke %s; X1 dari %s ke %s; X5 dari %s ke %s.",
                            fmt_min(tab_skew$asli[6], 2), fmt_min(tab_skew$log[6], 2), fmt_min(tab_skew$asli[1], 2), fmt_min(tab_skew$log[1], 2),
                            fmt_min(tab_skew$asli[5], 2), fmt_min(tab_skew$log[5], 2))),
            tags$li(sprintf("Box-Cox: λ = 0 berada %s CI [%s; %s].",
                            if (ci_lambda[1] <= 0 && ci_lambda[2] >= 0) "di dalam" else "di luar", fmt(ci_lambda[1], 2), fmt(ci_lambda[2], 2))))),
    kartu(kelas = "kartu-kontra", judul = "Yang perlu dicatat",
          tags$ul(
            tags$li(sprintf("Galat absolut (CV-RMSE skala Y) lebih kecil pada model Y asli (%s vs %s), karena didominasi negara dengan Y besar.",
                            fmt(tab_bentuk["M2", "CV_RMSE"], 1), fmt(tab_bentuk["M4", "CV_RMSE"], 1))),
            tags$li(sprintf("RESET masih menolak kelinieran pada M4 (p = %s); inilah alasan regresi polinomial.", fmt_p(tab_bentuk["M4", "RESET_p"]))),
            tags$li("Pada keluarga polinomial, akar X5 nyaris setara dengan ln X5 (selisih AIC < 2). ln X5 dipakai di semua model agar perbandingan konsisten.")))),
  div(class = "blok-judul", h3("Langkah D · Delapan kombinasi akhir"), span("Dua pembanding (huruf miring) memakai X5 skala asli")),
  kartu(judul = "Dari 72 kombinasi dipersempit menjadi 8", sub = uiOutput("teks_cvj", inline = TRUE),
        reactableOutput("tabel_delapan"),
        p(class = "kartu-catatan", "G6 menjadi B1; G1, G2, G5 menjadi RLB, B0, dan A1; G3, G4, G7, G8 (X3 → ln(101 − X3)) hanya uji kepekaan.")),
  div(class = "grid-2",
    kartu(judul = "Uji F parsial di dalam pasangan", sub = "Uji F hanya sah untuk model bersarang (RLB → A1 dan B0 → B1). Antarpasangan dibandingkan dengan AIC, BIC, dan CV.",
          reactableOutput("tabel_uji_f")),
    kartu(judul = "Kandidat yang ditolak", sub = "Kuadrat ln X5, orde 3, dan interaksi, dibandingkan dengan induknya",
          reactableOutput("tabel_kandidat")))
)

hal_pemodelan <- tabPanelBody("pemodelan",
  kepala("Pemodelan", "regresi",
         "Ringkasan pemodelan: bagaimana model dipilih, seberapa baik model menjelaskan data, dan apakah asumsinya terpenuhi. Respons semua model adalah ln Y."),
  alur_model,
  div(class = "blok-judul", h3("Hasil estimasi"), span(class = "kepala-kanan", segmen("model_pilih", pilihan_model, "B1"))),
  uiOutput("model_strip"),
  uiOutput("model_tafsir"),
  kartu(kelas = "kartu-persamaan", uiOutput("model_persamaan")),
  div(class = "grid-2",
    kartu(judul = "Uji t parsial", sub = uiOutput("teks_uji_t", inline = TRUE), grafik("plot_t", "320px")),
    kartu(judul = "Koefisien", sub = "Estimasi, interval kepercayaan 95%, dan p-value. Galat baku dan statistik t tersedia di tooltip grafik uji t.", reactableOutput("tabel_koef"))
  ),
  div(class = "blok-judul", h3("Empat uji asumsi klasik"), span("α = 0,05 · data potong lintang, sehingga autokorelasi tidak diuji")),
  uiOutput("model_asumsi"),
  lipat("Grafik diagnostik residual",
    div(class = "grid-3",
      kartu(judul = "Residual vs nilai prediksi", sub = "Pola acak di sekitar nol menandakan varians konstan", grafik("plot_resfit", "260px")),
      kartu(judul = "Q-Q plot residual", sub = "Titik di sekitar garis menandakan residual normal", grafik("plot_qq", "260px")),
      kartu(judul = "VIF tiap suku", sub = "Batas 10 untuk multikolinearitas", grafik("plot_vif", "260px")))),
  div(class = "blok-judul", h3("Perbandingan empat model"), span("Respons sama (ln Y), sehingga AIC, BIC, dan galat validasi silang sebanding")),
  kartu(judul = "Ringkasan kebaikan model", sub = "Sorotan = nilai terbaik di tiap kolom. CV = RMSE validasi silang 10-fold × 20 pada skala ln Y.",
        reactableOutput("tabel_banding")),
  div(class = "grid-2",
    kartu(judul = "Galat validasi silang", sub = "Makin pendek makin akurat untuk negara yang tidak dipakai mengestimasi model", grafik("plot_cv", "260px")),
    kartu(judul = "Model untuk tujuan apa?",
          div(class = "tujuan-daftar",
            div(class = "tujuan is-fokus", tags$b("B1 · pola nonlinear dan prediksi"),
                p(sprintf("Galat terkecil dan lolos RESET. Tidak ditafsirkan di atas %s (%d negara).", fmt_usd(titik_balik_B1), n_atas_B1))),
            div(class = "tujuan", tags$b("RLB · komunikasi ringkas"),
                p(sprintf("Satu elastisitas yang mudah disampaikan: belanja +1%% berasosiasi dengan kematian balita %s%%. Namun RESET menolak bentuk linear (p = %s).",
                          fmt_min(ringkas$elastisitas_RLB, 2), fmt_p(banding["RLB", "RESET_p"])))),
            div(class = "tujuan", tags$b("A1 · kurva yang tidak berbalik"),
                p(sprintf("Memperluas RLB dan menjaga kurva tetap menurun hingga belanja tertinggi; RESET menolak tipis (p = %s).", fmt_p(banding["A1", "RESET_p"])))))))
  ,
  rincian_teknis
)

# =============================================================================
# 5. Simulasi
# =============================================================================
pilihan_negara <- c("Profil median (kustom)" = "", setNames(dat$kode, paste0(dat$negara, " (", dat$kode, ")"))[order(dat$negara)])
batas_slider <- function(k, d = 1) c(floor(kamus$min[kamus$kode == k] * 10^d) / 10^d, ceiling(kamus$maks[kamus$kode == k] * 10^d) / 10^d)
slider_x <- function(id, k, label, langkah = 0.1, d = 1) {
  b <- batas_slider(k, d)
  sliderInput(id, label, min = b[1], max = b[2], value = round(kamus$median[kamus$kode == k], d), step = langkah, ticks = FALSE)
}
hal_simulator <- tabPanelBody("simulator",
  kepala("Simulasi", "prediksi", "Geser nilai prediktor dan lihat prediksi tiap model, lengkap dengan interval kepercayaan."),
  div(class = "grid-sisi",
    div(class = "kolom-sisi",
      kartu(judul = "Profil negara",
            selectizeInput("sim_negara", "Isi dari negara", choices = pilihan_negara, selected = "",
                           options = list(placeholder = "Cari negara…")),
            div(class = "nilai-besar-wadah", span(class = "label-kecil", "X1 · Belanja kesehatan"),
                div(class = "nilai-besar", textOutput("sim_x1_label", inline = TRUE))),
            div(class = "slider-x1",
                sliderInput("sim_lx1", NULL, min = round(log(min(dat$X1)), 2), max = round(log(max(dat$X1)), 2),
                            value = round(log(median(dat$X1)), 2), step = 0.01, ticks = FALSE, width = "100%")),
            div(class = "skala-slider", span(fmt_usd(min(dat$X1))), span("skala log"), span(fmt_usd(max(dat$X1)))),
            slider_x("sim_x2", "X2", "X2 · Sanitasi dasar (%)"),
            slider_x("sim_x3", "X3", "X3 · Air minum dasar (%)"),
            slider_x("sim_x4", "X4", "X4 · Imunisasi campak (%)", langkah = 1, d = 0),
            slider_x("sim_x5", "X5", "X5 · Kelahiran remaja (per 1.000)")),
      kartu(judul = "Tampilan",
            div(class = "cek-model", checkboxGroupInput("sim_model", "Model", choices = setNames(urut_model, paste0(urut_model, " · ", info_model[urut_model, "judul"])),
                                                        selected = c("B1", "A1", "RLB"))),
            segmen("sim_skala", c("Y (per 1.000)" = "y", "ln Y" = "lny"), "y", label = "Sumbu tegak"),
            segmen("sim_sumbu", c("Linear" = "lin", "Log" = "log"), "lin", label = "Sumbu X1"),
            checkboxInput("sim_pi", "Tampilkan interval prediksi 95%", FALSE))
    ),
    div(class = "kolom-utama",
      kartu(judul = "Kurva prediksi terhadap belanja kesehatan",
            sub = "Prediktor lain ditahan pada nilai di panel kiri. Pita = interval kepercayaan 95% untuk nilai tengah kondisional.",
            grafik("plot_kurva", "420px")),
      uiOutput("sim_kartu"),
      uiOutput("sim_catatan")
    )
  )
)

# =============================================================================
# 6. Kepekaan (observasi berpengaruh)
# =============================================================================
pilihan_keluar <- setNames(dat$kode, paste0(dat$negara, " (", dat$kode, ")"))[order(dat$negara)]
hal_pengaruh <- tabPanelBody("pengaruh",
  kepala("Uji", "kepekaan", "Apakah kesimpulan model berubah bila negara dengan pengaruh terbesar dikeluarkan? Model diestimasi ulang secara langsung.",
         kanan = segmen("peng_model", pilihan_model, "B1")),
  div(class = "catatan catatan-pembuka", icon("circle-info"),
      div(tags$b("Cara membaca. "), sprintf("Cook's distance (D) mengukur seberapa besar hasil estimasi berubah bila satu negara dikeluarkan. Negara dengan D di atas 4/n (%s) patut diperiksa; D di atas 1 dianggap sangat berpengaruh. Pengecualian di halaman ini hanya untuk uji kepekaan, bukan untuk analisis utama.", fmt(4 / n_obs, 3)))),
  kartu(kelas = "kartu-kontrol",
        div(class = "kontrol-baris",
            div(class = "kontrol-pilih",
                selectizeInput("peng_keluar", "Negara yang dikeluarkan", choices = pilihan_keluar, multiple = TRUE,
                               options = list(placeholder = "Klik titik di grafik atau cari negara…", plugins = list("remove_button")),
                               width = "100%")),
            div(class = "kontrol-preset", span(class = "label-kecil", "Skenario cepat"),
                div(class = "grup-tombol",
                    actionButton("peng_semua", "Semua negara", class = "btn-pil"),
                    actionButton("peng_top1", "Tanpa negara paling berpengaruh", class = "btn-pil"),
                    actionButton("peng_top3", "Tanpa 3 teratas", class = "btn-pil"),
                    actionButton("peng_4n", "Tanpa semua D > 4/n", class = "btn-pil"))))),
  uiOutput("peng_kpi"),
  div(class = "grid-2",
    kartu(judul = "Cook's distance", sub = uiOutput("teks_cook", inline = TRUE), grafik("plot_cook", "320px")),
    kartu(judul = "Leverage vs residual", sub = "Ukuran titik sebanding dengan Cook's D. Klik titik untuk mengeluarkan atau memasukkan negara.",
          grafik("plot_levres", "320px"))
  ),
  div(class = "grid-sisi grid-sisi-kanan",
    kartu(judul = "Koefisien: semua negara vs skenario", sub = sprintf("Pemusatan memakai rata-rata %d negara agar koefisien sebanding", n_obs),
          reactableOutput("tabel_peng")),
    kartu(kelas = "kartu-baca", judul = "Pembacaan", uiOutput("peng_teks"))
  )
)

# =============================================================================
# 7. Tentang
# =============================================================================
langkah_metode <- list(
  list("Mengumpulkan data", sprintf("Enam indikator World Bank tahun 2023 dikumpulkan. Negara dan wilayah yang datanya tidak lengkap dikeluarkan, sehingga tersisa %d negara.", n_obs)),
  list("Mengenali pola data", "Sebaran setiap variabel dan hubungannya dengan kematian balita dilihat lewat grafik, statistik deskriptif, dan korelasi."),
  list("Menyesuaikan skala", "Variabel yang sangat timpang (kematian balita, belanja kesehatan, dan kelahiran remaja) diubah ke skala logaritma agar polanya lebih teratur."),
  list("Memilih dan menguji model", "Model regresi linear berganda dan regresi polinomial dibandingkan. Model dengan galat prediksi terkecil (validasi silang) dan nilai AIC/BIC terendah dipilih, lalu diperiksa empat asumsi klasik dan kepekaannya terhadap negara ekstrem.")
)
anggota <- data.frame(
  nama = c("Moch. Arizal", "Kevin Yehezkiel Harianja", "Jonathan De Valentino Siahaan", "Muhammad Haifan Muzaffar"),
  nim  = c("164251057", "164251061", "164251083", "164251119"),
  stringsAsFactors = FALSE
)
inisial <- function(n) {
  k <- strsplit(gsub("\\.", "", n), " +")[[1]]
  toupper(paste0(substr(k[1], 1, 1), substr(k[2], 1, 1)))
}
kartu_anggota <- lapply(seq_len(nrow(anggota)), function(i)
  div(class = "anggota", span(class = "anggota-ava", inisial(anggota$nama[i])), tags$b(anggota$nama[i]),
      span(class = "anggota-nim", anggota$nim[i])))
hal_tentang <- tabPanelBody("tentang",
  kepala("Tentang", "proyek ini", "Final project Eksplorasi dan Visualisasi Data, semester gasal 2026/2027, Universitas Airlangga."),
  div(class = "proyek",
    div(div(class = "proyek-logo", tags$img(src = "img/logo-unair.png", class = "logo-unair", alt = "Logo Universitas Airlangga"),
            tags$img(src = "img/logo-ftmm.png", class = "logo-ftmm", alt = "Logo Fakultas Teknologi Maju dan Multidisiplin")),
        span(class = "proyek-label", "Judul penelitian"),
        h3(judul_penelitian)),
    div(class = "proyek-fakta",
        div(icon("children"), span(tags$b("Nama proyek "), "PediaScope")),
        div(icon("book"), span(tags$b("Mata kuliah "), "Eksplorasi dan Visualisasi Data")),
        div(icon("calendar"), span(tags$b("Semester "), "Gasal 2026/2027")),
        div(icon("people-group"), span(tags$b("Kelas "), "SD-A1 · Kelompok 10")),
        div(icon("building-columns"), span(tags$b("Fakultas "), "Teknologi Maju dan Multidisiplin (FTMM)")),
        div(icon("school"), span(tags$b("Program studi "), "S1 Teknologi Sains Data, Universitas Airlangga")))),
  div(class = "blok-judul", h3("Anggota Kelompok 10"), span(sprintf("%d anggota", nrow(anggota)))),
  div(class = "tim-grid", kartu_anggota),
  div(class = "blok-judul", h3("Cara penelitian ini dilakukan"), span("Ringkas; rincian lengkap ada di laporan")),
  div(class = "grid-2",
    kartu(judul = "Empat langkah analisis",
          div(class = "metode", lapply(seq_along(langkah_metode), function(i) {
            l <- langkah_metode[[i]]
            div(class = "metode-item", span(class = "metode-no", i), div(tags$b(l[[1]]), p(l[[2]]), if (length(l) > 2) l[[3]]))
          }))),
    div(class = "kolom-tumpuk",
      kartu(judul = "Kesimpulan",
            p(sprintf("Belanja kesehatan, sanitasi, dan kelahiran remaja berhubungan signifikan dengan kematian balita antarnegara, sedangkan air minum dan imunisasi campak tidak signifikan setelah faktor lain diperhitungkan. Hubungan belanja kesehatan melengkung: manfaat tambahan belanja paling besar di negara berbelanja rendah. Karena itu regresi polinomial B1 (R² %s%%) lebih baik daripada regresi linear berganda (R² %s%%).",
                      fmt(100 * ringkas$R2_B1, 1), fmt(100 * ringkas$R2_RLB, 1)))),
      kartu(judul = "Sumber data",
            p(sprintf("World Bank, World Development Indicators (WDI), tahun 2023, %d negara. Kode indikator ada di halaman Data.", n_obs)),
            tags$a(href = "https://databank.worldbank.org/source/world-development-indicators", target = "_blank",
                   rel = "noopener", class = "tautan", icon("arrow-up-right-from-square"), "Buka WDI DataBank"),
            div(class = "catatan-sdg", tags$img(src = "img/sdg/sdg-03.png", class = "sdg-mini", alt = "SDG 3"),
                p("Ikon SDG milik Perserikatan Bangsa-Bangsa (PBB), digunakan untuk tujuan informasi sesuai SDG Guidelines. Penggunaan ini tidak menyiratkan dukungan PBB."))),
      kartu(judul = "Teknologi",
            p(sprintf("R %s.%s, Shiny, bslib, plotly, reactable, readxl, car, lmtest, tseries, MASS. Font Open Sauce One (SIL OFL). Versi dasbor %s.",
                      R.version$major, R.version$minor, versi_app))))
  )
)

# =============================================================================
# Halaman utuh
# =============================================================================
fluidPage(
  theme = bs_theme(version = 5, bg = pal$cream, fg = pal$ink, primary = pal$rust, secondary = pal$muted,
                   base_font = huruf, heading_font = huruf, font_scale = 0.95,
                   "border-radius" = "12px", "input-border-color" = pal$line),
  lang = "id",
  title = "PediaScope · Dasbor Kematian Balita",
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "icon", type = "image/png", href = "img/logo-unair.png"),
    # ?v= berubah tiap kali berkas diubah, sehingga browser tidak memakai salinan lama dari cache
    tags$link(rel = "stylesheet", href = paste0("css/tema.css?v=", as.integer(file.mtime("www/css/tema.css")))),
    tags$script(src = paste0("js/app.js?v=", as.integer(file.mtime("www/js/app.js"))))
  ),
  div(class = "kanvas",
    div(class = "cangkang",
      tags$aside(class = "sidebar",
        div(class = "merek", span(class = "merek-tanda", icon("children")),
            span(class = "merek-nama", HTML("Pedia<b>Scope</b>"))),
        tags$nav(class = "navi", `aria-label` = "Navigasi halaman",
          nav_item("home", "Home", "house", TRUE),
          nav_item("data", "Data", "table"),
          nav_item("eksplorasi", "Eksplorasi", "chart-column"),
          nav_item("pemodelan", "Pemodelan", "square-root-variable"),
          nav_item("simulator", "Simulasi", "sliders"),
          nav_item("pengaruh", "Kepekaan", "crosshairs"),
          nav_item("tentang", "Tentang", "circle-info"))
      ),
      tags$main(class = "utama",
        # Baris 1: jejak di kiri, logo institusi di kanan atas (tampil di semua halaman).
        # Baris 2: filter global di bawah logo (hanya halaman Data dan Eksplorasi).
        div(class = "bilah-atas",
          div(class = "bilah-baris",
            span(class = "jejak", icon("chart-simple"), "Eksplorasi dan Visualisasi Data · Kematian balita lintas negara"),
            logo_institusi),
          # Tata letak filter diatur oleh div dalam, bukan oleh pembungkus conditionalPanel,
          # karena gaya pembungkus itu berbeda antarversi Shiny.
          conditionalPanel("input.nav == 'data' || input.nav == 'eksplorasi'", class = "filter-wadah",
            div(class = "filter-global",
              selectizeInput("f_region", NULL, choices = sort(unique(dat$region_id)), multiple = TRUE, width = "230px",
                             options = list(placeholder = "Semua region", plugins = list("remove_button"))),
              selectizeInput("f_income", NULL, choices = lab_income, multiple = TRUE, width = "210px",
                             options = list(placeholder = "Semua pendapatan", plugins = list("remove_button"))),
              span(class = "chip-n", icon("earth-asia"), textOutput("n_aktif", inline = TRUE))))
        ),
        tabsetPanel(id = "halaman", type = "hidden",
                    hal_home, hal_data, hal_eksplorasi, hal_pemodelan, hal_simulator, hal_pengaruh, hal_tentang)
      )
    )
  ),
  tags$button(type = "button", class = "gelembung", `data-panduan` = "buka", `aria-label` = "Buka panduan halaman",
              icon("book-open"), span("Panduan")),
  tags$aside(class = "panduan", `aria-hidden` = "true", role = "dialog", `aria-label` = "Panduan halaman",
    div(class = "panduan-kepala", h3("Panduan halaman"),
        tags$button(type = "button", class = "tutup", `data-panduan` = "tutup", `aria-label` = "Tutup panduan", icon("xmark"))),
    uiOutput("panduan_isi"))
)
