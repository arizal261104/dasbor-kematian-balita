# =============================================================================
# ui.R: tata letak ala aplikasi (sidebar ikon + kartu), tema PPT kelompok 10
# =============================================================================

# ---------- Komponen kecil ----------
nav_item <- function(id, label, ikon, aktif = FALSE) {
  tags$button(type = "button", class = paste("navi-item", if (aktif) "is-active"), `data-goto` = id,
              `aria-label` = label, span(class = "navi-ikon", icon(ikon)), span(class = "navi-label", label))
}
kepala <- function(judul1, judul2, sub, kanan = NULL) {
  div(class = "kepala",
      div(class = "kepala-teks",
          h1(class = "kepala-judul", judul1, tags$br(), tags$em(judul2)),
          p(class = "kepala-sub", sub)),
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
catatan <- function(...) div(class = "catatan", icon("lightbulb"), div(...))
grafik <- function(id, tinggi = "320px") div(class = "grafik", plotlyOutput(id, height = tinggi))

# ---------- Ringkasan (halaman sambutan: informasi dasar, SDGs, peta, faktor, temuan) ----------
seksi <- function(label, judul, sub = NULL) {
  div(class = "seksi", span(class = "seksi-label", label), h3(judul), if (!is.null(sub)) p(sub))
}
sekilas_kartu <- function(ikon, label, nilai, sub) {
  div(class = "sekilas-kartu", ikon_tile(ikon), span(class = "sekilas-label", label), span(class = "sekilas-nilai", nilai), span(class = "sekilas-sub", sub))
}
nilai_ringkas <- function(k) {
  r <- kamus[kamus$kode == k, ]
  satu <- switch(k, X1 = "US$ per orang", X5 = "per 1.000", Y = "per 1.000", "%")
  med <- if (k == "X1") paste0("US$", fmt(r$median, 0)) else if (satu == "%") paste0(fmt(r$median, 1), "%") else fmt(r$median, 1)
  rentang <- if (k == "X1") paste0(fmt(r$min, 0), "–", fmt(r$maks, 0)) else paste0(fmt(r$min, 1), "–", fmt(r$maks, 1))
  list(med = med, rentang = rentang, satuan = satu)
}
# Ikon SDG resmi PBB: dipakai utuh (tanpa potong, ubah warna, atau bayangan) sesuai SDG Guidelines
nama_sdg <- c("3" = "Kehidupan Sehat dan Sejahtera", "6" = "Air Bersih dan Sanitasi Layak")
ikon_sdg <- function(no, kelas = "sdg-ikon", alt = NULL) {
  tags$img(src = sprintf("img/sdg/sdg-%02d.png", as.integer(no)), class = kelas,
           alt = if (is.null(alt)) sprintf("SDG %s", no) else alt, loading = "lazy")
}
kartu_faktor <- function(k, alasan, sdg) {
  r <- kamus[kamus$kode == k, ]; v <- nilai_ringkas(k)
  div(class = "faktor",
      span(class = "faktor-kode", k), ikon_tile(r$ikon), h4(r$nama), p(alasan),
      div(class = "faktor-data", tags$b(v$med), sprintf("median 176 negara · rentang %s", v$rentang)),
      div(class = "faktor-sdg", ikon_sdg(sdg, "sdg-mini"), span(sprintf("Terkait SDG %s: %s", sdg, nama_sdg[[as.character(sdg)]]))))
}
temuan <- function(tag, ikon, angka, kecil = NULL, judul, isi, goto, tombol, kelas = "", teks = FALSE) {
  div(class = paste("temuan", kelas),
      div(class = "temuan-atas", ikon_tile(ikon), span(class = "temuan-tag", tag)),
      div(class = paste("temuan-angka", if (teks) "teks"), angka, if (!is.null(kecil)) tags$small(kecil)),
      h4(judul), p(isi),
      tags$button(type = "button", class = "temuan-link", `data-goto` = goto, tombol, icon("arrow-right")))
}

elemen_kapsul <- div(class = "kapsul-grafik", lapply(lab_income, function(l) {
  v <- median_income[[l]]
  div(class = "kapsul-kolom",
      span(class = "kapsul-nilai", fmt(v, 1)),
      div(class = "kapsul", span(style = sprintf("height:%.1f%%; background:%s", 100 * v / max(median_income), warna_income[l]))),
      span(class = "kapsul-label", l))
}))
pilihan_neg_ring <- setNames(dat$kode, dat$negara)[order(dat$negara)]
svg_garis  <- HTML('<svg viewBox="0 0 120 34" aria-hidden="true"><path d="M4 6 L116 29"/></svg>')
svg_lengkung <- HTML('<svg viewBox="0 0 120 34" aria-hidden="true"><path d="M4 4 C 22 26, 56 31, 116 31"/></svg>')
logo_institusi <- div(class = "institusi",
  tags$img(src = "img/logo-unair.png", class = "logo-unair", alt = "Logo Universitas Airlangga"),
  span(class = "institusi-nama", "Universitas Airlangga"),
  span(class = "institusi-garis"),
  tags$img(src = "img/logo-ftmm.png", class = "logo-ftmm", alt = "Logo Fakultas Teknologi Maju dan Multidisiplin"))
strip_sdg <- div(class = "sdg-strip", role = "img", `aria-label` = "17 Tujuan Pembangunan Berkelanjutan; Tujuan 3 dan 6 disorot",
  lapply(1:17, function(i) span(class = paste("sdg-sel", if (i %in% c(3, 6)) "is-sorot"), ikon_sdg(i, "sdg-strip-ikon"))))

hal_ringkasan <- tabPanelBody("ringkasan",
  # ----- hero -----
  div(class = "hero2",
    div(class = "hero2-teks",
      div(class = "hero2-baris-atas",
          span(class = "hero2-kicker", span(class = "kicker-ikon", icon("graduation-cap")), "Final Project · Eksplorasi dan Visualisasi Data · Gasal 2026/2027")),
      h2("Faktor apa saja yang berhubungan dengan ", span(class = "sorot", "kematian balita"), " di berbagai negara?"),
      p(class = "hero2-lead", HTML(sprintf(
        "Penelitian ini menganalisis <b>%d negara</b> pada tahun 2023 untuk mengetahui hubungan belanja kesehatan, akses sanitasi, akses air minum, imunisasi campak, dan angka kelahiran remaja dengan angka kematian balita, salah satu indikator <b>SDG 3.2</b>.", n_obs))),
      div(class = "hero2-aksi",
        tags$button(type = "button", class = "btn-utama", `data-goto` = "eksplorasi", "Eksplorasi data", icon("arrow-right")),
        tags$button(type = "button", class = "btn-sekunder", `data-goto` = "simulator", icon("sliders"), "Simulasi prediksi")),
      div(class = "hero2-formal", tags$b("Judul penelitian"),
          "Analisis Faktor-Faktor yang Berkaitan dengan Angka Kematian Balita Lintas Negara Tahun 2023 Menggunakan Regresi Linear Berganda dan Regresi Polinomial")),
    div(class = "hero2-visual",
      div(class = "kartu-kurva",
        div(div(class = "kartu-kurva-judul", "Semakin tinggi belanja kesehatan, semakin rendah kematian balita"),
            div(class = "kartu-kurva-sub", sprintf("Kurva hasil estimasi model; setiap titik mewakili satu negara (70 dari %d negara ditampilkan). Penurunan paling tajam terjadi pada negara dengan belanja kesehatan rendah.", n_obs))),
        div(class = "kurva-wadah", HTML(kurva_hero)),
        div(class = "kurva-sumbu", span("Belanja kesehatan rendah"), span("Belanja kesehatan tinggi →"))),
      div(class = "melayang m1", ikon_tile("earth-asia"), div(tags$b(sprintf("%d negara", n_obs)), span("World Bank WDI · 2023"))),
      div(class = "melayang m2 gelap", ikon_sdg(3, "sdg-chip"),
          div(tags$b("Target SDG 3.2"), span(sprintf("%d dari %d negara sudah ≤ 25 per 1.000", n_sdg, n_obs)))))
  ),

  # ----- informasi dasar -----
  div(class = "sekilas",
    sekilas_kartu("bullseye", "Topik", "SDG 3.2", "Menurunkan kematian bayi baru lahir dan balita yang dapat dicegah."),
    sekilas_kartu("database", "Data", "World Bank WDI 2023", sprintf("%d negara dengan data lengkap dari 217 negara.", n_obs)),
    sekilas_kartu("diagram-project", "Metode", "Regresi linear berganda dan polinomial", "Kedua model dibandingkan untuk menentukan model terbaik."),
    sekilas_kartu("users", "Tim", "kelompok 10 · SD-A1", "S1 Teknologi Sains Data, FTMM, Universitas Airlangga.")
  ),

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
            div(tags$b(n_sdg), span(sprintf("negara (%s%%) sudah mencapai angka kematian balita ≤ 25 per 1.000 pada 2023", fmt(100 * n_sdg / n_obs, 0)))),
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
          sub = "Abu-abu: negara yang tidak dianalisis. Garis hitam: Indonesia. Garis oranye: negara yang dipilih.",
          aksi = segmen("ring_peta", setNames(kamus$kode, kamus$pendek), "Y"),
          div(class = "peta-grafik", plotlyOutput("peta_ringkasan", height = "385px")),
          div(class = "peta-baca", span(icon("hand-pointer"), "Klik negara untuk melihat profilnya"),
              span(icon("magnifying-glass-plus"), "Gulir atau seret untuk memperbesar peta"))),
    kartu(kelas = "kartu-profil",
          div(class = "profil-pilih", selectizeInput("ring_negara", NULL, choices = pilihan_neg_ring, selected = "IDN", width = "100%")),
          uiOutput("profil_negara"))
  ),

  # ----- metode -----
  seksi("Metode", tagList("Tahapan ", span(class = "sorot sorot-lembut", "analisis")),
        "Analisis dilakukan dalam tiga tahap, mulai dari penyiapan data hingga pemilihan model terbaik."),
  div(class = "langkah-baris",
    div(class = "langkah", div(class = "langkah-no", "1"), h4("Pengumpulan dan pembersihan data"),
        p(HTML(sprintf("Enam indikator World Bank dikumpulkan untuk 217 negara. Negara dengan data tidak lengkap dikeluarkan, sehingga tersisa <b>%d negara</b>.", n_obs))),
        div(class = "corong langkah-corong",
            div(class = "corong-baris", span("Negara di metadata"), tags$b("217")),
            div(class = "corong-baris", span("Data tidak lengkap"), tags$b("−41")),
            div(class = "corong-baris is-akhir", span("Dianalisis"), tags$b(n_obs)))),
    div(class = "langkah", div(class = "langkah-no", "2"), h4("Pembentukan model regresi"),
        p("Kedua model menganalisis kelima faktor secara bersamaan. Perbedaannya terletak pada bentuk hubungan yang diasumsikan."),
        div(class = "langkah-versus",
            div(class = "versus", svg_garis, tags$b("Regresi linear berganda"), "Hubungan linear: pengaruh faktor tetap pada setiap tingkat belanja."),
            div(class = "versus", svg_lengkung, tags$b("Regresi polinomial"), "Hubungan nonlinear (melengkung): pengaruh dapat berubah pada tingkat belanja yang berbeda."))),
    div(class = "langkah", div(class = "langkah-no", "3"), h4("Perbandingan dan evaluasi model"),
        p("Kedua model dibandingkan dengan ukuran yang sama untuk memilih model terbaik, kemudian diperiksa kestabilan hasilnya."),
        div(class = "langkah-poin",
            div(class = "poin", icon("bullseye"), span(tags$b("Kesesuaian model"), "seberapa baik model menjelaskan data (R², AIC)")),
            div(class = "poin", icon("shuffle"), span(tags$b("Akurasi prediksi"), "kesalahan prediksi pada data uji (validasi silang)")),
            div(class = "poin", icon("shield-halved"), span(tags$b("Kestabilan hasil"), "pengaruh observasi ekstrem terhadap kesimpulan"))))
  ),

  # ----- lima faktor -----
  seksi("Variabel penelitian", tagList("Lima faktor yang ", span(class = "sorot sorot-lembut", "diteliti")),
        sprintf("Kelima faktor diduga berhubungan dengan angka kematian balita. Variabel respons adalah angka kematian balita, dengan median %s per 1.000 kelahiran hidup di %d negara.", fmt(y_median, 1), n_obs)),
  div(class = "faktor-baris",
    kartu_faktor("X1", "Mencakup pembiayaan fasilitas, tenaga kesehatan, obat, dan vaksin. Negara dengan belanja lebih tinggi umumnya memiliki layanan kesehatan yang lebih lengkap.", 3),
    kartu_faktor("X2", "Sanitasi layak mencegah pencemaran lingkungan oleh tinja, yang menjadi penyebab diare dan infeksi pada balita.", 6),
    kartu_faktor("X3", "Air minum yang aman menurunkan risiko penyakit yang ditularkan melalui air, seperti diare.", 6),
    kartu_faktor("X4", "Campak sangat menular dan dapat berakibat fatal pada balita. Cakupannya juga mencerminkan jangkauan program imunisasi.", 3),
    kartu_faktor("X5", "Kehamilan pada usia remaja meningkatkan risiko kesehatan ibu dan bayi, serta sering berkaitan dengan rendahnya pendidikan dan akses layanan.", 3)
  ),

  # ----- temuan utama -----
  seksi("Hasil", tagList("Temuan ", span(class = "sorot sorot-lembut", "utama")),
        "Ringkasan hasil penelitian dengan bahasa sederhana. Seluruh temuan menunjukkan hubungan (asosiasi), bukan sebab-akibat."),
  div(class = "temuan-grid",
    temuan("Belanja kesehatan", "hand-holding-dollar", paste0(fmt_min(ringkas$elastisitas, 2), "%"), "kematian balita",
           "Belanja kesehatan yang lebih tinggi berhubungan dengan kematian balita yang lebih rendah.",
           "Kenaikan belanja kesehatan per kapita sebesar 1% berhubungan dengan penurunan angka kematian balita sekitar 0,37%, dengan faktor lain dianggap tetap.",
           "model", "Lihat hasil estimasi", kelas = "utama lebar"),
    temuan("Kelahiran remaja", "person-pregnant", paste0(fmt_tanda(ringkas$efek_X5, 2), "%"), "kematian balita",
           "Angka kelahiran remaja yang lebih tinggi berhubungan dengan kematian balita yang lebih tinggi.",
           "Kenaikan angka kelahiran remaja sebesar 1% berhubungan dengan kenaikan angka kematian balita sekitar 0,30%. Hubungan ini belum tentu sebab-akibat langsung; faktor ini dapat mencerminkan kondisi lain seperti pendidikan dan akses layanan kesehatan.",
           "model", "Lihat hasil estimasi", kelas = "lebar"),
    temuan("Sanitasi", "toilet", paste0(fmt_min(ringkas$efek_X2, 1), "%"), "per kenaikan 1 poin persen",
           "Akses sanitasi yang lebih baik berhubungan dengan kematian balita yang lebih rendah.",
           sprintf("Namun, akses sanitasi dan air minum berkorelasi sangat kuat (r = %s), sehingga pengaruh masing-masing sulit dipisahkan.", fmt(cor(dat$X2, dat$X3), 2)),
           "eksplorasi", "Lihat korelasi antarvariabel"),
    temuan("Air minum dan imunisasi", "faucet-drip", "Tidak signifikan", NULL,
           "Akses air minum dan imunisasi campak tidak berpengaruh signifikan dalam model.",
           sprintf("Hal ini tidak berarti keduanya tidak penting. Setelah faktor lain diperhitungkan, pengaruh tambahannya terlalu kecil untuk dibedakan dari variasi acak pada data %d negara.", n_obs),
           "model", "Lihat uji signifikansi", teks = TRUE),
    temuan("Bentuk hubungan", "bezier-curve", "Nonlinear", NULL,
           "Hubungan belanja kesehatan dengan kematian balita tidak berbentuk garis lurus.",
           "Penurunan kematian balita paling besar terjadi pada negara dengan belanja kesehatan rendah, lalu melandai pada belanja tinggi. Karena itu, regresi polinomial memberikan hasil terbaik.",
           "simulator", "Buka simulasi prediksi", teks = TRUE)
  ),

  # ----- kesenjangan + keterbatasan -----
  div(class = "baris-bawah",
    kartu(judul = "Kesenjangan antarkelompok pendapatan",
          sub = sprintf("Median angka kematian balita per 1.000 kelahiran hidup menurut kelompok pendapatan negara. Sebanyak %d dari %d negara sudah berada di bawah 25 (ambang SDG 3.2).", n_sdg, n_obs),
          elemen_kapsul),
    kartu(judul = "Keterbatasan penelitian",
          tags$ul(class = "daftar-batas",
            tags$li(ikon_tile("link"), div(tags$b("Bersifat asosiatif. "), "Data potong lintang (satu tahun) menunjukkan hubungan antarvariabel, tetapi tidak membuktikan sebab-akibat.")),
            tags$li(ikon_tile("earth-asia"), div(tags$b("Cakupan data terbatas. "), sprintf("Hanya %d dari 217 negara yang memiliki data lengkap; negara berpendapatan tinggi sedikit kurang terwakili (selisih 5,5 poin persentase).", n_obs))),
            tags$li(ikon_tile("chart-simple"), div(tags$b("Prediksi berupa nilai median. "), "Hasil prediksi menggambarkan nilai tengah negara dengan karakteristik serupa, bukan nilai pasti suatu negara.")),
            tags$li(ikon_tile("crosshairs"), div(tags$b("Seluruh observasi dipertahankan. "), "Nilai ekstrem tidak dihapus karena merupakan data nyata; pengaruhnya diuji pada halaman Pengaruh."))))
  ),

  # ----- pita ajakan ke sisi teknis -----
  div(class = "pita",
    div(class = "pita-teks", h3("Detail analisis statistik"),
        p("Hasil estimasi, uji asumsi klasik, dan perbandingan akurasi kedua model tersedia pada halaman teknis.")),
    div(class = "pita-aksi",
        tags$button(type = "button", class = "btn-terang", `data-goto` = "model", "Estimasi model", icon("arrow-right")),
        tags$button(type = "button", class = "btn-garis", `data-goto` = "perbandingan", "Perbandingan model"),
        downloadButton("unduh_lengkap_ringkas", "Unduh data bersih")))
)

# ---------- Data ----------
kartu_kamus <- lapply(seq_len(nrow(kamus)), function(i) {
  k <- kamus[i, ]; v <- nilai_ringkas(k$kode)
  fakta <- function(label, isi) div(span(label), tags$b(isi))
  div(class = paste("kamus-kartu", if (k$kode == "Y") "is-y"),
      div(class = "kamus-atas", ikon_tile(k$ikon),
          div(class = "kamus-judul", span(class = "kamus-kode", k$kode), span(class = "kamus-nama", k$nama)),
          span(class = "kamus-peran", k$peran)),
      p(class = "kamus-uraian", k$deskripsi),
      div(class = "kamus-fakta",
          fakta("Median", v$med),
          fakta("Rentang", v$rentang),
          div(class = "penuh", span("Satuan"), tags$b(k$satuan)),
          div(class = "penuh", span("Bentuk di model"), tags$b(k$bentuk)),
          div(class = "penuh", span("Kode WDI"), tags$b(span(class = "kode-wdi", k$wdi)))))
})
hal_data <- tabPanelBody("data",
  kepala("Data", "penelitian", "Sumber: World Bank, World Development Indicators. Unit: negara. Tahun: 2023."),
  kartu(judul = "Kamus variabel",
        sub = "Satu respons dan lima prediktor. Median dan rentang dihitung dari 176 negara; bentuk di model menunjukkan apakah variabel dipakai dalam skala asli atau logaritma (ln).",
        div(class = "kamus-grid", kartu_kamus)),
  div(class = "grid-sisi",
    div(class = "kolom-sisi",
      kartu(judul = "Dari 217 menjadi 176 negara",
            div(class = "corong",
                div(class = "corong-baris", span("Negara di metadata WDI"), tags$b("217")),
                div(class = "corong-baris", span("Dikeluarkan: data tidak lengkap"), tags$b("−41")),
                div(class = "corong-baris is-akhir", span("Dianalisis (listwise deletion)"), tags$b("176"))),
            p(class = "kartu-catatan", "Tidak ada duplikasi atau nilai di luar rentang logis. Tidak ada negara yang dihapus sebagai outlier."))
    ),
    kartu(judul = "Tabel data", sub = textOutput("info_tabel", inline = TRUE),
          aksi = div(class = "grup-tombol",
                     downloadButton("unduh_filter", "CSV sesuai filter", class = "btn-kecil"),
                     downloadButton("unduh_lengkap", "CSV lengkap", class = "btn-kecil")),
          reactableOutput("tabel_data"))
  )
)

# ---------- Eksplorasi ----------
pilihan_var <- setNames(kamus$kode, label_var[kamus$kode])
pilihan_x <- pilihan_var[pilihan_var != "Y"]
hal_eksplorasi <- tabPanelBody("eksplorasi",
  kepala("Eksplorasi", "data", "Distribusi, hubungan, korelasi, dan sebaran geografis. Filter region dan pendapatan di kanan atas berlaku di halaman ini."),
  div(class = "grid-2",
    kartu(judul = "Distribusi variabel", sub = uiOutput("teks_dist", inline = TRUE),
          aksi = tagList(
            div(class = "pilih-kecil", selectInput("eks_var", NULL, choices = pilihan_var, selected = "Y", width = "190px")),
            segmen("eks_skala", c("Asli" = "asli", "Log" = "log")),
            segmen("eks_mode", c("Histogram" = "hist", "Per pendapatan" = "box"))),
          grafik("plot_dist", "330px")),
    kartu(judul = "Hubungan dengan kematian balita", sub = uiOutput("teks_scatter", inline = TRUE),
          aksi = tagList(
            div(class = "pilih-kecil", selectInput("eks_x", NULL, choices = pilihan_x, selected = "X1", width = "190px")),
            segmen("eks_sc", c("Y vs X" = "asli", "ln Y vs X" = "lny", "ln Y vs ln X" = "loglog"), "asli")),
          grafik("plot_scatter", "330px"))
  ),
  div(class = "grid-2 grid-2-lebar",
    kartu(judul = "Korelasi antarvariabel", sub = uiOutput("teks_korelasi", inline = TRUE),
          aksi = segmen("eks_kor", c("Pearson" = "pearson", "Spearman" = "spearman")),
          grafik("plot_korelasi", "360px")),
    kartu(judul = "Peta dunia", sub = "Abu-abu: negara tanpa data lengkap atau di luar filter.",
          aksi = div(class = "pilih-kecil", selectInput("eks_peta", NULL, choices = pilihan_var, selected = "Y", width = "190px")),
          grafik("plot_peta", "360px"))
  )
)

# ---------- Pemilihan bentuk data ----------
kartu_bentuk <- div(class = "bentuk-baris", lapply(names(rumus_bentuk), function(kd) {
  b <- tab_bentuk[kd, ]; i <- info_bentuk[info_bentuk$kode == kd, ]
  lolos <- function(p) if (p >= alpha) span(class = "status ok", icon("check"), "lolos") else span(class = "status gagal", icon("xmark"), "gagal")
  tags$button(type = "button", class = paste("bentuk-kartu", if (kd == "M4") "is-pilih"),
              `data-input` = "bentuk_pilih", `data-pilih` = kd,
              div(class = "bentuk-atas", span(class = "bentuk-kode", kd),
                  if (kd == "M4") span(class = "lencana", "Terpilih")),
              div(class = "bentuk-rumus", sprintf("%s ~ %s + X2…X4 + ln X5", i$respons, i$x1)),
              div(class = "bentuk-catatan", i$catatan),
              div(class = "bentuk-metrik",
                  div(span("AIC setara"), tags$b(fmt(b$AIC, 1))),
                  div(span("Normalitas"), lolos(b$SW_p)),
                  div(span("Homoskedastis"), lolos(b$BP_p))))
}))
hal_bentuk <- tabPanelBody("bentuk",
  kepala("Pemilihan", "bentuk data", "Mengapa model memakai ln Y, ln X1, dan ln X5? Bentuk data diuji dengan membandingkan model, dalam empat langkah (Bab 4)."),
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
  kartu(judul = "Tabel perbandingan M1–M4",
        sub = HTML("AIC dan BIC model ln Y diberi koreksi Jacobian (+2∑ ln Y) agar sebanding. CV dihitung pada skala Y asli (10-fold, 20 ulangan)."),
        reactableOutput("tabel_bentuk")),
  div(class = "grid-2",
    kartu(judul = "Profil Box-Cox untuk Y",
          sub = sprintf("λ terbaik %s, CI 95%% [%s; %s]. λ = 0 berarti logaritma.",
                        fmt(lambda_hat, 2), fmt(ci_lambda[1], 2), fmt(ci_lambda[2], 2)),
          grafik("plot_boxcox", "290px")),
    kartu(judul = "Kemiringan sebelum dan sesudah log", sub = "Skewness mendekati 0 berarti simetris.",
          grafik("plot_skew", "290px"))
  ),
  kartu(judul = "Diagnostik residual", sub = uiOutput("teks_resid_bentuk", inline = TRUE),
        aksi = span(class = "petunjuk", icon("hand-pointer"), "Klik kartu M1–M4 di atas untuk berganti model"),
        div(class = "grid-2 tanpa-jarak", grafik("plot_resid_bentuk", "280px"), grafik("plot_qq_bentuk", "280px"))),
  div(class = "grid-2",
    kartu(kelas = "kartu-pro", judul = "Yang mendukung M4",
          tags$ul(
            tags$li(sprintf("AIC dan BIC setara terendah (AIC %s; M3 %s; M2 %s; M1 %s).", fmt(tab_bentuk["M4", "AIC"], 1),
                            fmt(tab_bentuk["M3", "AIC"], 1), fmt(tab_bentuk["M2", "AIC"], 1), fmt(tab_bentuk["M1", "AIC"], 1))),
            tags$li(sprintf("Bersama M3, lolos normalitas dan homoskedastisitas (M4: SW p = %s; BP p = %s), sedangkan M1 dan M2 gagal keduanya.",
                            fmt_p(tab_bentuk["M4", "SW_p"]), fmt_p(tab_bentuk["M4", "BP_p"]))),
            tags$li(sprintf("Lebih baik dari M3 pada RESET (p = %s vs %s).", fmt_p(tab_bentuk["M4", "RESET_p"]), fmt_p(tab_bentuk["M3", "RESET_p"]))),
            tags$li(sprintf("Skewness Y turun dari %s ke %s; X1 dari %s ke %s; X5 dari %s ke %s.",
                            fmt_min(tab_skew$asli[6], 2), fmt_min(tab_skew$log[6], 2),
                            fmt_min(tab_skew$asli[1], 2), fmt_min(tab_skew$log[1], 2),
                            fmt_min(tab_skew$asli[5], 2), fmt_min(tab_skew$log[5], 2))),
            tags$li(sprintf("Box-Cox: λ = 0 berada %s CI [%s; %s].",
                            if (ci_lambda[1] <= 0 && ci_lambda[2] >= 0) "di dalam" else "di luar", fmt(ci_lambda[1], 2), fmt(ci_lambda[2], 2))))),
    kartu(kelas = "kartu-kontra", judul = "Yang perlu dicatat",
          tags$ul(
            tags$li(sprintf("Galat absolut (CV-RMSE skala Y) lebih kecil pada model Y asli (%s vs %s), karena didominasi negara ber-Y besar.",
                            fmt(tab_bentuk["M2", "CV_RMSE"], 1), fmt(tab_bentuk["M4", "CV_RMSE"], 1))),
            tags$li(sprintf("RESET masih menolak kelinieran pada M4 (p = %s): ln X5 mengurangi kelengkungan, tetapi belum menghapusnya. Itu alasan polinomial.",
                            fmt_p(tab_bentuk["M4", "RESET_p"]))),
            tags$li("Pada keluarga polinomial, akar X5 nyaris setara dengan ln X5 (selisih AIC < 2). ln X5 dipakai di semua model agar perbandingan konsisten.")))
  ),
  div(class = "blok-judul", h3("Langkah D · Delapan kombinasi akhir"),
      span("Dua pembanding (huruf miring) memakai X5 skala asli")),
  kartu(judul = "Dari 72 kombinasi dipersempit menjadi 8",
        sub = uiOutput("teks_cvj", inline = TRUE),
        reactableOutput("tabel_delapan"),
        p(class = "kartu-catatan", "Uji F hanya dibaca di dalam pasangan (A: ln X1; B: X1 asli). Antarpasangan memakai AIC, BIC, dan CV karena modelnya tidak bersarang. G6 menjadi B1; G1, G2, G5 menjadi RLB, B0, dan A1; G3, G4, G7, G8 (X3 → ln(101 − X3)) hanya uji kepekaan."))
)

# ---------- Model ----------
pilihan_model <- setNames(kode_model, kode_model)
hal_model <- tabPanelBody("model",
  kepala("Estimasi", "model", "Koefisien, uji signifikansi, dan empat asumsi klasik untuk setiap model.",
         kanan = segmen("model_pilih", pilihan_model, "RLB")),
  uiOutput("model_strip"),
  uiOutput("model_tafsir"),
  kartu(kelas = "kartu-persamaan", uiOutput("model_persamaan")),
  div(class = "grid-2",
    kartu(judul = "Uji t parsial", sub = uiOutput("teks_uji_t", inline = TRUE), grafik("plot_t", "330px")),
    kartu(judul = "Koefisien", sub = "Estimasi, CI 95%, dan p-value. Galat baku dan t ada di tooltip grafik uji t.", reactableOutput("tabel_koef"))
  ),
  div(class = "blok-judul", h3("Empat asumsi klasik"), span("α = 0,05 · data potong lintang, autokorelasi tidak diuji")),
  uiOutput("model_asumsi"),
  div(class = "grid-3",
    kartu(judul = "Residual vs nilai prediksi", sub = "Pola acak di sekitar nol = varians konstan", grafik("plot_resfit", "270px")),
    kartu(judul = "Q-Q plot residual", sub = "Titik di garis = residual normal", grafik("plot_qq", "270px")),
    kartu(judul = "VIF tiap suku", sub = "Batas 10 untuk multikolinearitas", grafik("plot_vif", "270px"))
  )
)

# ---------- Simulator ----------
pilihan_negara <- c("Profil median (kustom)" = "", setNames(dat$kode, paste0(dat$negara, " (", dat$kode, ")"))[order(dat$negara)])
hal_simulator <- tabPanelBody("simulator",
  kepala("Kurva &", "simulator", "Geser nilai prediktor dan lihat prediksi tiap model, lengkap dengan interval kepercayaan."),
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
            sliderInput("sim_x2", "X2 · Sanitasi dasar (%)", min = 10, max = 100, value = round(median(dat$X2), 1), step = 0.1, ticks = FALSE),
            sliderInput("sim_x3", "X3 · Air minum dasar (%)", min = 35, max = 100, value = round(median(dat$X3), 1), step = 0.1, ticks = FALSE),
            sliderInput("sim_x4", "X4 · Imunisasi campak (%)", min = 24, max = 99, value = round(median(dat$X4)), step = 1, ticks = FALSE),
            sliderInput("sim_x5", "X5 · Kelahiran remaja (per 1.000)", min = 0.5, max = 163.1, value = round(median(dat$X5), 1), step = 0.1, ticks = FALSE)),
      kartu(judul = "Tampilan",
            div(class = "cek-model", checkboxGroupInput("sim_model", "Model", choices = setNames(kode_model, paste0(kode_model, " · ", info_model$judul)),
                                                        selected = c("RLB", "A1", "B1"))),
            segmen("sim_skala", c("Y (per 1.000)" = "y", "ln Y" = "lny"), "y", label = "Sumbu tegak"),
            segmen("sim_sumbu", c("Linear" = "lin", "Log" = "log"), "lin", label = "Sumbu X1"),
            checkboxInput("sim_pi", "Tampilkan interval prediksi 95%", FALSE))
    ),
    div(class = "kolom-utama",
      kartu(judul = "Kurva prediksi terhadap belanja kesehatan",
            sub = "Prediktor lain ditahan pada nilai di panel kiri. Pita = CI 95% rata-rata kondisional.",
            grafik("plot_kurva", "420px")),
      uiOutput("sim_kartu"),
      uiOutput("sim_catatan")
    )
  )
)

# ---------- Perbandingan ----------
elemen_laporan <- div(class = "laporan-grid", lapply(kode_model, function(k) {
  r2 <- banding[k, "R2"]
  div(class = "laporan",
      ikon_tile("file-lines"),
      div(class = "laporan-isi",
          div(class = "laporan-judul", paste0(k, " · ", info_model[k, "judul"])),
          div(class = "laporan-baris",
              div(class = "trek", span(style = sprintf("width:%.1f%%; background:%s", 100 * r2, warna_model[[k]]))),
              span(class = "laporan-nilai", paste0(fmt(100 * r2, 1), "%")))))
}))
stat <- function(ikon, nilai, label, sub, fokus = FALSE) {
  div(class = paste("stat", if (fokus) "is-fokus"), ikon_tile(ikon), div(class = "stat-nilai", nilai), div(class = "stat-label", label), div(class = "stat-sub", sub))
}
elemen_akurasi <- tagList(
  div(class = "blok-judul", h3("Ringkasan akurasi"), span("Ukuran kecocokan utama dan batas tafsir kurva")),
  div(class = "stat-baris",
    stat("chart-line", paste0(fmt(100 * ringkas$R2_RLB, 1), "%"), "R² RLB", "variasi ln Y yang dijelaskan model linear"),
    stat("trophy", paste0(fmt(100 * ringkas$R2_B1, 1), "%"), "R² B1", "terbaik di AIC, BIC, dan CV", fokus = TRUE),
    stat("bullseye", fmt(banding["B1", "CV"], 4), "CV-RMSE B1", sprintf("terendah; RLB %s", fmt(banding["RLB", "CV"], 4))),
    stat("triangle-exclamation", fmt_usd(titik_balik_B1), "Titik balik B1", sprintf("batas tafsir, bukan target (%d negara di atasnya)", n_atas_B1))),
  div(class = "blok-judul", h3("Variasi yang dijelaskan"), span(HTML("R² tiap model, respons ln Y"))),
  elemen_laporan
)

hal_perbandingan <- tabPanelBody("perbandingan",
  kepala("Perbandingan", "model", "RLB dan regresi polinomial dibandingkan dengan ukuran yang sebanding (respons sama: ln Y)."),
  elemen_akurasi,
  kartu(judul = "Empat model utama", sub = "Sorotan = nilai terbaik di tiap kolom. CV = RMSE validasi silang 10-fold × 20 pada skala ln Y.",
        reactableOutput("tabel_banding")),
  div(class = "grid-2",
    kartu(judul = "Galat validasi silang", sub = "Makin pendek makin akurat untuk negara yang tidak dipakai melatih model", grafik("plot_cv", "300px")),
    kartu(judul = "Kriteria informasi", sub = "AIC dan BIC (makin kecil makin baik)", grafik("plot_ic", "300px"))
  ),
  div(class = "grid-2",
    kartu(judul = "Uji F parsial di dalam pasangan", sub = "Uji F hanya sah untuk model bersarang",
          reactableOutput("tabel_uji_f")),
    kartu(judul = "Kandidat yang ditolak", sub = "Kuadrat ln X5, orde 3, dan interaksi, dibandingkan dengan induknya",
          reactableOutput("tabel_kandidat"))
  ),
  div(class = "blok-judul", h3("Cara membaca")),
  div(class = "grid-3",
    kartu(kelas = "kartu-baca", judul = "Pasangan 1 · skala log",
          p(sprintf("RLB → A1: (ln X1)² signifikan (F = %s; p = %s). Kuadrat ln X5 di atas A1 tidak diperlukan (p = %s). CV turun dari %s ke %s.",
                    fmt(tab_uji_f$F[1], 2), fmt_p(tab_uji_f$p[1]), fmt_p(tab_kandidat$p[tab_kandidat$Kandidat == "A1 + (ln X5)²"]),
                    fmt(banding["RLB", "CV"], 4), fmt(banding["A1", "CV"], 4)))),
    kartu(kelas = "kartu-baca", judul = "Pasangan 2 · skala asli",
          p(sprintf("B0 → B1: X1² sangat signifikan (F = %s; p = %s). AIC turun dari %s ke %s dan RESET membaik dari p = %s menjadi p = %s, sehingga linearitas tidak lagi ditolak.",
                    fmt(tab_uji_f$F[2], 2), fmt_p(tab_uji_f$p[2]), fmt(banding["B0", "AIC"], 1), fmt(banding["B1", "AIC"], 1),
                    fmt_p(banding["B0", "RESET_p"]), fmt_p(banding["B1", "RESET_p"])))),
    kartu(kelas = "kartu-baca", judul = "Lintas pasangan",
          p(sprintf("B1 unggul atas A1 di AIC (selisih %s poin), BIC, dan CV. Perbandingan ini memakai AIC/BIC/CV, bukan uji F, karena B1 tidak bersarang di A1.",
                    fmt(banding["A1", "AIC"] - banding["B1", "AIC"], 1))))
  ),
  div(class = "blok-judul", h3("Model mana untuk tujuan apa?")),
  div(class = "grid-3",
    div(class = "tujuan", ikon_tile("bullhorn"), h4("Komunikasi kebijakan"), tags$b("RLB"),
        p(sprintf("Satu elastisitas yang mudah disampaikan: belanja +1%% → kematian balita %s%%. Keterbatasan: RESET masih menolak (p = %s) dan sanitasi sulit dipisahkan dari air minum (r = %s).",
                  fmt_min(ringkas$elastisitas, 2), fmt_p(banding["RLB", "RESET_p"]), fmt(cor(dat$X2, dat$X3), 2)))),
    div(class = "tujuan is-fokus", ikon_tile("bullseye"), h4("Pola nonlinier & prediksi"), tags$b("B1"),
        p(sprintf("Galat terkecil dan lolos RESET (p = %s). Jangan dipakai di atas %s.", fmt_p(banding["B1", "RESET_p"]), fmt_usd(titik_balik_B1)))),
    div(class = "tujuan", ikon_tile("arrow-trend-down"), h4("Kurva tak berbalik"), tags$b("A1"),
        p(sprintf("Memperluas RLB dan menjaga kurva menurun sampai negara berbelanja tertinggi. RESET menolak tipis (p = %s).", fmt_p(banding["A1", "RESET_p"]))))
  )
)

# ---------- Pengaruh ----------
pilihan_keluar <- setNames(dat$kode, paste0(dat$negara, " (", dat$kode, ")"))[order(dat$negara)]
hal_pengaruh <- tabPanelBody("pengaruh",
  kepala("Observasi", "berpengaruh", "Keluarkan negara tertentu dan lihat apakah kesimpulan berubah. Model diestimasi ulang langsung.",
         kanan = segmen("peng_model", pilihan_model, "RLB")),
  kartu(kelas = "kartu-kontrol",
        div(class = "kontrol-baris",
            div(class = "kontrol-pilih",
                selectizeInput("peng_keluar", "Negara yang dikeluarkan", choices = pilihan_keluar, multiple = TRUE,
                               options = list(placeholder = "Klik titik di grafik atau cari negara…", plugins = list("remove_button")),
                               width = "100%")),
            div(class = "kontrol-preset", span(class = "label-kecil", "Skenario cepat"),
                div(class = "grup-tombol",
                    actionButton("peng_semua", "Semua negara", class = "btn-pil"),
                    actionButton("peng_mne", "Tanpa Montenegro", class = "btn-pil"),
                    actionButton("peng_usa", "Tanpa AS", class = "btn-pil"),
                    actionButton("peng_top3", "Tanpa 3 teratas", class = "btn-pil"),
                    actionButton("peng_4n", "Tanpa semua D > 4/n", class = "btn-pil"))))),
  uiOutput("peng_kpi"),
  div(class = "grid-2",
    kartu(judul = "Cook's distance", sub = uiOutput("teks_cook", inline = TRUE), grafik("plot_cook", "320px")),
    kartu(judul = "Leverage vs residual", sub = "Ukuran titik sebanding Cook's D. Klik titik untuk mengeluarkan atau memasukkan negara.",
          grafik("plot_levres", "320px"))
  ),
  div(class = "grid-sisi grid-sisi-kanan",
    kartu(judul = "Koefisien: semua negara vs skenario", sub = "Pemusatan memakai rata-rata 176 negara agar koefisien sebanding",
          reactableOutput("tabel_peng")),
    kartu(kelas = "kartu-baca", judul = "Pembacaan", uiOutput("peng_teks"))
  )
)

# ---------- Tentang ----------
langkah_metode <- list(
  c("Data", "Enam indikator WDI 2023, listwise deletion (217 → 176 negara)."),
  c("EDA", "Distribusi, korelasi Pearson vs Spearman, VIF awal, Cook's D model awal."),
  c("Bentuk data", "Bentuk X5, M1–M4, transformasi lain, lalu 8 kombinasi akhir: AIC/BIC, CV, CV jujur, asumsi, Box-Cox."),
  c("RLB", "OLS ln Y ~ ln X1 + X2…X4 + ln X5, uji F dan t, R², empat asumsi, diagnostik pengaruh."),
  c("Polinomial", "Hierarki dan pemusatan, uji F parsial per pasangan, titik balik, kemiringan lokal."),
  c("Perbandingan", "AIC, BIC, CV 10-fold × 20, asumsi, dan sensitivitas observasi berpengaruh.")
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
      span(class = "anggota-nim", anggota$nim[i]), span(class = "anggota-ket")))
hal_tentang <- tabPanelBody("tentang",
  kepala("Tentang", "proyek ini", "Final project Eksplorasi dan Visualisasi Data, semester gasal 2026/2027, Universitas Airlangga."),
  div(class = "proyek",
    div(div(class = "proyek-logo", tags$img(src = "img/logo-unair.png", class = "logo-unair", alt = "Logo Universitas Airlangga"),
            tags$img(src = "img/logo-ftmm.png", class = "logo-ftmm", alt = "Logo Fakultas Teknologi Maju dan Multidisiplin")),
        span(class = "proyek-label", "Judul penelitian"),
        h3("Analisis Faktor-Faktor yang Berkaitan dengan Angka Kematian Balita Lintas Negara Tahun 2023 Menggunakan Regresi Linear Berganda dan Regresi Polinomial")),
    div(class = "proyek-fakta",
        div(icon("book"), span(tags$b("Mata kuliah "), "Eksplorasi dan Visualisasi Data")),
        div(icon("calendar"), span(tags$b("Semester "), "Gasal 2026/2027")),
        div(icon("people-group"), span(tags$b("Kelas "), "SD-A1 · kelompok 10")),
        div(icon("building-columns"), span(tags$b("Fakultas "), "Teknologi Maju dan Multidisiplin (FTMM)")),
        div(icon("school"), span(tags$b("Program studi "), "S1 Teknologi Sains Data, Universitas Airlangga")))),
  div(class = "blok-judul", h3("Anggota kelompok 10"), span(sprintf("%d anggota", nrow(anggota)))),
  div(class = "tim-grid", kartu_anggota),
  div(class = "blok-judul", h3("Metodologi dan sumber"), span("Ringkas; rincian lengkap ada di laporan")),
  div(class = "grid-2",
    kartu(judul = "Metodologi singkat",
          div(class = "metode", lapply(seq_along(langkah_metode), function(i)
            div(class = "metode-item", span(class = "metode-no", i),
                div(tags$b(langkah_metode[[i]][1]), p(langkah_metode[[i]][2])))))),
    div(class = "kolom-tumpuk",
      kartu(judul = "Sumber data",
            p("World Bank, World Development Indicators (WDI), tahun 2023. Kode indikator ada di halaman Data."),
            tags$a(href = "https://databank.worldbank.org/source/world-development-indicators", target = "_blank",
                   rel = "noopener", class = "tautan", icon("arrow-up-right-from-square"), "Buka WDI DataBank"),
            div(class = "catatan-sdg", tags$img(src = "img/sdg/sdg-03.png", class = "sdg-mini", alt = "SDG 3"),
                p("Ikon SDG milik Perserikatan Bangsa-Bangsa (PBB), digunakan untuk tujuan informasi sesuai SDG Guidelines. Penggunaan ini tidak menyiratkan dukungan PBB."))),
      kartu(judul = "Teknologi",
            p(sprintf("R %s.%s, Shiny, bslib, plotly, reactable, car, lmtest, tseries. Font Open Sauce One (SIL OFL). Versi dasbor %s.",
                      R.version$major, R.version$minor, versi_app)),
            div(class = "tim-kaki",
                span(class = "pil-info", icon("code"), "R Shiny"),
                span(class = "pil-info", icon("chart-simple"), "plotly"),
                span(class = "pil-info", icon("table"), "reactable"))))
  )
)

# ---------- Halaman utuh ----------
fluidPage(
  theme = bs_theme(version = 5, bg = pal$cream, fg = pal$ink, primary = pal$rust, secondary = pal$muted,
                   base_font = huruf, heading_font = huruf, font_scale = 0.95,
                   "border-radius" = "12px", "input-border-color" = pal$line),
  lang = "id",
  title = "Dasbor Kematian Balita · kelompok 10",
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
        div(class = "merek", span(class = "merek-tanda", "3.2"), span(class = "merek-nama", HTML("SDG<b>Lens</b>"))),
        tags$nav(class = "navi", `aria-label` = "Navigasi halaman",
          nav_item("ringkasan", "Ringkasan", "house", TRUE),
          nav_item("data", "Data", "table"),
          nav_item("eksplorasi", "Eksplorasi", "chart-column"),
          nav_item("bentuk", "Bentuk Data", "flask"),
          nav_item("model", "Model", "square-root-variable"),
          nav_item("simulator", "Simulator", "sliders"),
          nav_item("perbandingan", "Banding", "scale-balanced"),
          nav_item("pengaruh", "Pengaruh", "crosshairs"),
          nav_item("tentang", "Tentang", "circle-info")),
        div(class = "tim", tags$img(src = "img/logo-unair.png", class = "tim-logo", alt = "Logo Universitas Airlangga"),
            span(class = "tim-nama", "kelompok 10"), span(class = "tim-kelas", "SD-A1 · Unair"))
      ),
      tags$main(class = "utama",
        div(class = "bilah-atas",
          span(class = "jejak", icon("chart-simple"), "Eksplorasi dan Visualisasi Data · Kematian balita lintas negara"),
          conditionalPanel("input.nav == 'data' || input.nav == 'eksplorasi'", class = "filter-global",
            selectizeInput("f_region", NULL, choices = sort(unique(dat$region_id)), multiple = TRUE, width = "230px",
                           options = list(placeholder = "Semua region", plugins = list("remove_button"))),
            selectizeInput("f_income", NULL, choices = lab_income, multiple = TRUE, width = "210px",
                           options = list(placeholder = "Semua pendapatan", plugins = list("remove_button"))),
            span(class = "chip-n", icon("earth-asia"), textOutput("n_aktif", inline = TRUE))),
          conditionalPanel("input.nav != 'data' && input.nav != 'eksplorasi'", class = "filter-global",
            logo_institusi)
        ),
        tabsetPanel(id = "halaman", type = "hidden",
                    hal_ringkasan, hal_data, hal_eksplorasi, hal_bentuk, hal_model,
                    hal_simulator, hal_perbandingan, hal_pengaruh, hal_tentang)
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
