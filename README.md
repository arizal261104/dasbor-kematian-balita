# PediaScope: Dasbor Kematian Balita Lintas Negara 2023

Dasbor R Shiny untuk Final Project Eksplorasi dan Visualisasi Data, Kelompok 10 (SD-A1, Universitas Airlangga). Data yang dipakai: World Bank WDI 2023, 176 negara.

## Menjalankan

1. Pasang paket sekali saja:

   ```r
   install.packages(c("shiny", "bslib", "plotly", "reactable", "readxl", "car", "lmtest", "tseries", "MASS"))
   ```

2. Buka `global.R`, `ui.R`, atau `server.R` di RStudio, lalu klik **Run App**. Cara lain dari konsol:

   ```r
   shiny::runApp("path/ke/dashboard_kel11")
   ```

Saat dibuka, aplikasi menghitung ulang semua model sekitar 5 detik, sehingga angkanya sama dengan laporan Rmd. Semua font, peta dunia, dan pustaka grafik sudah ada di folder aplikasi, jadi aplikasi bisa dijalankan tanpa internet.

## Isi folder

| Berkas | Isi |
|---|---|
| `app.R` | Berkas utama untuk publikasi; memanggil `global.R`, `ui.R`, dan `server.R` |
| `global.R` | Paket, data, empat model (B0, RLB, A1, B1) dengan ln X5, uji asumsi, validasi silang, uji F parsial, angka ringkas Home, palet warna |
| `ui.R` | Tata letak tujuh halaman |
| `server.R` | Grafik, tabel, simulator, dan uji sensitivitas |
| `www/css/tema.css` | Tema: palet dari PPT, latar gradien lembut dengan kisi tipis, sidebar melayang, judul bersorot pil, font Open Sauce One, token gerak 100/150/200/300 ms |
| `www/js/app.js` | Navigasi sidebar, bagian terlipat, panel panduan |
| `www/fonts/` | Open Sauce One (SIL Open Font License) |
| `www/img/` | Logo Universitas Airlangga dan FTMM, 17 ikon SDG resmi PBB (`img/sdg/`, lihat `SUMBER.txt`), dan slot foto opsional (`img/foto/`, lihat `README.txt`) |
| `www/topojson/` | Peta dunia untuk peta di halaman Home (Natural Earth, lewat sane-topojson) |
| `data/data_2023_bersih.xlsx` | Data bersih 176 negara (keluaran pra-pemrosesan) |

## Halaman

1. **Home** (bahasa sederhana): judul penelitian, foto dan ringkasan topik, konteks kematian balita (apa yang diukur, penyebab utama, alasan perbedaan antarnegara), SDGs dan Target 3.2 dengan ikon SDG resmi, peta dunia interaktif (klik negara untuk melihat profilnya; Indonesia terpilih sejak awal), lima faktor yang diteliti, temuan utama dalam tiga grafik (faktor paling berpengaruh, kesenjangan antarkelompok pendapatan, dan kurva belanja kesehatan model B1), serta keterbatasan penelitian.
2. **Data**: kamus variabel berupa enam kartu (arti, sebaran 176 negara dengan posisi Indonesia, median, nilai terendah/tertinggi, satuan, arah yang diharapkan, kode WDI), alur 217 menjadi 176 negara beserta rinciannya, tabel data, unduh CSV.
3. **Eksplorasi**: histogram (skala asli/log), boxplot per kelompok pendapatan atau region, statistik deskriptif, capaian Target SDG 3.2 per region, diagram pencar dengan Y, dan korelasi Pearson/Spearman.
4. **Pemodelan**: alur pemilihan model dalam empat langkah, hasil estimasi (interpretasi nilai statistik, persamaan, uji t, koefisien), empat uji asumsi klasik dengan grafik residual (terlipat), dan tabel perbandingan empat model.
5. **Simulasi**: penggeser prediktor atau isian dari negara, kurva prediksi dengan CI/PI, elastisitas lokal, peringatan titik balik B1.
6. **Sensitivitas**: Cook's D dan leverage. Negara bisa dikeluarkan dengan klik atau lewat skenario cepat, lalu model diestimasi ulang langsung.
7. **Tentang**: identitas proyek, empat anggota Kelompok 10 beserta NIM, metodologi, kesimpulan, sumber data, teknologi.

Filter region dan pendapatan di kanan atas hanya berlaku di halaman Data dan Eksplorasi. Model selalu diestimasi pada 176 negara.

## Mengubah

- **Anggota kelompok:** ubah data frame `anggota` di `ui.R` (bagian Tentang). Peran atau nama dosen belum dicantumkan; tambahkan kolom dan kartunya bila diperlukan.
- **Data hasil Rmd:** letakkan `data_2023_bersih.xlsx` di folder `data/`. Kolom yang dibaca adalah `kode`, `negara`, `region`, `income`, dan `X1`–`X5`, `Y`.
- **Foto:** letakkan berkas di `www/img/foto/` sesuai nama di `README.txt` folder itu; bila berkas tidak ada, panel ikon ditampilkan sebagai pengganti.
- **Warna:** ubah `pal`, `warna_model`, dan `warna_income` di `global.R` serta variabel `:root` di `tema.css`.

## Ikon SDG

Ikon SDG milik Perserikatan Bangsa-Bangsa dan dipakai untuk tujuan informasi (non-komersial), yang menurut SDG Guidelines tidak memerlukan izin. Ikon tidak dipotong, diberi bayangan, atau diberi sudut membulat. Di strip 17 tujuan pada Home, tujuan yang tidak dibahas ditampilkan hitam putih agar Tujuan 3 dan 6 menonjol. Penggunaan ini tidak menyiratkan dukungan PBB.

## Publikasi ke internet (GitHub + Posit Connect Cloud)

Vercel tidak dapat menjalankan R Shiny, jadi dasbor dipublikasikan lewat Posit Connect Cloud (gratis untuk repositori GitHub publik).

1. Di RStudio, jalankan sekali dari folder aplikasi:

   ```r
   install.packages("rsconnect")
   setwd("path/ke/dashboard_kel11")
   rsconnect::writeManifest(appPrimaryDoc = "app.R")
   ```

   Perintah ini membuat `manifest.json` berisi daftar paket dan versinya. Jalankan ulang setiap kali menambah paket baru.

2. Unggah seluruh isi folder (termasuk `manifest.json`, `data/`, dan `www/`) ke repositori GitHub **publik**.
3. Masuk ke https://connect.posit.cloud dengan akun GitHub, klik **Publish**, pilih **Shiny**, pilih repositori dan branch `main`, lalu pilih `app.R` sebagai **Primary file**.
4. Klik **Publish**. Aplikasi tersedia di alamat `https://<id>.share.connect.posit.cloud`.

Setiap `git push` berikutnya memperbarui aplikasi secara otomatis bila opsi **Automatically publish on push** aktif.
