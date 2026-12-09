# =============================================================================
# Dasbor Kematian Balita Lintas Negara 2023 — Kelompok 10 (SD-A1, Unair)
# global.R: paket, data, model, dan semua hitungan yang dipakai bersama
# Semua angka dihitung ulang dari data bersih, sehingga sama dengan laporan Rmd.
# =============================================================================

paket <- c("shiny", "bslib", "plotly", "reactable", "readxl", "car", "lmtest", "tseries")
kurang <- paket[!vapply(paket, requireNamespace, logical(1), quietly = TRUE)]
if (length(kurang) > 0) {
  stop("Paket belum terpasang: ", paste(kurang, collapse = ", "),
       "\nJalankan sekali: install.packages(c(", paste0('"', kurang, '"', collapse = ", "), "))")
}
suppressPackageStartupMessages({
  library(shiny); library(bslib); library(plotly); library(reactable)
  library(readxl); library(car); library(lmtest); library(tseries)
})

alpha <- 0.05
versi_app <- "4.1"
# Halaman dasbor (id dipakai tombol data-goto, app.js, dan server.R)
halaman_id <- c("home", "data", "eksplorasi", "pemodelan", "simulator", "pengaruh", "tentang")
# urutan tampil model: model terbaik lebih dahulu (dipakai ui.R dan server.R)
urut_model <- c("B1", "A1", "RLB", "B0")

# -----------------------------------------------------------------------------
# 1. Tema: palet dari PPT (latar cokelat tua -> oranye karat, aksen peach)
# -----------------------------------------------------------------------------
pal <- list(
  ink = "#2A1A16", ink2 = "#4A3530", muted = "#7A6862", line = "#EFE3DD", grid = "#F3EAE5",
  cream = "#FBF4F0", surface = "#FFFFFF", rust = "#B8492A", rust_d = "#9A3412",
  peach = "#E49F91", peach_l = "#EBB8AE", neutral = "#CDBFB9",
  good = "#2F7D4F", warn = "#B7791F", bad = "#B42318"
)
# Warna kategorikal model (urutan tetap, lolos validasi CVD dan kontras)
warna_model <- c(B1 = "#9A3412", RLB = "#00879E", A1 = "#7B4F8A", B0 = "#5F7A2A")
# Kelompok pendapatan bersifat ordinal: satu hue, gelap = pendapatan rendah
lv_income  <- c("Low income", "Lower middle income", "Upper middle income", "High income")
lab_income <- c("Rendah", "Menengah bawah", "Menengah atas", "Tinggi")
warna_income <- setNames(c("#5E200C", "#A13E1F", "#CC6A45", "#E39A7E"), lab_income)
skala_div <- list(c(0, "#00879E"), c(0.5, "#EEE7E3"), c(1, "#9A3412"))   # korelasi -1..+1
skala_seq <- list(c(0, "#FBE3D8"), c(0.5, "#CC6A45"), c(1, "#4A1708"))   # besaran
huruf <- "'Open Sauce One', system-ui, -apple-system, 'Segoe UI', sans-serif"

# -----------------------------------------------------------------------------
# 2. Format angka gaya Indonesia
# -----------------------------------------------------------------------------
fmt <- function(x, d = 2) formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")
fmt_tanda <- function(x, d = 2) ifelse(x < 0, paste0("−", fmt(abs(x), d)), paste0("+", fmt(x, d)))
fmt_min <- function(x, d = 2) ifelse(x < 0, paste0("−", fmt(abs(x), d)), fmt(x, d))
fmt_p <- function(p) ifelse(is.na(p), "—",
                            ifelse(p < 1e-4, gsub(".", ",", formatC(p, format = "e", digits = 2), fixed = TRUE), fmt(p, 4)))
fmt_usd <- function(x) paste0("US$", fmt(x, 0))
# Nilai satu variabel dalam satuan aslinya (US$ untuk X1, persen untuk X2-X4)
fmt_nilai <- function(k, v) switch(k, X1 = fmt_usd(v), X2 = , X3 = , X4 = paste0(fmt(v, 1), "%"), fmt(v, 1))

# -----------------------------------------------------------------------------
# 3. Data
# -----------------------------------------------------------------------------
cari_data <- function() {
  kandidat <- c("data/data_2023_bersih.xlsx", "../data_2023_bersih.xlsx",
                "data/Data-2023-clean-kel10.xlsx", "../Data-2023-clean-kel10.xlsx")
  ada <- kandidat[file.exists(kandidat)]
  if (length(ada) == 0) stop("Berkas data tidak ditemukan. Letakkan data_2023_bersih.xlsx di folder data/.")
  ada[1]
}
vars <- c("X1", "X2", "X3", "X4", "X5", "Y")
dat <- as.data.frame(read_excel(cari_data()))
dat <- dat[, c("kode", "negara", "region", "income", vars)]
lab_region <- c("East Asia & Pacific" = "Asia Timur & Pasifik", "Europe & Central Asia" = "Eropa & Asia Tengah",
                "Latin America & Caribbean" = "Amerika Latin & Karibia",
                "Middle East & North Africa" = "Timur Tengah & Afrika Utara",
                "North America" = "Amerika Utara", "South Asia" = "Asia Selatan",
                "Sub-Saharan Africa" = "Afrika Sub-Sahara")
dat$region_id <- ifelse(dat$region %in% names(lab_region), lab_region[dat$region], dat$region)
dat$income_id <- factor(lab_income[match(dat$income, lv_income)], levels = lab_income)
dat$log_X1 <- log(dat$X1)
dat$log_X5 <- log(dat$X5)
dat$log_Y  <- log(dat$Y)
n_obs <- nrow(dat)

kamus <- data.frame(
  kode   = c("Y", "X1", "X2", "X3", "X4", "X5"),
  nama   = c("Angka kematian balita", "Belanja kesehatan per kapita", "Akses sanitasi dasar",
             "Akses air minum dasar", "Imunisasi campak", "Angka kelahiran remaja"),
  pendek = c("Kematian balita", "Belanja kesehatan", "Sanitasi dasar", "Air minum dasar",
             "Imunisasi campak", "Kelahiran remaja"),
  satuan = c("per 1.000 kelahiran hidup", "US$ PPP per orang", "% penduduk", "% penduduk",
             "% anak usia 12–23 bulan", "per 1.000 perempuan 15–19 th"),
  wdi    = c("SH.DYN.MORT", "SH.XPD.CHEX.PP.CD", "SH.STA.BASS.ZS", "SH.H2O.BASW.ZS", "SH.IMM.MEAS", "SP.ADO.TFRT"),
  arah   = c("Semakin rendah semakin baik; target SDG 3.2 adalah ≤ 25", rep("Makin tinggi, kematian balita diduga makin rendah", 4),
             "Makin tinggi, kematian balita diduga makin tinggi"),
  ikon   = c("child", "hand-holding-dollar", "toilet", "faucet-drip", "syringe", "person-pregnant"),
  peran  = c("Respons", rep("Prediktor", 5)),
  deskripsi = c(
    "Jumlah anak yang meninggal sebelum usia lima tahun per 1.000 kelahiran hidup. Merupakan variabel respons (Y) dalam penelitian ini.",
    "Belanja kesehatan berjalan (pemerintah dan swasta) per orang, disetarakan daya belinya antarnegara.",
    "Persentase penduduk yang memakai sedikitnya layanan sanitasi dasar: toilet layak yang tidak dipakai bersama rumah tangga lain.",
    "Persentase penduduk yang memakai sedikitnya layanan air minum dasar: sumber air layak yang dapat dijangkau dalam 30 menit.",
    "Persentase anak usia 12–23 bulan yang sudah menerima imunisasi campak. Juga cerminan jangkauan layanan imunisasi.",
    "Jumlah kelahiran per 1.000 perempuan usia 15–19 tahun. Cerminan kehamilan usia sangat muda."),
  stringsAsFactors = FALSE
)
kamus$median <- vapply(kamus$kode, function(k) median(dat[[k]]), numeric(1))
kamus$min    <- vapply(kamus$kode, function(k) min(dat[[k]]), numeric(1))
kamus$maks   <- vapply(kamus$kode, function(k) max(dat[[k]]), numeric(1))
kamus$q1     <- vapply(kamus$kode, function(k) unname(quantile(dat[[k]], 0.25)), numeric(1))
kamus$q3     <- vapply(kamus$kode, function(k) unname(quantile(dat[[k]], 0.75)), numeric(1))
kamus$neg_min <- vapply(kamus$kode, function(k) dat$negara[which.min(dat[[k]])], character(1))
kamus$neg_maks <- vapply(kamus$kode, function(k) dat$negara[which.max(dat[[k]])], character(1))
kamus$idn    <- vapply(kamus$kode, function(k) dat[[k]][dat$kode == "IDN"], numeric(1))
nama_var <- function(v) {
  base <- sub("^log_", "", v)
  nm <- kamus$pendek[match(base, kamus$kode)]
  ifelse(grepl("^log_", v), paste0("ln ", nm), nm)
}
label_var <- setNames(paste0(kamus$kode, " · ", kamus$pendek), kamus$kode)

# -----------------------------------------------------------------------------
# 4. Model: pemusatan dan empat model utama
# -----------------------------------------------------------------------------
kol_pusat <- c("X1", "log_X1", "X2", "X3", "X4", "log_X5")
pusatkan <- function(d, rata = NULL) {
  if (is.null(rata)) rata <- vapply(d[kol_pusat], mean, numeric(1))
  for (k in kol_pusat) d[[paste0(k, "_c")]] <- d[[k]] - rata[[k]]
  attr(d, "rata") <- rata
  d
}
dat <- pusatkan(dat)
rata <- attr(dat, "rata")

rumus <- list(
  B0  = log_Y ~ X1_c + X2_c + X3_c + X4_c + log_X5_c,
  RLB = log_Y ~ log_X1 + X2 + X3 + X4 + log_X5,
  A1  = log_Y ~ log_X1_c + I(log_X1_c^2) + X2_c + X3_c + X4_c + log_X5_c,
  B1  = log_Y ~ X1_c + I(X1_c^2) + X2_c + X3_c + X4_c + log_X5_c
)
kode_model <- names(rumus)
info_model <- data.frame(
  kode = kode_model,
  judul = c("RLB skala asli", "RLB log-log", "RLB + (ln X1)²", "B0 + X1²"),
  spesifikasi = c("ln Y ~ X1 + X2 + X3 + X4 + ln X5",
                  "ln Y ~ ln X1 + X2 + X3 + X4 + ln X5",
                  "RLB + (ln X1)²",
                  "B0 + X1²"),
  pasangan = c("Pasangan 2 · skala asli", "Pasangan 1 · skala log", "Pasangan 1 · skala log", "Pasangan 2 · skala asli"),
  peran = c("Pembanding B1", "Model utama Bagian I", "Polinomial skala log", "Polinomial skala asli"),
  stringsAsFactors = FALSE
)
rownames(info_model) <- kode_model

pasang <- function(f, d) lm(f, data = d)
model <- lapply(rumus, pasang, d = dat)

uji_asumsi <- function(m) {
  r  <- residuals(m)
  sw <- shapiro.test(r); jb <- jarque.bera.test(r); bp <- bptest(m)
  rs <- resettest(m, power = 2:3, type = "fitted"); v <- vif(m)
  list(SW_W = unname(sw$statistic), SW_p = sw$p.value, JB = unname(jb$statistic), JB_p = jb$p.value,
       BP = unname(bp$statistic), BP_p = bp$p.value, VIF = v, VIF_maks = max(v),
       RESET = unname(rs$statistic), RESET_p = rs$p.value)
}
asumsi <- lapply(model, uji_asumsi)

# Validasi silang 10-fold, diulang 20 kali (seed 1..20), skala ln Y
cv_lnY <- function(f, d = dat, k = 10, ulang = 20) {
  n <- nrow(d)
  mean(vapply(seq_len(ulang), function(u) {
    set.seed(u)
    lipat <- sample(rep(seq_len(k), length.out = n))
    e <- numeric(n)
    for (i in seq_len(k)) {
      m <- lm(f, data = d[lipat != i, ])
      e[lipat == i] <- d$log_Y[lipat == i] - predict(m, newdata = d[lipat == i, ])
    }
    sqrt(mean(e^2))
  }, numeric(1)))
}

pengaruh <- function(m, d = dat) {
  data.frame(kode = d$kode, negara = d$negara, leverage = hatvalues(m), stud = rstudent(m),
             cook = cooks.distance(m), dffits = dffits(m), stringsAsFactors = FALSE)
}
diag_model <- lapply(model, pengaruh)

ringkas_model <- function(kode) {
  m <- model[[kode]]; s <- summary(m); a <- asumsi[[kode]]; cd <- diag_model[[kode]]
  data.frame(
    kode = kode, k = length(coef(m)), SSE = sum(resid(m)^2), RSE = s$sigma,
    R2 = s$r.squared, R2_adj = s$adj.r.squared, F = unname(s$fstatistic[1]),
    F_p = pf(s$fstatistic[1], s$fstatistic[2], s$fstatistic[3], lower.tail = FALSE),
    AIC = AIC(m), BIC = BIC(m), CV = cv_lnY(rumus[[kode]]),
    SW_p = a$SW_p, BP_p = a$BP_p, RESET_p = a$RESET_p, VIF_maks = a$VIF_maks,
    Cook_maks = max(cd$cook), Cook_negara = cd$kode[which.max(cd$cook)],
    stringsAsFactors = FALSE
  )
}
banding <- do.call(rbind, lapply(kode_model, ringkas_model))
rownames(banding) <- banding$kode

# Uji F parsial di dalam pasangan
uji_f <- function(kecil, besar, ket) {
  a <- anova(model[[kecil]], model[[besar]])
  data.frame(Langkah = ket, dSSE = a$`Sum of Sq`[2], df = a$Df[2], F = a$F[2], p = a$`Pr(>F)`[2],
             stringsAsFactors = FALSE)
}
tab_uji_f <- rbind(
  uji_f("RLB", "A1", "RLB → A1 · tambah (ln X1)²"),
  uji_f("B0", "B1", "B0 → B1 · tambah X1²")
)

# Kandidat yang diuji lalu ditolak (kuadrat ln X5, orde 3, dan interaksi), dibandingkan dengan induknya
kandidat <- list(
  list(nama = "A1 + (ln X5)²", induk = "A1",
       f = log_Y ~ log_X1_c + I(log_X1_c^2) + X2_c + X3_c + X4_c + log_X5_c + I(log_X5_c^2)),
  list(nama = "A3: A1 + (ln X1)³", induk = "A1",
       f = log_Y ~ log_X1_c + I(log_X1_c^2) + I(log_X1_c^3) + X2_c + X3_c + X4_c + log_X5_c),
  list(nama = "A1 + ln X1·ln X5", induk = "A1",
       f = log_Y ~ log_X1_c + I(log_X1_c^2) + X2_c + X3_c + X4_c + log_X5_c + I(log_X1_c * log_X5_c)),
  list(nama = "A1 + ln X1·X2", induk = "A1",
       f = log_Y ~ log_X1_c + I(log_X1_c^2) + X2_c + X3_c + X4_c + log_X5_c + I(log_X1_c * X2_c)),
  list(nama = "B1 + (ln X5)²", induk = "B1",
       f = log_Y ~ X1_c + I(X1_c^2) + X2_c + X3_c + X4_c + log_X5_c + I(log_X5_c^2)),
  list(nama = "B2: B1 + X1³", induk = "B1",
       f = log_Y ~ X1_c + I(X1_c^2) + I(X1_c^3) + X2_c + X3_c + X4_c + log_X5_c)
)
# B2 signifikan, tetapi bergantung pada AS: p suku kubik bila AS dikeluarkan
p_kubik_tanpa_usa <- coef(summary(lm(kandidat[[6]]$f, data = dat[dat$kode != "USA", ])))["I(X1_c^3)", 4]
kandidat[[6]]$alasan <- sprintf("signifikan, tetapi VIF > 10 dan p kubik %s tanpa AS", fmt(p_kubik_tanpa_usa, 2))
tab_kandidat <- do.call(rbind, lapply(kandidat, function(k) {
  m <- lm(k$f, data = dat); a <- anova(model[[k$induk]], m); v <- max(vif(m))
  alasan <- if (!is.null(k$alasan)) k$alasan else {
    x <- if (a$`Pr(>F)`[2] >= alpha) "p \u2265 0,05" else "signifikan marginal"
    if (v > 10) paste0(x, " \u00b7 VIF > 10") else x
  }
  data.frame(Kandidat = k$nama, Induk = k$induk, F = a$F[2], p = a$`Pr(>F)`[2], VIF_maks = v,
             Keputusan = alasan, stringsAsFactors = FALSE)
}))

# Titik balik
bB1 <- coef(model$B1); bA1 <- coef(model$A1)
titik_balik_B1 <- unname(rata[["X1"]] - bB1["X1_c"] / (2 * bB1["I(X1_c^2)"]))
titik_A1_X1 <- unname(exp(rata[["log_X1"]] - bA1["log_X1_c"] / (2 * bA1["I(log_X1_c^2)"])))   # maksimum ln Y, di luar data
n_atas_B1 <- sum(dat$X1 > titik_balik_B1)

# Elastisitas lokal: persen perubahan Y untuk kenaikan X1 sebesar 1%
elastisitas <- function(kode, x1, b = coef(model[[kode]]), r = rata) {
  e <- switch(kode,
              RLB = rep(b[["log_X1"]], length(x1)),
              A1 = b[["log_X1_c"]] + 2 * b[["I(log_X1_c^2)"]] * (log(x1) - r[["log_X1"]]),
              B0 = b[["X1_c"]] * x1,
              B1 = (b[["X1_c"]] + 2 * b[["I(X1_c^2)"]] * (x1 - r[["X1"]])) * x1)
  100 * (1.01^e - 1)
}

# Prediksi untuk profil baru (newdata dipusatkan dengan rata-rata 176 negara)
siapkan_profil <- function(X1, X2, X3, X4, X5) {
  nd <- data.frame(X1 = X1, log_X1 = log(X1), X2 = X2, X3 = X3, X4 = X4, X5 = X5, log_X5 = log(X5))
  pusatkan(nd, rata)
}
prediksi <- function(kode, nd, level = 0.95) {
  m <- model[[kode]]
  ci <- predict(m, nd, interval = "confidence", level = level, se.fit = TRUE)
  pi <- predict(m, nd, interval = "prediction", level = level)
  data.frame(fit = ci$fit[, "fit"], ci_lo = ci$fit[, "lwr"], ci_hi = ci$fit[, "upr"],
             pi_lo = pi[, "lwr"], pi_hi = pi[, "upr"], lev = (ci$se.fit / summary(m)$sigma)^2)
}

# -----------------------------------------------------------------------------
# 5. Pemilihan bentuk data (M1-M4)
# -----------------------------------------------------------------------------
rumus_bentuk <- list(
  M1 = Y ~ X1 + X2 + X3 + X4 + log_X5,
  M2 = Y ~ log_X1 + X2 + X3 + X4 + log_X5,
  M3 = log_Y ~ X1 + X2 + X3 + X4 + log_X5,
  M4 = log_Y ~ log_X1 + X2 + X3 + X4 + log_X5
)
info_bentuk <- data.frame(
  kode = names(rumus_bentuk),
  respons = c("Y", "Y", "ln Y", "ln Y"),
  x1 = c("X1", "ln X1", "X1", "ln X1"),
  catatan = c("Semua skala asli", "Hanya X1 di-log", "Hanya Y di-log (= B0)", "Y dan X1 di-log (= RLB)"),
  stringsAsFactors = FALSE
)
respons_log <- c(M1 = FALSE, M2 = FALSE, M3 = TRUE, M4 = TRUE)
model_bentuk <- lapply(rumus_bentuk, pasang, d = dat)

cv_Y <- function(f, log_resp, d = dat, k = 10, ulang = 20) {
  n <- nrow(d)
  rowMeans(vapply(seq_len(ulang), function(u) {
    set.seed(u)
    lipat <- sample(rep(seq_len(k), length.out = n))
    pred <- numeric(n)
    for (i in seq_len(k)) {
      m <- lm(f, data = d[lipat != i, ])
      p <- predict(m, newdata = d[lipat == i, ])
      pred[lipat == i] <- if (log_resp) exp(p) else p
    }
    c(RMSE = sqrt(mean((d$Y - pred)^2)), MedAPE = 100 * median(abs(d$Y - pred) / d$Y))
  }, numeric(2)))
}
jacobian <- 2 * sum(log(dat$Y))
tab_bentuk <- do.call(rbind, lapply(names(rumus_bentuk), function(kd) {
  m <- model_bentuk[[kd]]; cd <- cooks.distance(m); cv <- cv_Y(rumus_bentuk[[kd]], respons_log[[kd]])
  adj <- if (respons_log[[kd]]) jacobian else 0
  data.frame(kode = kd, AIC = AIC(m) + adj, BIC = BIC(m) + adj,
             CV_RMSE = cv[["RMSE"]], CV_MedAPE = cv[["MedAPE"]],
             SW_p = shapiro.test(residuals(m))$p.value, BP_p = bptest(m)$p.value,
             RESET_p = resettest(m, power = 2:3, type = "fitted")$p.value,
             VIF_maks = max(vif(m)), Cook_maks = max(cd), Cook_negara = dat$kode[which.max(cd)],
             stringsAsFactors = FALSE)
}))
rownames(tab_bentuk) <- tab_bentuk$kode

skew <- function(x) mean((x - mean(x))^3) / sd(x)^3
tab_skew <- data.frame(var = vars, asli = vapply(dat[vars], skew, 1), log = vapply(log(dat[vars]), skew, 1))

bc <- MASS::boxcox(Y ~ log_X1 + X2 + X3 + X4 + log_X5, data = dat, lambda = seq(-1, 1, by = 0.01), plotit = FALSE)
bc_df <- data.frame(lambda = bc$x, ll = bc$y)
lambda_hat <- bc$x[which.max(bc$y)]
batas_bc <- max(bc$y) - qchisq(1 - alpha, 1) / 2
ci_lambda <- range(bc$x[bc$y >= batas_bc])

# -----------------------------------------------------------------------------
# 5b. Langkah A (bentuk X5), C (transformasi per variabel), D (delapan kombinasi)
#     Sama dengan Bab 4.2, 4.4, dan 4.5 pada laporan Rmd.
# -----------------------------------------------------------------------------
ukuran_bentuk <- function(f, kode, label) {
  m <- lm(f, data = dat)
  data.frame(Kode = kode, Spesifikasi = label, k = length(coef(m)),
             Adj_R2 = summary(m)$adj.r.squared, AIC = AIC(m), BIC = BIC(m), CV_RMSE = cv_lnY(f),
             SW_p = shapiro.test(resid(m))$p.value, BP_p = bptest(m)$p.value,
             RESET_p = resettest(m, power = 2:3, type = "fitted")$p.value,
             VIF_maks = max(vif(m)), N_Cook = sum(cooks.distance(m) > 4 / nobs(m)), stringsAsFactors = FALSE)
}
bentuk_x5 <- list(
  "X5 skala asli" = log_Y ~ log_X1 + X2 + X3 + X4 + X5,
  "Akar kuadrat X5" = log_Y ~ log_X1 + X2 + X3 + X4 + I(sqrt(X5)),
  "ln X5" = log_Y ~ log_X1 + X2 + X3 + X4 + log_X5)
tab_x5 <- do.call(rbind, Map(function(f, nm) ukuran_bentuk(f, "", nm), bentuk_x5, names(bentuk_x5)))
tab_x5$Kode <- NULL; rownames(tab_x5) <- NULL

tf_term <- function(v, t) switch(t, mentah = v, akar = sprintf("sqrt(%s)", v), ln = sprintf("log(%s)", v), reflog = sprintf("log(101 - %s)", v))
bentuk_dasar <- c(X1 = "ln", X2 = "mentah", X3 = "mentah", X4 = "mentah", X5 = "mentah")   # RLB awal
aic_bentuk <- function(b) AIC(lm(reformulate(mapply(tf_term, names(b), b), response = "log_Y"), data = dat))
aic_dasar <- aic_bentuk(bentuk_dasar)
boleh <- list(X1 = c("mentah", "akar", "ln"), X2 = c("mentah", "akar", "ln", "reflog"), X3 = c("mentah", "akar", "ln", "reflog"),
              X4 = c("mentah", "akar", "ln", "reflog"), X5 = c("mentah", "akar", "ln"))
tab_swap <- sapply(names(boleh), function(v) sapply(c("mentah", "akar", "ln", "reflog"), function(t) {
  if (!t %in% boleh[[v]]) return(NA_real_)
  b <- bentuk_dasar; b[v] <- t; aic_bentuk(b) - aic_dasar }))
rownames(tab_swap) <- c("Skala asli", "Akar kuadrat", "ln", "ln(101 − X)")

f_kombinasi <- function(x1, x3, poli, x5 = "log_X5") {
  t1 <- if (x1 == "ln") "log_X1" else "X1"
  t3 <- if (x3 == "reflog") "log(101 - X3)" else "X3"
  m1 <- mean(dat[[t1]])
  reformulate(c(sprintf("I(%s - %.10f)", t1, m1), if (poli) sprintf("I((%s - %.10f)^2)", t1, m1), "X2", t3, "X4", x5), response = "log_Y")
}
grid8 <- expand.grid(X1 = c("ln", "mentah"), X3 = c("mentah", "reflog"), poli = c(FALSE, TRUE), stringsAsFactors = FALSE)
grid8$Kode <- sprintf("G%d", seq_len(nrow(grid8)))
grid8$Pasangan <- ifelse(grid8$X1 == "ln", "A", "B")
grid8$Spesifikasi <- with(grid8, sprintf("%s%s%s", ifelse(X1 == "ln", "ln X1", "X1"), ifelse(poli, " + X1²", ""),
                                         ifelse(X3 == "reflog", "; X3 → ln(101 − X3)", "")))
f8 <- Map(function(a, b, c) f_kombinasi(a, b, c), grid8$X1, grid8$X3, grid8$poli)
names(f8) <- grid8$Kode
tab8 <- do.call(rbind, lapply(seq_len(nrow(grid8)), function(i) ukuran_bentuk(f8[[i]], grid8$Kode[i], grid8$Spesifikasi[i])))
tab8$Pasangan <- grid8$Pasangan
tab8$p_F_kuadrat <- NA_real_
for (i in which(grid8$poli)) {
  j <- which(grid8$X1 == grid8$X1[i] & grid8$X3 == grid8$X3[i] & !grid8$poli)
  tab8$p_F_kuadrat[i] <- anova(lm(f8[[j]], dat), lm(f8[[i]], dat))$`Pr(>F)`[2]
}
tab_lama <- rbind(ukuran_bentuk(f_kombinasi("ln", "mentah", FALSE, x5 = "X5"), "R0", "RLB awal (ln X1; X5 skala asli)"),
                  ukuran_bentuk(f_kombinasi("mentah", "mentah", TRUE, x5 = "X5"), "B1-awal", "B1 awal (X1 + X1²; X5 skala asli)"))
tab_lama$Pasangan <- c("A", "B"); tab_lama$p_F_kuadrat <- NA_real_
tab_kombinasi <- rbind(tab8, tab_lama)
tab_kombinasi$dAIC <- tab_kombinasi$AIC - min(tab8$AIC)
tab_kombinasi <- tab_kombinasi[order(match(tab_kombinasi$Kode, c(tab8$Kode[order(tab8$AIC)], "R0", "B1-awal"))), ]
rownames(tab_kombinasi) <- NULL

# CV jujur: di tiap lipatan latih, satu dari delapan model dipilih lewat AIC lalu dipakai memprediksi lipatan uji
cv_jujur <- function(daftar_f, k = 10, ulang = 20) {
  n <- nrow(dat)
  hasil <- lapply(seq_len(ulang), function(u) {
    set.seed(u); lipat <- sample(rep(seq_len(k), length.out = n)); e <- numeric(n); pilih <- character(k)
    for (i in seq_len(k)) {
      tr <- dat[lipat != i, ]; te <- dat[lipat == i, ]
      ms <- lapply(daftar_f, lm, data = tr); j <- which.min(sapply(ms, AIC)); pilih[i] <- names(daftar_f)[j]
      e[lipat == i] <- te$log_Y - predict(ms[[j]], newdata = te)
    }
    list(rmse = sqrt(mean(e^2)), pilih = pilih)
  })
  list(rmse = mean(sapply(hasil, `[[`, "rmse")),
       pilih = table(factor(unlist(lapply(hasil, `[[`, "pilih")), levels = names(daftar_f))))
}
cvj <- cv_jujur(f8)

# -----------------------------------------------------------------------------
# 6. Angka ringkas untuk halaman Home (model utama B1)
# -----------------------------------------------------------------------------
b_rlb <- coef(model$RLB)
# Kontribusi tiap faktor di B1: penurunan R² bila suku faktor itu dikeluarkan dari model
suku_faktor <- list(X1 = c("X1_c", "I(X1_c^2)"), X2 = "X2_c", X3 = "X3_c", X4 = "X4_c", X5 = "log_X5_c")
turun_R2_B1 <- sapply(suku_faktor, function(s)
  summary(model$B1)$r.squared - summary(pasang(reformulate(setdiff(attr(terms(model$B1), "term.labels"), s), "log_Y"), dat))$r.squared)
# Efek X1 dari kuartil bawah ke kuartil atas, faktor lain tetap
kuartil_X1 <- unname(quantile(dat$X1, c(.25, .75)))
efek_X1_kuartil <- 100 * (exp(bB1[["X1_c"]] * diff(kuartil_X1) +
                              bB1[["I(X1_c^2)"]] * diff((kuartil_X1 - rata[["X1"]])^2)) - 1)

ringkas <- list(
  n = n_obs,
  elastisitas_RLB = 100 * (1.01^b_rlb[["log_X1"]] - 1),
  efek_X5_ganda = 100 * (2^bB1[["log_X5_c"]] - 1),      # angka kelahiran remaja dua kali lipat
  efek_X2_10 = 100 * (exp(10 * bB1[["X2_c"]]) - 1),      # sanitasi naik 10 poin persen
  R2_RLB = banding["RLB", "R2"], R2_B1 = banding["B1", "R2"],
  terbaik = banding$kode[which.min(banding$AIC)]
)
koef_B1 <- coef(summary(model$B1))
sig_B1 <- function(suku) koef_B1[suku, 4] < alpha

# Alur data mentah (Bab 1.4 laporan; data mentah tidak disertakan di dasbor)
alur_data <- c(metadata = 217, wilayah = 22, kecil = 8, lain = 11)
stopifnot(alur_data[["metadata"]] - sum(alur_data[-1]) == n_obs)

# Peta Home: skala log untuk variabel yang miring ke kanan, tick dalam satuan asli
peta_log  <- c(Y = TRUE, X1 = TRUE, X2 = FALSE, X3 = FALSE, X4 = FALSE, X5 = TRUE)
peta_tick <- list(Y = c(2, 5, 10, 25, 50, 100), X1 = c(50, 100, 300, 1000, 3000, 10000), X5 = c(1, 5, 10, 25, 50, 100, 150))
# Persentil: bagian dari 176 negara yang nilainya sama atau lebih rendah
persentil <- function(v, x) mean(dat[[v]] <= x)
# Ambang SDG 3.2: 25 kematian balita per 1.000 kelahiran hidup
ambang_sdg <- 25
n_sdg <- sum(dat$Y <= ambang_sdg)
y_median <- median(dat$Y)
idn <- dat[dat$kode == "IDN", ]
ssa <- dat[dat$region == "Sub-Saharan Africa", ]

# Median Y per kelompok pendapatan (grafik kapsul)
median_income <- tapply(dat$Y, dat$income_id, median)
n_income <- table(dat$income_id)
rasio_income <- median_income[[1]] / median_income[[length(median_income)]]

# Kurva B1 untuk grafik temuan di Home (sama dengan infografis/grafik_kurva_belanja.html):
# 120 titik X1 berjarak log dari minimum ke maksimum; faktor lain ditahan pada rata-rata 176 negara
# (X2, X3, X4 rata-rata biasa; X5 rata-rata geometrik karena masuk model sebagai ln X5)
x1_kurva <- exp(seq(log(min(dat$X1)), log(max(dat$X1)), length.out = 120))
y_kurva_B1 <- unname(exp(predict(model$B1, newdata = siapkan_profil(x1_kurva, rata[["X2"]], rata[["X3"]], rata[["X4"]], exp(rata[["log_X5"]])))))

# Foto opsional di www/img/foto/ (lihat README.txt di folder itu); kredit dibaca dari kredit.csv
kredit_foto <- if (file.exists("www/img/foto/kredit.csv")) {
  k <- read.csv("www/img/foto/kredit.csv", stringsAsFactors = FALSE, encoding = "UTF-8"); setNames(k$kredit, k$berkas)
} else character(0)

# -----------------------------------------------------------------------------
# 7. Gaya grafik plotly dan tabel reactable
# -----------------------------------------------------------------------------
ikon_tile <- function(ikon, kelas = "") span(class = paste("ikon-tile", kelas), icon(ikon))

sumbu <- function(judul = NULL, ...) {
  modifyList(list(title = list(text = judul, font = list(size = 12, color = pal$muted)),
                  gridcolor = pal$grid, zeroline = FALSE, linecolor = "#E8DAD3", showline = FALSE,
                  exponentformat = "none", separatethousands = TRUE,
                  tickfont = list(size = 11, color = pal$muted), automargin = TRUE), list(...))
}
gaya <- function(p, x = sumbu(), y = sumbu(), legenda = TRUE, ...) {
  p |>
    layout(font = list(family = huruf, color = pal$ink, size = 12),
           paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)", separators = ",.",
           margin = list(l = 8, r = 12, t = 12, b = 8), xaxis = x, yaxis = y, showlegend = legenda,
           legend = list(orientation = "h", x = 0, y = 1.02, yanchor = "bottom",
                         font = list(size = 11, color = pal$ink), bgcolor = "rgba(0,0,0,0)"),
           hoverlabel = list(bgcolor = pal$ink, bordercolor = pal$ink,
                             font = list(family = huruf, color = "#FFFFFF", size = 12)),
           ...) |>
    config(displaylogo = FALSE, displayModeBar = "hover", locale = "id",
           modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d", "toggleSpikelines",
                                      "hoverCompareCartesian", "hoverClosestCartesian", "zoomIn2d", "zoomOut2d"),
           toImageButtonOptions = list(format = "png", scale = 2))
}

options(reactable.theme = reactableTheme(
  color = pal$ink, backgroundColor = "transparent", borderColor = pal$grid,
  highlightColor = "#FDF1EC", cellPadding = "10px 12px",
  style = list(fontFamily = huruf, fontSize = "13px", fontVariantNumeric = "tabular-nums"),
  headerStyle = list(fontWeight = 700, color = pal$muted, fontSize = "11px", textTransform = "uppercase",
                     letterSpacing = "0.05em", borderBottom = "1px solid #EADBD4"),
  searchInputStyle = list(borderRadius = "12px", borderColor = pal$line, padding = "8px 12px", width = "260px"),
  paginationStyle = list(color = pal$muted, fontSize = "12px"),
  pageButtonHoverStyle = list(backgroundColor = "#FDF1EC"),
  pageButtonActiveStyle = list(backgroundColor = "#FBE3D8", color = pal$rust_d)
))
bahasa_tabel <- reactableLang(
  searchPlaceholder = "Cari negara atau kode…", noData = "Tidak ada negara yang cocok dengan filter",
  pageInfo = "{rowStart}–{rowEnd} dari {rows} baris", pagePrevious = "‹ Sebelumnya", pageNext = "Berikutnya ›",
  pagePreviousLabel = "Halaman sebelumnya", pageNextLabel = "Halaman berikutnya"
)
