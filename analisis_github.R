# ==============================================================================
# PROYEK AKHIR STATISTIKA - ANALISIS KEPUASAN PENGGUNA GITHUB (FT UNTIRTA)
# Sumber Data: Data_Numerik_GitHub_v2.csv (n = 53 Responden, Skala Likert 1-4)
# ==============================================================================


paket_wajib <- c("lmtest", "car")
paket_baru <- paket_wajib[!(paket_wajib %in% installed.packages()[, "Package"])]
if (length(paket_baru)) install.packages(paket_baru)

library(lmtest)
library(car)


df_raw <- read.csv("Data_Numerik_GitHub.csv", stringsAsFactors = FALSE)

# 3. Ambil variabel penelitian yang sudah terhitung di CSV
df <- data.frame(
  X1 = df_raw$X1_Kolaborasi, # Kolaborasi & Komunikasi (rata-rata A1-A2)
  X2 = df_raw$X2_Fitur,      # Fitur & Kegunaan (rata-rata B1-B4)
  X3 = df_raw$X3_Kemudahan,  # Kemudahan Penggunaan (C1)
  Y  = df_raw$Y_Kepuasan     # Kepuasan Pengguna (rata-rata C2-C4)
)

# 4. Statistik Deskriptif
cat("=== 1. STATISTIK DESKRIPTIF (SKALA 1-4) ===\n")
deskriptif <- data.frame(
  Variabel = c("X1_Kolaborasi", "X2_Fitur", "X3_Kemudahan", "Y_Kepuasan"),
  n        = sapply(df, length),
  Mean     = round(sapply(df, mean), 3),
  SD       = round(sapply(df, sd), 3),
  Median   = round(sapply(df, median), 3),
  Min      = sapply(df, min),
  Max      = sapply(df, max)
)
print(deskriptif, row.names = FALSE)

# 5. Uji Validitas (Korelasi Pearson Item-Total) & Reliabilitas (Cronbach's Alpha)
cronbach_alpha <- function(items) {
  k <- ncol(items)
  (k / (k - 1)) * (1 - sum(apply(items, 2, var)) / var(rowSums(items)))
}

items_all <- df_raw[, c("A1", "A2", "B1", "B2", "B3", "B4", "C1", "C2", "C3", "C4")]
total_skor <- df_raw$Total_Skor

cat("\n=== 2. UJI VALIDITAS (r_tabel n=53, alpha=0.05 = 0.271) ===\n")
validitas <- sapply(items_all, function(x) cor(x, total_skor))
print(round(validitas, 3))

cat("\n=== 3. UJI RELIABILITAS (CRONBACH'S ALPHA) ===\n")
cat("X1 (A1-A2)    :", round(cronbach_alpha(df_raw[, c("A1", "A2")]), 3), "\n")
cat("X2 (B1-B4)    :", round(cronbach_alpha(df_raw[, c("B1", "B2", "B3", "B4")]), 3), "\n")
cat("Y  (C2-C4)    :", round(cronbach_alpha(df_raw[, c("C2", "C3", "C4")]), 3), "\n")
cat("Total (A1-C4) :", round(cronbach_alpha(items_all), 3), "\n")

# 6. Estimasi Model Regresi Linear Berganda (OLS) & Tabel Koefisien + 95% CI
model <- lm(Y ~ X1 + X2 + X3, data = df)
cat("\n=== 4. HASIL REGRESI LINEAR BERGANDA (UJI t, UJI F, R^2) ===\n")
print(summary(model))

ci_95 <- confint(model)
tabel_regresi <- data.frame(
  Variabel    = c("Konstanta", "Kolaborasi & Komunikasi (X1)", "Fitur & Kegunaan (X2)", "Kemudahan Penggunaan (X3)"),
  B           = round(coef(model), 3),
  SE          = round(summary(model)$coefficients[, 2], 3),
  t           = round(summary(model)$coefficients[, 3], 3),
  p_value     = round(summary(model)$coefficients[, 4], 4),
  CI_95_Bawah = round(ci_95[, 1], 3),
  CI_95_Atas  = round(ci_95[, 2], 3)
)
cat("\n--- Tabel 1. Ringkasan Koefisien Regresi & 95% CI ---\n")
print(tabel_regresi, row.names = FALSE)

# 7. Uji Asumsi Klasik
cat("\n=== 5. UJI ASUMSI KLASIK ===\n")
cat("Multikolinearitas (VIF):\n")
print(round(vif(model), 3))

cat("\nLinearitas (Ramsey RESET):\n")
print(resettest(model, power = 2, type = "fitted"))

cat("\nNormalitas Residual (Shapiro-Wilk):\n")
print(shapiro.test(resid(model)))

cat("\nHomoskedastisitas (Breusch-Pagan):\n")
print(bptest(model))

cat("\nAutokorelasi (Breusch-Godfrey lag 1):\n")
print(bgtest(model, order = 1))

# 8. Evaluasi Prediksi (Pembagian Data Latih 80% / Data Uji 20%)
set.seed(42)
idx_train   <- sample(seq_len(nrow(df)), size = floor(0.8 * nrow(df)))
train_data  <- df[idx_train, ]
test_data   <- df[-idx_train, ]

model_train <- lm(Y ~ X1 + X2 + X3, data = train_data)
pred_test   <- predict(model_train, newdata = test_data)
rmse_test   <- sqrt(mean((test_data$Y - pred_test)^2))
rmse_full   <- sqrt(mean(resid(model)^2))

cat("\n=== 6. EVALUASI PREDIKSI (RMSE) ===\n")
cat("RMSE Keseluruhan (n = 53) :", round(rmse_full, 3), "\n")
cat("RMSE Data Uji    (n =", nrow(test_data), "):", round(rmse_test, 3), "\n")

# 9. Grafik 1: Nilai Aktual vs. Prediksi Model (300 dpi)
plot_aktual <- function() {
  par(mar = c(4.5, 4.5, 3, 1.5), bty = "l")
  y_pred <- fitted(model)
  y_act  <- df$Y
  batas  <- c(min(c(y_pred, y_act)) - 0.15, max(c(y_pred, y_act)) + 0.15)

  plot(
    y_pred, y_act,
    xlim = batas, ylim = batas,
    pch = 19, col = adjustcolor("#1f4e78", alpha.f = 0.75), cex = 1.2,
    xlab = "Prediksi model (skor 1-4)",
    ylab = "Aktual (skor 1-4)",
    main = "Gambar 1. Nilai aktual dan nilai prediksi model regresi berganda (n = 53)",
    cex.main = 0.92
  )
  abline(a = 0, b = 1, col = "#8b2635", lwd = 2.2)
}

plot_aktual()
png("Gambar_1_Aktual_vs_Prediksi.png", width = 1800, height = 1500, res = 300)
plot_aktual()
dev.off()

# 10. Grafik 2: Pengaruh Parsial Variabel X / Koefisien Regresi B & 95% CI (300 dpi)
plot_koefisien <- function() {
  par(mar = c(4.5, 13.5, 3, 1.5), bty = "l")
  urutan   <- c("X3", "X2", "X1")
  coef_sub <- coef(model)[urutan]
  ci_sub   <- confint(model)[urutan, ]
  batas_x  <- range(c(0, ci_sub)) + c(-0.05, 0.08)
  y_pos    <- 1:3
  label_y  <- c(
    "Kemudahan Penggunaan (X3)",
    "Fitur & Kegunaan (X2)",
    "Kolaborasi & Komunikasi (X1)"
  )

  plot(
    coef_sub, y_pos,
    xlim = batas_x, ylim = c(0.5, 3.5),
    yaxt = "n", pch = 19, col = "#1d4ed8", cex = 1.6,
    xlab = "Koefisien Regresi (B) & 95% CI",
    ylab = "",
    main = "Gambar 2. Pengaruh parsial variabel X terhadap kepuasan pengguna GitHub (n = 53)",
    cex.main = 0.90, font.lab = 2
  )
  abline(v = 0, lty = 2, col = "#666666", lwd = 1.5)
  arrows(
    x0 = ci_sub[, 1], y0 = y_pos,
    x1 = ci_sub[, 2], y1 = y_pos,
    angle = 90, code = 3, length = 0.07,
    col = "#1e40af", lwd = 2.2
  )
  points(coef_sub, y_pos, pch = 19, col = "#1d4ed8", cex = 1.6)
  axis(2, at = y_pos, labels = label_y, las = 1, cex.axis = 0.95)
}

plot_koefisien()
png("Gambar_2_Koefisien_Regresi.png", width = 2100, height = 1250, res = 300)
plot_koefisien()
dev.off()

cat("\nSelesai! Kedua grafik tersimpan sebagai 'Gambar_1_Aktual_vs_Prediksi.png' dan 'Gambar_2_Koefisien_Regresi.png'.\n")
