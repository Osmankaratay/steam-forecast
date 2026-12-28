# ==============================================================================
# STEAM AYLIK YAYINLANAN OYUN SAYISI - ZAMAN SERİSİ ANALİZİ VE GRAFİK EXPORT
# ==============================================================================
# Bu betik, Steam Spy kaynaklı aylık oyun yayınlama verilerini (132 gözlem,
# Ocak 2015 – Aralık 2025) analiz eder, tüm yöntemleri uygular, 34 adet 300 DPI
# grafik dosyasını Grafikler_Odev/ klasörüne kaydeder ve sayısal özetleri
# analiz_sonuclari.json dosyasına aktarır.
# ==============================================================================

suppressPackageStartupMessages({
  library(haven)
  library(ggplot2)
  library(scales)
  library(fpp2)
  library(forecast)
  library(portes)
  library(DescTools)
  library(lmtest)
  library(patchwork)
  library(jsonlite)
})

# Çalışma dizini ve çıktı klasörü ayarları
base_dir <- "."

out_dir  <- file.path(base_dir, "Grafikler_Odev")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

# ==============================================================================
# 1. YARDIMCI FONKSİYONLAR
# ==============================================================================

akademik_tema <- function() {
  theme_minimal(base_size = 11) +
    theme(
      plot.title       = element_text(face = "bold", size = 12.5, color = "#17202a"),
      plot.subtitle    = element_text(size = 9.5, color = "#566573", margin = margin(b = 8)),
      axis.title       = element_text(size = 10, color = "#2c3e50", face = "bold"),
      axis.text        = element_text(size = 9, color = "#34495e"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "#eaecee", linewidth = 0.4),
      legend.position  = "top",
      legend.text      = element_text(size = 9.5),
      plot.background  = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA)
    )
}

kaydet_png <- function(plot_obj, dosya_adi, genislik = 9.2, yukseklik = 4.6) {
  hedef <- file.path(out_dir, dosya_adi)
  grDevices::png(
    filename = hedef,
    width    = genislik,
    height   = yukseklik,
    units    = "in",
    res      = 300,
    type     = "cairo",
    bg       = "white"
  )
  print(plot_obj)
  grDevices::dev.off()
}

# Gerçek seri ile tahmin serisi uyum grafiği
uyum_grafigi_ciz <- function(tarih, gercek, tahmin, baslik, altbaslik = "Gerçek ve Tahmin Serisi Uyumu (132 Gözlem)") {
  df <- data.frame(
    Tarih  = tarih,
    Gercek = as.numeric(gercek),
    Tahmin = as.numeric(tahmin)
  )
  ggplot(df, aes(x = Tarih)) +
    geom_line(aes(y = Gercek, color = "Gerçek Seri"), linewidth = 0.85) +
    geom_line(aes(y = Tahmin, color = "Tahmin Serisi"), linewidth = 0.85, linetype = "dashed") +
    scale_color_manual(
      values = c("Gerçek Seri" = "#1b4f72", "Tahmin Serisi" = "#d35400"),
      name   = NULL
    ) +
    scale_x_date(date_breaks = "6 months", date_labels = "%m-%Y", expand = expansion(mult = c(0.015, 0.015))) +
    scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",")) +
    labs(
      title    = baslik,
      subtitle = altbaslik,
      x        = "Tarih",
      y        = "Yayınlanan Oyun Sayısı"
    ) +
    akademik_tema() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
}

# Güven aralığı grafiği (%95 güven bandı + gerçek seri)
guven_araligi_ciz <- function(gercek_veri, alt_sinir, ust_sinir, date, baslik, altbaslik = "%95 Güven Aralığı ile Gerçek Serinin Uyumu (132 Gözlem)") {
  df <- data.frame(
    Tarih  = date,
    Gercek = as.numeric(gercek_veri),
    Alt    = as.numeric(alt_sinir),
    Ust    = as.numeric(ust_sinir)
  )
  ggplot(df, aes(x = Tarih)) +
    geom_ribbon(aes(ymin = Alt, ymax = Ust, fill = "%95 Güven Aralığı"), alpha = 0.22) +
    geom_line(aes(y = Alt, linetype = "Alt / Üst Sınır"), color = "#c0392b", linewidth = 0.55) +
    geom_line(aes(y = Ust, linetype = "Alt / Üst Sınır"), color = "#c0392b", linewidth = 0.55) +
    geom_line(aes(y = Gercek, color = "Gerçek Seri"), linewidth = 0.85) +
    scale_color_manual(values = c("Gerçek Seri" = "#1b4f72"), name = NULL) +
    scale_fill_manual(values = c("%95 Güven Aralığı" = "#e67e22"), name = NULL) +
    scale_linetype_manual(values = c("Alt / Üst Sınır" = "dashed"), name = NULL) +
    scale_x_date(date_breaks = "6 months", date_labels = "%m-%Y", expand = expansion(mult = c(0.015, 0.015))) +
    scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",")) +
    labs(
      title    = baslik,
      subtitle = altbaslik,
      x        = "Tarih",
      y        = "Yayınlanan Oyun Sayısı"
    ) +
    akademik_tema() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
}

# Yan yana ACF ve PACF paneli (ggplot2 + patchwork)
acf_pacf_ciz <- function(seri, baslik, max_lag = 42) {
  p1 <- forecast::ggAcf(seri, lag.max = max_lag) +
    geom_segment(linewidth = 0.75, color = "#1b4f72") +
    geom_hline(yintercept = 0, color = "#2c3e50", linewidth = 0.4) +
    coord_cartesian(ylim = c(-1, 1)) +
    labs(title = "Otokorelasyon Fonksiyonu (ACF)", x = "Gecikme (Lag)", y = "ACF") +
    akademik_tema() +
    theme(plot.title = element_text(size = 11))

  p2 <- forecast::ggPacf(seri, lag.max = max_lag) +
    geom_segment(linewidth = 0.75, color = "#1b4f72") +
    geom_hline(yintercept = 0, color = "#2c3e50", linewidth = 0.4) +
    coord_cartesian(ylim = c(-1, 1)) +
    labs(title = "Kısmi Otokorelasyon Fonksiyonu (PACF)", x = "Gecikme (Lag)", y = "PACF") +
    akademik_tema() +
    theme(plot.title = element_text(size = 11))

  (p1 | p2) +
    plot_annotation(
      title = baslik,
      theme = theme(
        plot.title      = element_text(face = "bold", size = 12.5, color = "#17202a"),
        plot.background = element_rect(fill = "white", color = NA)
      )
    )
}

# Box-Ljung p-değerleri grafiği
ljung_box_ciz <- function(hata_serisi, max_lag = 42, fitdf_ = 0, baslik = "") {
  pvalues <- LjungBox(as.numeric(hata_serisi), lags = 1:max_lag, fitdf = fitdf_)
  df_pvalues <- as.data.frame(pvalues)
  colnames(df_pvalues) <- c("Lag", "Statistic", "df", "p_value")

  ggplot(df_pvalues, aes(x = Lag, y = p_value)) +
    geom_line(color = "#1b4f72", linewidth = 0.75, alpha = 0.65) +
    geom_point(aes(color = p_value > 0.05), size = 2.6) +
    geom_hline(yintercept = 0.05, linetype = "dashed", color = "#c0392b", linewidth = 0.85) +
    scale_color_manual(
      values = c("TRUE" = "#1b4f72", "FALSE" = "#c0392b"),
      labels = c("TRUE" = "p > 0,05 (Ak Gürültü)", "FALSE" = "p <= 0,05 (Anlamlı Otokorelasyon)"),
      name   = "Durum"
    ) +
    scale_x_continuous(breaks = seq(0, max_lag, by = 3)) +
    scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.1), labels = label_number(decimal.mark = ",")) +
    labs(
      title    = paste0(baslik, " — Ljung-Box p-Değerleri (", max_lag, " Gecikme)"),
      subtitle = "Kırmızı kesikli çizgi: alpha = 0,05 anlamlılık eşiği",
      x        = "Gecikme (Lag)",
      y        = "p-Değeri"
    ) +
    akademik_tema()
}

# Düzeltilmiş güven sınırı hesaplama fonksiyonu
boundries <- function(gercek, tahmin, alpha = 0.05) {
  total     <- length(tahmin)
  t_idx     <- 1:total
  t_student <- abs(qt(alpha / 2, total - 1))

  HKO      <- sum((as.numeric(gercek) - as.numeric(tahmin))^2) / total
  sqrt_HKO <- sqrt(HKO)

  sd_t    <- sum(t_idx^2) - (sum(t_idx)^2 / total)
  Dt_base <- 1 + (1 / total) + (((t_idx - mean(t_idx))^2) / sd_t)
  Dt      <- sqrt(Dt_base)

  lb <- pmax(as.numeric(tahmin) - (t_student * sqrt_HKO * Dt), 0)
  ub <- as.numeric(tahmin) + (t_student * sqrt_HKO * Dt)
  data.frame(lower_bound = lb, upper_bound = ub)
}

# Ortak metrik ve Ljung-Box özet yardımcısı
hesapla_metrikler <- function(gercek, tahmin, hata, fitdf = 0) {
  g <- as.numeric(gercek)
  t <- as.numeric(tahmin)
  e <- as.numeric(hata)
  rmse <- sqrt(mean(e^2, na.rm = TRUE))
  mae  <- mean(abs(e), na.rm = TRUE)
  mape <- mean(abs(e / g) * 100, na.rm = TRUE)
  tu   <- as.numeric(TheilU(ts(g, start = c(2015, 1), frequency = 12),
                            ts(t, start = c(2015, 1), frequency = 12), type = 1))
  lb42  <- LjungBox(e, lags = 1:42, fitdf = fitdf)
  lb120 <- LjungBox(e, lags = 1:120, fitdf = fitdf)
  list(
    rmse          = round(rmse, 4),
    mae           = round(mae, 4),
    mape          = round(mape, 4),
    theil_u       = round(tu, 4),
    lb42_min_p    = round(min(lb42[, 4]), 4),
    lb42_fail_n   = as.integer(sum(lb42[, 4] <= 0.05)),
    lb120_min_p   = round(min(lb120[, 4]), 4),
    lb120_fail_n  = as.integer(sum(lb120[, 4] <= 0.05)),
    ak_gurultu_42 = all(lb42[, 4] > 0.05)
  )
}

# ==============================================================================
# 2. VERİ SETİNİN YÜKLENMESİ VE TANIMLAYICI GRAFİKLER
# ==============================================================================

raw_months <- read.csv("monthly.csv")
stopifnot(nrow(raw_months) == 143)
SteamRGD <- data.frame(steam_games = raw_months$actual, year = as.integer(substr(raw_months$month,1,4)), month = as.integer(substr(raw_months$month,6,7)))[1:132, ]
SteamRGD_count <- ts(SteamRGD[[1]], start = c(2015, 1), frequency = 12)
dates          <- as.Date(paste(SteamRGD[[2]], SteamRGD[[3]], "01", sep = "-"), format = "%Y-%m-%d")
n_obs          <- length(SteamRGD_count)

# Şekil 1: Ana Zaman Serisi Grafiği
p_s01 <- ggplot(data = SteamRGD, aes(x = dates, y = steam_games)) +
  geom_line(color = "#1b4f72", linewidth = 0.85) +
  geom_point(color = "#2e86c1", size = 1.8, alpha = 0.6) +
  scale_x_date(date_breaks = "6 months", date_labels = "%m-%Y", expand = expansion(mult = c(0.02, 0.02))) +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",")) +
  labs(
    title    = "Steam Platformunda Aylık Yayınlanan Oyun Sayısı",
    subtitle = "Ocak 2015 – Aralık 2025 (Toplam 132 Gözlem)",
    x        = "Tarih",
    y        = "Yayınlanan Oyun Sayısı"
  ) +
  akademik_tema() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
kaydet_png(p_s01, "sekil_01.png")

# Şekil 2-4: Durağanlık (Orijinal, d=1, d=1 & D=1) ACF-PACF
p_s02 <- acf_pacf_ciz(SteamRGD_count, "Orijinal Zaman Serisi — ACF ve PACF Grafikleri")
kaydet_png(p_s02, "sekil_02.png", 10, 4.3)

SteamRGD_count_lag1 <- diff(SteamRGD_count, lag = 1)
p_s03 <- acf_pacf_ciz(SteamRGD_count_lag1, "Birinci Farkı Alınmış Seri (d = 1) — ACF ve PACF Grafikleri")
kaydet_png(p_s03, "sekil_03.png", 10, 4.3)

SteamRGD_count_lag1_s1 <- diff(SteamRGD_count_lag1, lag = 12)
p_s04 <- acf_pacf_ciz(SteamRGD_count_lag1_s1, "Birinci ve Mevsimsel Farkı Alınmış Seri (d = 1, D = 1, s = 12) — ACF ve PACF Grafikleri")
kaydet_png(p_s04, "sekil_04.png", 10, 4.3)

# ==============================================================================
# 3. AYRIŞTIRMA YÖNTEMLERİ (TAY VE CAY)
# ==============================================================================

# 3.1 Toplamsal Ayrıştırma Yöntemi (TAY)
SteamRGD_count_TAY           <- ma(SteamRGD_count, order = 12, centre = TRUE)
SteamRGD_count_TAY_mevsimsel <- SteamRGD_count - SteamRGD_count_TAY
TAY_donemort                 <- t(matrix(data = as.numeric(SteamRGD_count_TAY_mevsimsel), nrow = 12))
TAY_endeks                   <- colMeans(TAY_donemort, na.rm = TRUE) - mean(colMeans(TAY_donemort, na.rm = TRUE))
TAY_indeks                   <- ts(rep(TAY_endeks, length.out = n_obs), start = c(2015, 1), frequency = 12)
TAY_trenthata                <- SteamRGD_count - TAY_indeks
TAY_trent                    <- tslm(TAY_trenthata ~ trend)
TAY_tahmin                   <- TAY_indeks + TAY_trent[["fitted.values"]]
TAY_hata                     <- SteamRGD_count - TAY_tahmin
TAY_guven_sinir              <- boundries(SteamRGD_count, TAY_tahmin)

kaydet_png(uyum_grafigi_ciz(dates, SteamRGD_count, TAY_tahmin, "Toplamsal Ayrıştırma Yöntemi (TAY) — Gerçek ve Tahmin Serisi Uyumu"), "sekil_05.png")
kaydet_png(guven_araligi_ciz(SteamRGD_count, TAY_guven_sinir$lower_bound, TAY_guven_sinir$upper_bound, dates, "Toplamsal Ayrıştırma Yöntemi (TAY) — %95 Güven Aralığı"), "sekil_06.png")
kaydet_png(acf_pacf_ciz(TAY_hata, "Toplamsal Ayrıştırma Yöntemi (TAY) — Hata Serisi ACF ve PACF"), "sekil_07.png", 10, 4.3)
kaydet_png(ljung_box_ciz(TAY_hata, max_lag = 42, fitdf_ = 0, baslik = "Toplamsal Ayrıştırma Yöntemi (TAY)"), "sekil_08.png")

# 3.2 Çarpımsal Ayrıştırma Yöntemi (CAY)
CAY_seasonal    <- SteamRGD_count / SteamRGD_count_TAY
CAY_ort         <- t(matrix(data = as.numeric(CAY_seasonal), nrow = 12))
CAY_endeks      <- colMeans(CAY_ort, na.rm = TRUE) / mean(colMeans(CAY_ort, na.rm = TRUE))
CAY_indeks      <- ts(rep(CAY_endeks, length.out = n_obs), start = c(2015, 1), frequency = 12)
CAY_trenthata   <- SteamRGD_count / CAY_indeks
CAY_trent       <- tslm(CAY_trenthata ~ trend)
CAY_tahmin      <- CAY_indeks * CAY_trent[["fitted.values"]]
CAY_hata        <- SteamRGD_count - CAY_tahmin
CAY_guven_sinir <- boundries(SteamRGD_count, CAY_tahmin)

kaydet_png(uyum_grafigi_ciz(dates, SteamRGD_count, CAY_tahmin, "Çarpımsal Ayrıştırma Yöntemi (CAY) — Gerçek ve Tahmin Serisi Uyumu"), "sekil_09.png")
kaydet_png(guven_araligi_ciz(SteamRGD_count, CAY_guven_sinir$lower_bound, CAY_guven_sinir$upper_bound, dates, "Çarpımsal Ayrıştırma Yöntemi (CAY) — %95 Güven Aralığı"), "sekil_10.png")
kaydet_png(acf_pacf_ciz(CAY_hata, "Çarpımsal Ayrıştırma Yöntemi (CAY) — Hata Serisi ACF ve PACF"), "sekil_11.png", 10, 4.3)
kaydet_png(ljung_box_ciz(CAY_hata, max_lag = 42, fitdf_ = 0, baslik = "Çarpımsal Ayrıştırma Yöntemi (CAY)"), "sekil_12.png")

# ==============================================================================
# 4. MEVSİMSEL REGRESYON ANALİZİ
# ==============================================================================

t_seq <- 1:n_obs
pi_v  <- 3.1416

# 4.1 Toplamsal Mevsimsel Regresyon Modeli
sin_1 <- sin(2 * pi_v * t_seq / 12)
cos_1 <- cos(2 * pi_v * t_seq / 12)
Reg_TopModel_Step1        <- lm(as.numeric(SteamRGD_count) ~ t_seq + sin_1 + cos_1)
Reg_TopModel_Step1_tahmin <- Reg_TopModel_Step1[["fitted.values"]]
Reg_TopModel_Step1_sinir  <- predict(Reg_TopModel_Step1, interval = "prediction", level = 0.95)
Reg_TopModel_Step1_as     <- pmax(Reg_TopModel_Step1_sinir[, "lwr"], 0)
Reg_TopModel_Step1_us     <- Reg_TopModel_Step1_sinir[, "upr"]
Reg_TopModel_Step1_hata   <- Reg_TopModel_Step1[["residuals"]]

kaydet_png(uyum_grafigi_ciz(dates, SteamRGD_count, Reg_TopModel_Step1_tahmin, "Toplamsal Mevsimsel Regresyon Modeli — Gerçek ve Tahmin Serisi Uyumu"), "sekil_13.png")
kaydet_png(guven_araligi_ciz(SteamRGD_count, Reg_TopModel_Step1_as, Reg_TopModel_Step1_us, dates, "Toplamsal Mevsimsel Regresyon Modeli — %95 Tahmin Aralığı"), "sekil_14.png")
kaydet_png(acf_pacf_ciz(Reg_TopModel_Step1_hata, "Toplamsal Mevsimsel Regresyon Modeli — Hata Serisi ACF ve PACF"), "sekil_15.png", 10, 4.3)
kaydet_png(ljung_box_ciz(Reg_TopModel_Step1_hata, max_lag = 42, fitdf_ = 0, baslik = "Toplamsal Mevsimsel Regresyon Modeli"), "sekil_16.png")

# 4.2 Çarpımsal Mevsimsel Regresyon Modeli
s1 <- t_seq * sin(2 * pi_v * t_seq / 12)
c1 <- t_seq * cos(2 * pi_v * t_seq / 12)
Reg_CarModel_Step1        <- lm(as.numeric(SteamRGD_count) ~ t_seq + s1 + c1)
Reg_CarModel_Step1_tahmin <- Reg_CarModel_Step1[["fitted.values"]]
Reg_CarModel_Step1_sinir  <- predict(Reg_CarModel_Step1, interval = "prediction", level = 0.95)
Reg_CarModel_Step1_as     <- pmax(Reg_CarModel_Step1_sinir[, "lwr"], 0)
Reg_CarModel_Step1_us     <- Reg_CarModel_Step1_sinir[, "upr"]
Reg_CarModel_Step1_hata   <- Reg_CarModel_Step1[["residuals"]]

kaydet_png(uyum_grafigi_ciz(dates, SteamRGD_count, Reg_CarModel_Step1_tahmin, "Çarpımsal Mevsimsel Regresyon Modeli — Gerçek ve Tahmin Serisi Uyumu"), "sekil_17.png")
kaydet_png(guven_araligi_ciz(SteamRGD_count, Reg_CarModel_Step1_as, Reg_CarModel_Step1_us, dates, "Çarpımsal Mevsimsel Regresyon Modeli — %95 Tahmin Aralığı"), "sekil_18.png")
kaydet_png(acf_pacf_ciz(Reg_CarModel_Step1_hata, "Çarpımsal Mevsimsel Regresyon Modeli — Hata Serisi ACF ve PACF"), "sekil_19.png", 10, 4.3)
kaydet_png(ljung_box_ciz(Reg_CarModel_Step1_hata, max_lag = 42, fitdf_ = 0, baslik = "Çarpımsal Mevsimsel Regresyon Modeli"), "sekil_20.png")

# ==============================================================================
# 5. ÜSTEL DÜZLEŞTİRME YÖNTEMLERİ (HOLT-WINTERS)
# ==============================================================================

# 5.1 Holt-Winters Toplamsal Model ETS(A,A,A)
Winters_Top      <- ets(SteamRGD_count, model = "AAA")
Winters_Top_as   <- pmax(as.numeric(Winters_Top[["fitted"]]) - qnorm(0.975) * sqrt(Winters_Top$sigma2), 0)
Winters_Top_us   <- as.numeric(Winters_Top[["fitted"]]) + qnorm(0.975) * sqrt(Winters_Top$sigma2)
Winters_Top_hata <- residuals(Winters_Top)

kaydet_png(uyum_grafigi_ciz(dates, SteamRGD_count, Winters_Top[["fitted"]], "Holt-Winters Toplamsal Model ETS(A,A,A) — Gerçek ve Tahmin Serisi Uyumu"), "sekil_21.png")
kaydet_png(guven_araligi_ciz(SteamRGD_count, Winters_Top_as, Winters_Top_us, dates, "Holt-Winters Toplamsal Model ETS(A,A,A) — %95 Güven Aralığı"), "sekil_22.png")
kaydet_png(acf_pacf_ciz(Winters_Top_hata, "Holt-Winters Toplamsal Model ETS(A,A,A) — Hata Serisi ACF ve PACF"), "sekil_23.png", 10, 4.3)
kaydet_png(ljung_box_ciz(Winters_Top_hata, max_lag = 42, fitdf_ = 0, baslik = "Holt-Winters Toplamsal Model ETS(A,A,A)"), "sekil_24.png")

# 5.2 Holt-Winters Çarpımsal Model ETS(M,Ad,M)
Winters_Car      <- ets(SteamRGD_count, model = "MAM")
Winters_Car_as   <- pmax(as.numeric(Winters_Car[["fitted"]]) * (1 - qnorm(0.975) * sqrt(Winters_Car$sigma2)), 0)
Winters_Car_us   <- as.numeric(Winters_Car[["fitted"]]) * (1 + qnorm(0.975) * sqrt(Winters_Car$sigma2))
Winters_Car_hata <- residuals(Winters_Car)

kaydet_png(uyum_grafigi_ciz(dates, SteamRGD_count, Winters_Car[["fitted"]], "Holt-Winters Çarpımsal Model ETS(M,Ad,M) — Gerçek ve Tahmin Serisi Uyumu"), "sekil_25.png")
kaydet_png(guven_araligi_ciz(SteamRGD_count, Winters_Car_as, Winters_Car_us, dates, "Holt-Winters Çarpımsal Model ETS(M,Ad,M) — %95 Güven Aralığı"), "sekil_26.png")
kaydet_png(acf_pacf_ciz(Winters_Car_hata, "Holt-Winters Çarpımsal Model ETS(M,Ad,M) — Hata Serisi ACF ve PACF"), "sekil_27.png", 10, 4.3)
kaydet_png(ljung_box_ciz(Winters_Car_hata, max_lag = 42, fitdf_ = 0, baslik = "Holt-Winters Çarpımsal Model ETS(M,Ad,M)"), "sekil_28.png")

# ==============================================================================
# 6. BOX-JENKINS (SARIMA) MODELLERİ VE MODEL KESİNLEŞTİRME
# ==============================================================================

sarima_specs <- list(
  list(name = "SARIMA(0,1,1)(0,1,3)[12]", ord = c(0,1,1), sea = c(0,1,3)),
  list(name = "SARIMA(0,1,1)(0,1,2)[12]", ord = c(0,1,1), sea = c(0,1,2)),
  list(name = "SARIMA(0,1,1)(0,1,1)[12]", ord = c(0,1,1), sea = c(0,1,1)),
  list(name = "SARIMA(0,1,1)(1,1,1)[12]", ord = c(0,1,1), sea = c(1,1,1)),
  list(name = "SARIMA(0,1,1)(1,1,0)[12]", ord = c(0,1,1), sea = c(1,1,0)),
  list(name = "SARIMA(3,1,0)(1,1,0)[12]", ord = c(3,1,0), sea = c(1,1,0)),
  list(name = "SARIMA(3,1,0)(0,1,3)[12]", ord = c(3,1,0), sea = c(0,1,3)),
  list(name = "SARIMA(3,1,0)(0,1,2)[12]", ord = c(3,1,0), sea = c(0,1,2)),
  list(name = "SARIMA(3,1,0)(0,1,1)[12]", ord = c(3,1,0), sea = c(0,1,1)),
  list(name = "SARIMA(3,1,0)(1,1,1)[12]", ord = c(3,1,0), sea = c(1,1,1)),
  list(name = "SARIMA(3,1,1)(1,1,1)[12]", ord = c(3,1,1), sea = c(1,1,1)),
  list(name = "SARIMA(3,1,1)(0,1,1)[12]", ord = c(3,1,1), sea = c(0,1,1)),
  list(name = "SARIMA(3,1,1)(1,1,0)[12]", ord = c(3,1,1), sea = c(1,1,0))
)

sarima_models <- list()
sarima_sonuclar <- list()

for (i in seq_along(sarima_specs)) {
  sp <- sarima_specs[[i]]
  m  <- Arima(SteamRGD_count, order = sp$ord, seasonal = sp$sea, include.constant = TRUE)
  sarima_models[[sp$name]] <- m
  ct <- coeftest(m)
  anlamsiz <- rownames(ct)[ct[, 4] >= 0.05]
  met <- hesapla_metrikler(SteamRGD_count, fitted(m), residuals(m), fitdf = 0)
  sarima_sonuclar[[i]] <- list(
    model         = sp$name,
    aic           = round(as.numeric(m$aic), 2),
    aicc          = round(as.numeric(m$aicc), 2),
    bic           = round(as.numeric(m$bic), 2),
    k_param       = length(coef(m)),
    rmse          = met$rmse,
    mae           = met$mae,
    mape          = met$mape,
    theil_u       = met$theil_u,
    lb42_min_p    = met$lb42_min_p,
    lb120_min_p   = met$lb120_min_p,
    tum_katsayi_anlamli = (length(anlamsiz) == 0),
    anlamsiz_katsayilar = paste(anlamsiz, collapse = ", "),
    ak_gurultu    = met$ak_gurultu_42,
    uygun         = (length(anlamsiz) == 0) && met$ak_gurultu_42,
    katsayilar    = lapply(seq_len(nrow(ct)), function(r) {
      list(
        ad  = rownames(ct)[r],
        est = round(as.numeric(ct[r, 1]), 4),
        se  = round(as.numeric(ct[r, 2]), 4),
        z   = round(as.numeric(ct[r, 3]), 4),
        p   = signif(as.numeric(ct[r, 4]), 4)
      )
    })
  )
}

# Şekil 29: Model Kesinleştirme — Uygun Aday Modellerin BIC Karşılaştırması
df_bic <- data.frame(
  Model = c(
    "SARIMA(0,1,1)(0,1,1)[12]",
    "SARIMA(3,1,0)(0,1,1)[12]",
    "SARIMA(0,1,1)(1,1,0)[12]",
    "SARIMA(3,1,0)(1,1,0)[12]",
    "ETS(M,Ad,M) - Winters Çarpımsal",
    "ETS(A,A,A) - Winters Toplamsal"
  ),
  BIC = c(
    sarima_models[["SARIMA(0,1,1)(0,1,1)[12]"]]$bic,
    sarima_models[["SARIMA(3,1,0)(0,1,1)[12]"]]$bic,
    sarima_models[["SARIMA(0,1,1)(1,1,0)[12]"]]$bic,
    sarima_models[["SARIMA(3,1,0)(1,1,0)[12]"]]$bic,
    Winters_Car$bic,
    Winters_Top$bic
  ),
  Grup = c("Seçilen En İyi Model", "Uygun SARIMA Adayı", "Uygun SARIMA Adayı", "Uygun SARIMA Adayı", "Uygun ETS Adayı", "Uygun ETS Adayı")
)
df_bic$Model <- factor(df_bic$Model, levels = rev(df_bic$Model))

p_s29 <- ggplot(df_bic, aes(x = Model, y = BIC, fill = Grup)) +
  geom_col(width = 0.62) +
  geom_text(aes(label = format(round(BIC, 2), decimal.mark = ",", big.mark = ".")),
            hjust = -0.12, size = 3.5, fontface = "bold", color = "#17202a") +
  coord_flip(ylim = c(0, max(df_bic$BIC) * 1.15)) +
  scale_fill_manual(
    values = c(
      "Seçilen En İyi Model" = "#d35400",
      "Uygun SARIMA Adayı"   = "#1b4f72",
      "Uygun ETS Adayı"      = "#7f8c8d"
    ),
    name = "Model Kategorisi"
  ) +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",")) +
  labs(
    title    = "Uygun Aday Modellerin BIC (Schwarz Bilgi Kriteri) Karşılaştırması",
    subtitle = "Düşük BIC değeri daha iyi uyum ve yalınlık dengesini gösterir — Seçilen: SARIMA(0,1,1)(0,1,1)[12] (BIC = 1.409,34)",
    x        = NULL,
    y        = "BIC Değeri"
  ) +
  akademik_tema()
kaydet_png(p_s29, "sekil_29.png", 9.5, 4.8)

# ==============================================================================
# 7. SEÇİLEN NİHAİ MODEL: SARIMA(0,1,1)(0,1,1)[12]
# ==============================================================================

final_model <- sarima_models[["SARIMA(0,1,1)(0,1,1)[12]"]]
final_fit   <- as.numeric(fitted(final_model))
final_hata  <- residuals(final_model)
final_se    <- sqrt(final_model$sigma2)
final_as    <- pmax(final_fit - qnorm(0.975) * final_se, 0)
final_us    <- final_fit + qnorm(0.975) * final_se

kaydet_png(uyum_grafigi_ciz(dates, SteamRGD_count, final_fit, "Seçilen Model SARIMA(0,1,1)(0,1,1)[12] — Gerçek ve Tahmin Serisi Uyumu"), "sekil_30.png")
kaydet_png(guven_araligi_ciz(SteamRGD_count, final_as, final_us, dates, "Seçilen Model SARIMA(0,1,1)(0,1,1)[12] — %95 Güven Aralığı"), "sekil_31.png")
kaydet_png(acf_pacf_ciz(final_hata, "Seçilen Model SARIMA(0,1,1)(0,1,1)[12] — Hata Serisi ACF ve PACF"), "sekil_32.png", 10, 4.3)
kaydet_png(ljung_box_ciz(final_hata, max_lag = 42, fitdf_ = 0, baslik = "Seçilen Model SARIMA(0,1,1)(0,1,1)[12]"), "sekil_33.png")

# ==============================================================================
# 8. İLERİ DÖNEMSEL TAHMİN (OCAK 2026 – ARALIK 2026, h = 12)
# ==============================================================================

fc_12       <- forecast(final_model, h = 12, level = c(80, 95))
fc_dates    <- seq(as.Date("2026-01-01"), by = "month", length.out = 12)
ay_isimleri <- c("Ocak", "Şubat", "Mart", "Nisan", "Mayıs", "Haziran",
                 "Temmuz", "Ağustos", "Eylül", "Ekim", "Kasım", "Aralık")

df_fc <- data.frame(
  Tarih  = fc_dates,
  Donem  = paste(ay_isimleri, "2026"),
  Tahmin = as.numeric(fc_12$mean),
  Alt80  = pmax(as.numeric(fc_12$lower[, 1]), 0),
  Ust80  = as.numeric(fc_12$upper[, 1]),
  Alt95  = pmax(as.numeric(fc_12$lower[, 2]), 0),
  Ust95  = as.numeric(fc_12$upper[, 2])
)

df_hist <- data.frame(Tarih = dates, Gercek = as.numeric(SteamRGD_count))

# Üst panel: 2015–2026 genel görünüm; Alt panel: 2023–2026 yakın plan
p_fc_genel <- ggplot() +
  geom_line(data = df_hist, aes(x = Tarih, y = Gercek, color = "Gerçekleşen Seri (2015–2025)"), linewidth = 0.8) +
  geom_ribbon(data = df_fc, aes(x = Tarih, ymin = Alt95, ymax = Ust95, fill = "%95 Güven Aralığı"), alpha = 0.20) +
  geom_ribbon(data = df_fc, aes(x = Tarih, ymin = Alt80, ymax = Ust80, fill = "%80 Güven Aralığı"), alpha = 0.35) +
  geom_line(data = df_fc, aes(x = Tarih, y = Tahmin, color = "2026 İleri Tahmini"), linewidth = 0.95) +
  geom_vline(xintercept = as.Date("2025-12-15"), linetype = "dotted", color = "#566573", linewidth = 0.7) +
  scale_color_manual(values = c("Gerçekleşen Seri (2015–2025)" = "#1b4f72", "2026 İleri Tahmini" = "#d35400"), name = NULL) +
  scale_fill_manual(values = c("%95 Güven Aralığı" = "#e67e22", "%80 Güven Aralığı" = "#d35400"), name = NULL) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = expansion(mult = c(0.015, 0.02))) +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",")) +
  labs(title = "Tam Seri Görünümü (2015–2026)", x = NULL, y = "Oyun Sayısı") +
  akademik_tema() +
  theme(plot.title = element_text(size = 11))

df_hist_yakin <- df_hist[df_hist$Tarih >= as.Date("2023-01-01"), ]
p_fc_yakin <- ggplot() +
  geom_line(data = df_hist_yakin, aes(x = Tarih, y = Gercek, color = "Gerçekleşen Seri"), linewidth = 0.85) +
  geom_point(data = df_hist_yakin, aes(x = Tarih, y = Gercek), color = "#1b4f72", size = 1.6, alpha = 0.6) +
  geom_ribbon(data = df_fc, aes(x = Tarih, ymin = Alt95, ymax = Ust95), fill = "#e67e22", alpha = 0.20) +
  geom_ribbon(data = df_fc, aes(x = Tarih, ymin = Alt80, ymax = Ust80), fill = "#d35400", alpha = 0.35) +
  geom_line(data = df_fc, aes(x = Tarih, y = Tahmin, color = "2026 İleri Tahmini"), linewidth = 1.0) +
  geom_point(data = df_fc, aes(x = Tarih, y = Tahmin), color = "#d35400", size = 2.2) +
  geom_text(data = df_fc, aes(x = Tarih, y = Tahmin + rep(c(75, -85), 6), label = round(Tahmin)),
            size = 2.7, fontface = "bold", color = "#9c3c00") +
  geom_vline(xintercept = as.Date("2025-12-15"), linetype = "dotted", color = "#566573", linewidth = 0.7) +
  scale_color_manual(values = c("Gerçekleşen Seri" = "#1b4f72", "2026 İleri Tahmini" = "#d35400"), name = NULL) +
  scale_x_date(date_breaks = "3 months", date_labels = "%m-%Y", expand = expansion(mult = c(0.02, 0.03))) +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ","), expand = expansion(mult = c(0.08, 0.14))) +
  labs(title = "Yakın Plan Görünüm (2023–2026) ve Aylık Nokta Tahminler", x = "Tarih", y = "Oyun Sayısı") +
  akademik_tema() +
  theme(plot.title = element_text(size = 11), legend.position = "none", axis.text.x = element_text(angle = 30, hjust = 1))

p_s34 <- (p_fc_genel / p_fc_yakin) +
  plot_annotation(
    title    = "SARIMA(0,1,1)(0,1,1)[12] Modeli ile 12 Aylık İleri Dönemsel Tahmin (Ocak – Aralık 2026)",
    subtitle = "Nokta tahminler ile %80 ve %95 güven aralıkları",
    theme    = theme(
      plot.title      = element_text(face = "bold", size = 12.5, color = "#17202a"),
      plot.subtitle   = element_text(size = 9.5, color = "#566573"),
      plot.background = element_rect(fill = "white", color = NA)
    )
  )
kaydet_png(p_s34, "sekil_34.png", 9.4, 7.2)

# ==============================================================================
# 9. TÜM ANALİZ SONUÇLARININ JSON OLARAK DIŞA AKTARIMI
# ==============================================================================

yillik_df <- aggregate(steam_games ~ YEAR_, data = SteamRGD, FUN = function(x) c(toplam = sum(x), ort = mean(x), min = min(x), max = max(x)))
yillik_mat <- do.call(data.frame, yillik_df)
colnames(yillik_mat) <- c("yil", "toplam", "ort", "min", "max")

reg_ozet <- function(mod, hata) {
  s  <- summary(mod)
  ct <- s$coefficients
  met <- hesapla_metrikler(SteamRGD_count, fitted(mod), hata, fitdf = 0)
  list(
    r2          = round(s$r.squared, 4),
    adj_r2      = round(s$adj.r.squared, 4),
    f_stat      = round(as.numeric(s$fstatistic[1]), 2),
    f_p         = signif(pf(s$fstatistic[1], s$fstatistic[2], s$fstatistic[3], lower.tail = FALSE), 4),
    rse         = round(s$sigma, 2),
    katsayilar  = lapply(seq_len(nrow(ct)), function(r) {
      list(
        ad  = rownames(ct)[r],
        est = round(as.numeric(ct[r, 1]), 4),
        se  = round(as.numeric(ct[r, 2]), 4),
        t   = round(as.numeric(ct[r, 3]), 4),
        p   = signif(as.numeric(ct[r, 4]), 4)
      )
    }),
    metrikler = met
  )
}

ets_ozet <- function(mod) {
  # Çarpımsal ETS modellerinde residuals(mod) oransal hatayı verir; birim bazlı RMSE/MAE/MAPE
  # için gerçek - fitted farkı, Ljung-Box testi içinse standardize model artıkları kullanılır.
  g <- as.numeric(SteamRGD_count)
  f <- as.numeric(fitted(mod))
  e_birim <- g - f
  e_model <- as.numeric(residuals(mod))
  tu <- as.numeric(TheilU(ts(g, start = c(2015, 1), frequency = 12),
                          ts(f, start = c(2015, 1), frequency = 12), type = 1))
  lb42  <- LjungBox(e_model, lags = 1:42, fitdf = 0)
  lb120 <- LjungBox(e_model, lags = 1:120, fitdf = 0)
  met <- list(
    rmse          = round(sqrt(mean(e_birim^2, na.rm = TRUE)), 4),
    mae           = round(mean(abs(e_birim), na.rm = TRUE), 4),
    mape          = round(mean(abs(e_birim / g) * 100, na.rm = TRUE), 4),
    theil_u       = round(tu, 4),
    lb42_min_p    = round(min(lb42[, 4]), 4),
    lb42_fail_n   = as.integer(sum(lb42[, 4] <= 0.05)),
    lb120_min_p   = round(min(lb120[, 4]), 4),
    lb120_fail_n  = as.integer(sum(lb120[, 4] <= 0.05)),
    ak_gurultu_42 = all(lb42[, 4] > 0.05)
  )
  list(
    method = mod$method,
    aic    = round(as.numeric(mod$aic), 2),
    aicc   = round(as.numeric(mod$aicc), 2),
    bic    = round(as.numeric(mod$bic), 2),
    sigma  = round(sqrt(mod$sigma2), 4),
    par    = as.list(round(mod$par, 4)),
    metrikler = met
  )
}

sonuclar <- list(
  veri = list(
    n_obs         = n_obs,
    baslangic     = "Ocak 2015",
    bitis         = "Aralık 2025",
    min           = min(SteamRGD_count),
    min_tarih     = paste(ay_isimleri[SteamRGD$MONTH_[which.min(SteamRGD_count)]], SteamRGD$YEAR_[which.min(SteamRGD_count)]),
    max           = max(SteamRGD_count),
    max_tarih     = paste(ay_isimleri[SteamRGD$MONTH_[which.max(SteamRGD_count)]], SteamRGD$YEAR_[which.max(SteamRGD_count)]),
    ortalama      = round(mean(SteamRGD_count), 2),
    medyan        = round(median(SteamRGD_count), 2),
    sd            = round(sd(SteamRGD_count), 2),
    q1            = round(as.numeric(quantile(SteamRGD_count, 0.25)), 2),
    q3            = round(as.numeric(quantile(SteamRGD_count, 0.75)), 2),
    yillik        = yillik_mat
  ),
  tay = list(
    endeksler = data.frame(ay = ay_isimleri, endeks = round(TAY_endeks, 2)),
    trent_kesisim = round(as.numeric(coef(TAY_trent)[1]), 4),
    trent_egim    = round(as.numeric(coef(TAY_trent)[2]), 4),
    trent_r2      = round(summary(TAY_trent)$r.squared, 4),
    metrikler     = hesapla_metrikler(SteamRGD_count, TAY_tahmin, TAY_hata, fitdf = 0)
  ),
  cay = list(
    endeksler = data.frame(ay = ay_isimleri, endeks = round(CAY_endeks, 4)),
    trent_kesisim = round(as.numeric(coef(CAY_trent)[1]), 4),
    trent_egim    = round(as.numeric(coef(CAY_trent)[2]), 4),
    trent_r2      = round(summary(CAY_trent)$r.squared, 4),
    metrikler     = hesapla_metrikler(SteamRGD_count, CAY_tahmin, CAY_hata, fitdf = 0)
  ),
  reg_top = reg_ozet(Reg_TopModel_Step1, Reg_TopModel_Step1_hata),
  reg_car = reg_ozet(Reg_CarModel_Step1, Reg_CarModel_Step1_hata),
  ets_aaa = ets_ozet(Winters_Top),
  ets_mam = ets_ozet(Winters_Car),
  sarima_tum = sarima_sonuclar,
  final_model = list(
    ad       = "SARIMA(0,1,1)(0,1,1)[12]",
    aic      = round(as.numeric(final_model$aic), 2),
    aicc     = round(as.numeric(final_model$aicc), 2),
    bic      = round(as.numeric(final_model$bic), 2),
    sigma2   = round(as.numeric(final_model$sigma2), 2),
    sigma    = round(sqrt(as.numeric(final_model$sigma2)), 2),
    loglik   = round(as.numeric(final_model$loglik), 2),
    metrikler = hesapla_metrikler(SteamRGD_count, final_fit, final_hata, fitdf = 0),
    katsayilar = sarima_sonuclar[[3]]$katsayilar
  ),
  tahmin_2026 = data.frame(
    donem  = df_fc$Donem,
    tahmin = round(df_fc$Tahmin, 1),
    alt80  = round(df_fc$Alt80, 1),
    ust80  = round(df_fc$Ust80, 1),
    alt95  = round(df_fc$Alt95, 1),
    ust95  = round(df_fc$Ust95, 1)
  )
)

write_json(sonuclar, file.path(base_dir, "export-rerun.json"), pretty = TRUE, auto_unbox = TRUE)
cat("TAMAMLANDI: 34 grafik ve analiz_sonuclari.json basariyla uretildi.\n")
