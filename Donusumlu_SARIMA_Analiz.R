# ==============================================================================
# BAĞIMSIZ TEKNİK RAPOR: VARYANS DÖNÜŞÜMLÜ SARIMA ANALİZİ (LOG & BOX-COX)
# Steam Platformu Aylık Yayınlanan Oyun Sayısı (2015–2026)
# ==============================================================================
suppressPackageStartupMessages({
  library(haven)
  library(readxl)
  library(ggplot2)
  library(scales)
  library(forecast)
  library(portes)
  library(DescTools)
  library(lmtest)
  library(patchwork)
  library(jsonlite)
})

base_dir <- "."


out_dir  <- file.path(base_dir, "Grafikler_Donusum_SARIMA")
scratch <- "."
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

akademik_tema <- function() {
  theme_minimal(base_size = 11) +
    theme(
      plot.title       = element_text(face = "bold", size = 12, color = "#17202a"),
      plot.subtitle    = element_text(size = 9.3, color = "#566573", margin = margin(b = 8)),
      axis.title       = element_text(size = 10, color = "#2c3e50", face = "bold"),
      axis.text        = element_text(size = 9, color = "#34495e"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "#eaecee", linewidth = 0.4),
      legend.position  = "top",
      legend.text      = element_text(size = 9),
      plot.background  = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA)
    )
}

kaydet_png <- function(plot_obj, dosya_adi, genislik = 9.4, yukseklik = 4.8) {
  hedef <- file.path(out_dir, dosya_adi)
  grDevices::png(filename = hedef, width = genislik, height = yukseklik, units = "in", res = 300, type = "cairo", bg = "white")
  print(plot_obj)
  grDevices::dev.off()
}

# 1. VERİ YÜKLEME
raw_months <- read.csv("monthly.csv")
stopifnot(nrow(raw_months) == 143)
SteamRGD <- data.frame(steam_games = raw_months$actual, year = as.integer(substr(raw_months$month,1,4)), month = as.integer(substr(raw_months$month,6,7)))[1:132, ]
y          <- ts(SteamRGD[[1]], start = c(2015, 1), frequency = 12)
dates      <- as.Date(paste(SteamRGD[[2]], SteamRGD[[3]], "01", sep = "-"), format = "%Y-%m-%d")
Steam_2026 <- data.frame(steam_games=raw_months$actual[133:143])
y_test     <- as.numeric(Steam_2026[[1]])
n_test     <- length(y_test)
dates_test <- seq(tail(dates, 1), by = "month", length.out = n_test + 1)[-1]

# 2. DÖNÜŞÜM PARAMETRELERİ (BOX-COX & LOG)
lambda_guerrero <- BoxCox.lambda(y, method = "guerrero")
lambda_loglik   <- BoxCox.lambda(y, method = "loglik")
y_log <- BoxCox(y, lambda = 0)
y_bc  <- BoxCox(y, lambda = lambda_guerrero)

# Şekil 1: Orijinal vs Log vs Box-Cox Seri Karşılaştırması
p_orig <- ggplot(data.frame(Tarih = dates, Deger = as.numeric(y)), aes(Tarih, Deger)) +
  geom_line(color = "#1b4f72", linewidth = 0.8) +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",")) +
  labs(title = "1. Orijinal Seri (Artan Varyans)", x = NULL, y = "Oyun Sayısı") +
  akademik_tema() + theme(plot.title = element_text(size = 10.5))

p_log <- ggplot(data.frame(Tarih = dates, Deger = as.numeric(y_log)), aes(Tarih, Deger)) +
  geom_line(color = "#1e8449", linewidth = 0.8) +
  scale_y_continuous(labels = label_number(decimal.mark = ",")) +
  labs(title = expression(bold("2. Doğal Logaritmik Dönüşüm (" * lambda * " = 0, ln(y" [t] * "))")), x = NULL, y = "ln(y)") +
  akademik_tema() + theme(plot.title = element_text(size = 10.5))

p_bc <- ggplot(data.frame(Tarih = dates, Deger = as.numeric(y_bc)), aes(Tarih, Deger)) +
  geom_line(color = "#d35400", linewidth = 0.8) +
  scale_y_continuous(labels = label_number(decimal.mark = ",")) +
  labs(title = paste0("3. Box-Cox Dönüşümü (Guerrero λ = ", format(round(lambda_guerrero, 3), decimal.mark = ","), ")"), x = "Tarih", y = "Box-Cox(y)") +
  akademik_tema() + theme(plot.title = element_text(size = 10.5))

p_s1 <- (p_orig / p_log / p_bc) +
  plot_annotation(
    title    = "Varyans İstikrarı İçin Dönüşüm Karşılaştırması (2015–2025)",
    subtitle = "Orijinal seride düzeyle birlikte büyüyen mevsimsel genlik, Log ve Box-Cox dönüşümleriyle dengelenmektedir",
    theme    = theme(plot.title = element_text(face = "bold", size = 12), plot.subtitle = element_text(size = 9.2, color = "#566573"), plot.background = element_rect(fill = "white", color = NA))
  )
kaydet_png(p_s1, "d_sekil_01.png", 9.4, 6.8)

# Şekil 2: Log-Dönüşümlü Fark Serisi (d=1, D=1) ACF ve PACF
y_log_diff <- diff(diff(y_log, lag = 1), lag = 12)
p_acf <- ggAcf(y_log_diff, lag.max = 42) +
  geom_segment(linewidth = 0.75, color = "#1e8449") +
  geom_hline(yintercept = 0, color = "#2c3e50", linewidth = 0.4) +
  coord_cartesian(ylim = c(-1, 1)) +
  labs(title = "Otokorelasyon Fonksiyonu (ACF)", x = "Gecikme (Lag)", y = "ACF") +
  akademik_tema() + theme(plot.title = element_text(size = 11))

p_pacf <- ggPacf(y_log_diff, lag.max = 42) +
  geom_segment(linewidth = 0.75, color = "#1e8449") +
  geom_hline(yintercept = 0, color = "#2c3e50", linewidth = 0.4) +
  coord_cartesian(ylim = c(-1, 1)) +
  labs(title = "Kısmi Otokorelasyon Fonksiyonu (PACF)", x = "Gecikme (Lag)", y = "PACF") +
  akademik_tema() + theme(plot.title = element_text(size = 11))

p_s2 <- (p_acf | p_pacf) +
  plot_annotation(
    title = "Log-Dönüşümlü Fark Serisi (d = 1, D = 1, s = 12) — ACF ve PACF Grafikleri",
    theme = theme(plot.title = element_text(face = "bold", size = 12), plot.background = element_rect(fill = "white", color = NA))
  )
kaydet_png(p_s2, "d_sekil_02.png", 10.0, 4.3)

# 3. DÖNÜŞÜMLÜ SARIMA ADAY MODELLERİ (LOG VE BOX-COX)
aday_specs <- list(
  list(ad = "SARIMA(0,1,1)(0,1,1)[12]", ord = c(0,1,1), sea = c(0,1,1)),
  list(ad = "SARIMA(0,1,1)(1,1,0)[12]", ord = c(0,1,1), sea = c(1,1,0)),
  list(ad = "SARIMA(1,1,0)(0,1,1)[12]", ord = c(1,1,0), sea = c(0,1,1)),
  list(ad = "SARIMA(1,1,1)(0,1,1)[12]", ord = c(1,1,1), sea = c(0,1,1)),
  list(ad = "SARIMA(2,1,0)(0,1,1)[12]", ord = c(2,1,0), sea = c(0,1,1)),
  list(ad = "SARIMA(3,1,0)(0,1,1)[12]", ord = c(3,1,0), sea = c(0,1,1)),
  list(ad = "SARIMA(0,1,2)(0,1,1)[12]", ord = c(0,1,2), sea = c(0,1,1))
)

eval_sarima <- function(spec, lam, donusum_adi) {
  m <- Arima(y, order = spec$ord, seasonal = spec$sea, lambda = lam, biasadj = TRUE)
  ct <- coeftest(m)
  anlamsiz <- rownames(ct)[ct[, 4] >= 0.05]
  fit_orig <- as.numeric(fitted(m))
  err_orig <- as.numeric(y) - fit_orig
  # Tanısal testler dönüştürülmüş model artıkları üzerinde yapılır
  res_mod <- as.numeric(residuals(m))
  lb42 <- LjungBox(res_mod, lags = 1:42, fitdf = 0)
  sw   <- shapiro.test(res_mod)

  fc <- forecast(m, h = n_test, level = 95, biasadj = TRUE)
  fc_mean <- as.numeric(fc$mean)
  err_test <- y_test - fc_mean
  alt95 <- pmax(as.numeric(fc$lower[, 1]), 0)
  ust95 <- as.numeric(fc$upper[, 1])

  list(
    model_obj = m,
    fc_obj    = fc,
    ozet = list(
      donusum     = donusum_adi,
      lambda      = if (is.null(lam)) NA else round(lam, 4),
      model       = spec$ad,
      k_param     = length(coef(m)),
      aic         = round(as.numeric(m$aic), 2),
      aicc        = round(as.numeric(m$aicc), 2),
      bic         = round(as.numeric(m$bic), 2),
      tum_anlamli = (length(anlamsiz) == 0),
      anlamsiz    = paste(anlamsiz, collapse = ", "),
      rmse_in     = round(sqrt(mean(err_orig^2, na.rm = TRUE)), 2),
      mae_in      = round(mean(abs(err_orig), na.rm = TRUE), 2),
      mape_in     = round(mean(abs(err_orig / as.numeric(y)) * 100, na.rm = TRUE), 2),
      theil_u     = round(as.numeric(TheilU(y, ts(fit_orig, start = c(2015,1), frequency = 12), type = 1)), 4),
      lb42_min_p  = round(min(lb42[, 4]), 4),
      ak_gurultu  = all(lb42[, 4] > 0.05),
      shapiro_W   = round(as.numeric(sw$statistic), 4),
      shapiro_p   = round(as.numeric(sw$p.value), 4),
      test_rmse   = round(sqrt(mean(err_test^2)), 2),
      test_mae    = round(mean(abs(err_test)), 2),
      test_mape   = round(mean(abs(err_test / y_test) * 100), 2),
      test_ci_n   = as.integer(sum(y_test >= alt95 & y_test <= ust95)),
      toplam_fc11 = round(sum(fc_mean), 1),
      katsayilar  = lapply(seq_len(nrow(ct)), function(r) {
        list(ad = rownames(ct)[r], est = round(as.numeric(ct[r,1]), 4), se = round(as.numeric(ct[r,2]), 4),
             z = round(as.numeric(ct[r,3]), 4), p = signif(as.numeric(ct[r,4]), 4))
      })
    )
  )
}

log_res <- lapply(aday_specs, function(sp) eval_sarima(sp, 0, "Log (λ = 0)"))
bc_res  <- lapply(aday_specs, function(sp) eval_sarima(sp, lambda_guerrero, paste0("Box-Cox (λ = ", round(lambda_guerrero, 3), ")")))

# En iyi Log-SARIMA ve Box-Cox-SARIMA (uygun olanlar arasında en düşük BIC)
sec_en_iyi <- function(res_list) {
  uygun <- Filter(function(x) x$ozet$tum_anlamli && x$ozet$ak_gurultu, res_list)
  bics  <- sapply(uygun, function(x) x$ozet$bic)
  uygun[[which.min(bics)]]
}
best_log <- sec_en_iyi(log_res)
best_bc  <- sec_en_iyi(bc_res)

# Referans modeller: Ham SARIMA(0,1,1)(0,1,1)[12] ve ETS(M,Ad,M)
ref_sarima <- eval_sarima(aday_specs[[1]], NULL, "Dönüşümsüz (Ham)")

m_ets <- ets(y, model = "MAM")
fc_ets <- forecast(m_ets, h = n_test, level = 95)
err_ets_in <- as.numeric(y) - as.numeric(fitted(m_ets))
err_ets_test <- y_test - as.numeric(fc_ets$mean)
lb_ets <- LjungBox(as.numeric(residuals(m_ets)), lags = 1:42, fitdf = 0)
sw_ets <- shapiro.test(as.numeric(residuals(m_ets)))
ref_ets_ozet <- list(
  donusum     = "Referans ETS",
  model       = "ETS(M,Ad,M)",
  rmse_in     = round(sqrt(mean(err_ets_in^2)), 2),
  mae_in      = round(mean(abs(err_ets_in)), 2),
  mape_in     = round(mean(abs(err_ets_in / as.numeric(y)) * 100), 2),
  theil_u     = round(as.numeric(TheilU(y, fitted(m_ets), type = 1)), 4),
  lb42_min_p  = round(min(lb_ets[, 4]), 4),
  shapiro_W   = round(as.numeric(sw_ets$statistic), 4),
  shapiro_p   = round(as.numeric(sw_ets$p.value), 4),
  test_rmse   = round(sqrt(mean(err_ets_test^2)), 2),
  test_mae    = round(mean(abs(err_ets_test)), 2),
  test_mape   = round(mean(abs(err_ets_test / y_test) * 100), 2),
  test_ci_n   = as.integer(sum(y_test >= as.numeric(fc_ets$lower[,1]) & y_test <= as.numeric(fc_ets$upper[,1]))),
  toplam_fc11 = round(sum(as.numeric(fc_ets$mean)), 1)
)

# Şekil 3: En İyi Dönüşümlü Model (Log-SARIMA) Tanı Grafikleri (ACF/PACF + Ljung-Box)
res_best_log <- as.numeric(residuals(best_log$model_obj))
p_r_acf <- ggAcf(res_best_log, lag.max = 42) +
  geom_segment(linewidth = 0.7, color = "#1b4f72") +
  coord_cartesian(ylim = c(-1, 1)) +
  labs(title = "Hata ACF", x = "Gecikme", y = "ACF") + akademik_tema() + theme(plot.title = element_text(size = 10.5))

p_r_pacf <- ggPacf(res_best_log, lag.max = 42) +
  geom_segment(linewidth = 0.7, color = "#1b4f72") +
  coord_cartesian(ylim = c(-1, 1)) +
  labs(title = "Hata PACF", x = "Gecikme", y = "PACF") + akademik_tema() + theme(plot.title = element_text(size = 10.5))

lb_df <- as.data.frame(LjungBox(res_best_log, lags = 1:42, fitdf = 0))
colnames(lb_df) <- c("Lag", "Stat", "df", "p_value")
p_r_lb <- ggplot(lb_df, aes(Lag, p_value)) +
  geom_line(color = "#1b4f72", linewidth = 0.75, alpha = 0.65) +
  geom_point(aes(color = p_value > 0.05), size = 2.4) +
  geom_hline(yintercept = 0.05, linetype = "dashed", color = "#c0392b", linewidth = 0.8) +
  scale_color_manual(values = c("TRUE" = "#1b4f72", "FALSE" = "#c0392b"),
                     labels = c("TRUE" = "p > 0,05 (Ak Gürültü)", "FALSE" = "p <= 0,05"), name = NULL) +
  scale_x_continuous(breaks = seq(0, 42, by = 6)) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2), labels = label_number(decimal.mark = ",")) +
  labs(title = "Ljung-Box p-Değerleri (42 Gecikme)", x = "Gecikme (Lag)", y = "p-Değeri") +
  akademik_tema() + theme(plot.title = element_text(size = 10.5))

p_s3 <- ((p_r_acf | p_r_pacf) / p_r_lb) +
  plot_annotation(
    title    = paste0("En İyi Log-Dönüşümlü Model — ", best_log$ozet$model, " Hata Tanı Grafikleri"),
    subtitle = paste0("Ljung-Box min p = ", format(best_log$ozet$lb42_min_p, decimal.mark = ","),
                      " | Shapiro-Wilk W = ", format(best_log$ozet$shapiro_W, decimal.mark = ","),
                      ", p = ", format(best_log$ozet$shapiro_p, decimal.mark = ",")),
    theme    = theme(plot.title = element_text(face = "bold", size = 12), plot.subtitle = element_text(size = 9.2, color = "#566573"), plot.background = element_rect(fill = "white", color = NA))
  )
kaydet_png(p_s3, "d_sekil_03.png", 9.6, 6.6)

# Şekil 4: Örneklem İçi Uyum Karşılaştırması (Orijinal Ölçekte: Log-SARIMA vs Box-Cox SARIMA vs Ham SARIMA)
df_in <- data.frame(
  Tarih = dates,
  Gercek = as.numeric(y),
  LogSARIMA = as.numeric(fitted(best_log$model_obj)),
  BCSARIMA  = as.numeric(fitted(best_bc$model_obj)),
  HamSARIMA = as.numeric(fitted(ref_sarima$model_obj))
)
p_s4 <- ggplot(df_in, aes(x = Tarih)) +
  geom_line(aes(y = Gercek, color = "Gerçek Seri"), linewidth = 0.85) +
  geom_line(aes(y = LogSARIMA, color = "Log-SARIMA (λ = 0)"), linewidth = 0.8, linetype = "dashed") +
  geom_line(aes(y = BCSARIMA, color = "Box-Cox SARIMA"), linewidth = 0.75, linetype = "dotdash") +
  scale_color_manual(values = c("Gerçek Seri" = "#1b4f72", "Log-SARIMA (λ = 0)" = "#1e8449", "Box-Cox SARIMA" = "#d35400"), name = NULL) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",")) +
  labs(
    title    = "Dönüşümlü SARIMA Modellerinin Orijinal Ölçekte Örneklem İçi Uyumu (2015–2025)",
    subtitle = paste0("Ters dönüşüm + bias düzeltmesi sonrası | Log-SARIMA RMSE = ",
                      format(best_log$ozet$rmse_in, decimal.mark = ","),
                      " | Box-Cox SARIMA RMSE = ", format(best_bc$ozet$rmse_in, decimal.mark = ",")),
    x = "Tarih", y = "Yayınlanan Oyun Sayısı"
  ) +
  akademik_tema()
kaydet_png(p_s4, "d_sekil_04.png", 9.4, 4.7)

# Şekil 5: 2026 Gerçek Test Verisiyle Karşılaştırma (Log-SARIMA vs Box-Cox SARIMA vs Ham SARIMA vs ETS)
son_t <- tail(dates, 1)
df_hist_2y <- data.frame(Tarih = dates[dates >= as.Date("2024-01-01")], Gercek = as.numeric(y)[dates >= as.Date("2024-01-01")])

df_fc_cmp <- data.frame(
  Tarih     = c(son_t, dates_test),
  Gercek26  = c(tail(as.numeric(y), 1), y_test),
  LogFC     = c(tail(as.numeric(fitted(best_log$model_obj)), 1), as.numeric(best_log$fc_obj$mean)),
  LogAlt95  = c(tail(as.numeric(fitted(best_log$model_obj)), 1), pmax(as.numeric(best_log$fc_obj$lower[,1]), 0)),
  LogUst95  = c(tail(as.numeric(fitted(best_log$model_obj)), 1), as.numeric(best_log$fc_obj$upper[,1])),
  BCFC      = c(tail(as.numeric(fitted(best_bc$model_obj)), 1), as.numeric(best_bc$fc_obj$mean)),
  HamFC     = c(tail(as.numeric(fitted(ref_sarima$model_obj)), 1), as.numeric(ref_sarima$fc_obj$mean)),
  ETSFC     = c(tail(as.numeric(fitted(m_ets)), 1), as.numeric(fc_ets$mean))
)

p_s5 <- ggplot() +
  geom_ribbon(data = df_fc_cmp, aes(x = Tarih, ymin = LogAlt95, ymax = LogUst95, fill = "Log-SARIMA %95 Güven Aralığı"), alpha = 0.20) +
  geom_line(data = df_hist_2y, aes(x = Tarih, y = Gercek, color = "1. Eğitim Serisi (2024–2025)"), linewidth = 0.85) +
  geom_line(data = df_fc_cmp, aes(x = Tarih, y = Gercek26, color = "2. Gerçek 2026 Test Verisi"), linewidth = 1.1) +
  geom_point(data = df_fc_cmp[-1, ], aes(x = Tarih, y = Gercek26), color = "#27ae60", size = 2.2) +
  geom_line(data = df_fc_cmp, aes(x = Tarih, y = LogFC, color = "3. Log-SARIMA Öngörüsü"), linewidth = 1.0) +
  geom_line(data = df_fc_cmp, aes(x = Tarih, y = BCFC, color = "4. Box-Cox SARIMA Öngörüsü"), linewidth = 0.9, linetype = "dashed") +
  geom_line(data = df_fc_cmp, aes(x = Tarih, y = HamFC, color = "5. Ham SARIMA Öngörüsü"), linewidth = 0.8, linetype = "dotted") +
  geom_line(data = df_fc_cmp, aes(x = Tarih, y = ETSFC, color = "6. ETS(M,Ad,M) Öngörüsü"), linewidth = 0.8, linetype = "dotdash") +
  geom_vline(xintercept = son_t, linetype = "longdash", color = "#2c3e50", linewidth = 0.8) +
  scale_color_manual(
    values = c(
      "1. Eğitim Serisi (2024–2025)" = "#1b4f72",
      "2. Gerçek 2026 Test Verisi"   = "#27ae60",
      "3. Log-SARIMA Öngörüsü"       = "#c0392b",
      "4. Box-Cox SARIMA Öngörüsü"   = "#d35400",
      "5. Ham SARIMA Öngörüsü"       = "#7f8c8d",
      "6. ETS(M,Ad,M) Öngörüsü"      = "#8e44ad"
    ),
    name = NULL
  ) +
  scale_fill_manual(values = c("Log-SARIMA %95 Güven Aralığı" = "#e74c3c"), name = NULL) +
  scale_x_date(date_breaks = "2 months", date_labels = "%m-%Y", expand = expansion(mult = c(0.02, 0.03))) +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",")) +
  labs(
    title    = "2026 Gerçek Test Verisi Üzerinde Dönüşümlü SARIMA ve Referans Modellerin Karşılaştırması",
    subtitle = "Log-SARIMA çarpımsal büyüme dinamiği sayesinde diğer modellere kıyasla 2026 sıçramasına en yakın öngörüyü üretmektedir",
    x        = "Tarih",
    y        = "Yayınlanan Oyun Sayısı"
  ) +
  akademik_tema() +
  theme(axis.text.x = element_text(angle = 35, hjust = 1)) +
  guides(color = guide_legend(nrow = 2), fill = guide_legend(nrow = 1))
kaydet_png(p_s5, "d_sekil_05.png", 9.6, 5.4)

# 4. JSON ÇIKTISI
ay_11 <- c("Ocak", "Şubat", "Mart", "Nisan", "Mayıs", "Haziran",
           "Temmuz", "Ağustos", "Eylül", "Ekim", "Kasım")
df_tablo_2026 <- data.frame(
  donem     = paste(ay_11, "2026"),
  gercek    = round(y_test, 1),
  log_fc    = round(as.numeric(best_log$fc_obj$mean), 1),
  log_alt95 = round(pmax(as.numeric(best_log$fc_obj$lower[,1]), 0), 1),
  log_ust95 = round(as.numeric(best_log$fc_obj$upper[,1]), 1),
  bc_fc     = round(as.numeric(best_bc$fc_obj$mean), 1),
  ham_fc    = round(as.numeric(ref_sarima$fc_obj$mean), 1),
  ets_fc    = round(as.numeric(fc_ets$mean), 1)
)

rapor_json <- list(
  lambda_guerrero = round(lambda_guerrero, 4),
  lambda_loglik   = round(lambda_loglik, 4),
  log_adaylar     = lapply(log_res, function(x) x$ozet),
  bc_adaylar      = lapply(bc_res, function(x) x$ozet),
  best_log        = best_log$ozet,
  best_bc         = best_bc$ozet,
  ref_sarima      = ref_sarima$ozet,
  ref_ets         = ref_ets_ozet,
  toplam_gercek26 = round(sum(y_test), 1),
  karsilastirma26 = df_tablo_2026
)
write_json(rapor_json, file.path(scratch, "donusumlu_sarima.json"), pretty = TRUE, auto_unbox = TRUE)

cat("LAMBDA guerrero:", round(lambda_guerrero, 4), "loglik:", round(lambda_loglik, 4), "\n")
cat("BEST LOG:", best_log$ozet$model, "InRMSE:", best_log$ozet$rmse_in, "InMAPE:", best_log$ozet$mape_in,
    "TestRMSE:", best_log$ozet$test_rmse, "TestMAPE:", best_log$ozet$test_mape, "CI:", best_log$ozet$test_ci_n, "/11\n")
cat("BEST BC :", best_bc$ozet$model, "InRMSE:", best_bc$ozet$rmse_in, "InMAPE:", best_bc$ozet$mape_in,
    "TestRMSE:", best_bc$ozet$test_rmse, "TestMAPE:", best_bc$ozet$test_mape, "CI:", best_bc$ozet$test_ci_n, "/11\n")
cat("HAM SAR :", ref_sarima$ozet$model, "InRMSE:", ref_sarima$ozet$rmse_in, "TestRMSE:", ref_sarima$ozet$test_rmse, "TestMAPE:", ref_sarima$ozet$test_mape, "\n")
cat("REF ETS :", ref_ets_ozet$model, "InRMSE:", ref_ets_ozet$rmse_in, "TestRMSE:", ref_ets_ozet$test_rmse, "TestMAPE:", ref_ets_ozet$test_mape, "\n")
