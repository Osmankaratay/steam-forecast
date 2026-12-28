# ==============================================================================
# 1. PAKETLER
# ==============================================================================
# İlk kurulumda gerekirse aşağıdaki satırların başındaki # işaretini kaldırın:
# install.packages(c("haven", "ggplot2", "gghighlight", "ggrastr", "scales", "fpp2", "forecast", "portes", "DescTools"))

library(haven)
library(ggplot2)
library(gghighlight)
library(ggrastr)
library(scales)
library(fpp2)
library(forecast)
library(portes)
library(DescTools)
library(lmtest)
# ==============================================================================
# 2. YARDIMCI GRAFİK FONKSİYONLARI
# ==============================================================================

#Tahmin Serisi ile Gerçek Seri uyum grafiği çizimi
uyum_grafigi_ciz <- function(tarih, gercek, tahmin, baslik = "Tahmin ve Gerçek Seri Uyumu") {
  
  df <- data.frame(
    Tarih  = tarih,
    Gercek = as.numeric(gercek),
    Tahmin = as.numeric(tahmin)
  )
  
  ggplot(df, aes(x = Tarih)) +
    geom_line(aes(y = Gercek, color = "Gercek Seri"), linewidth = 0.85) +
    geom_line(aes(y = Tahmin, color = "Tahmin Serisi"), linewidth = 0.85) +
    scale_color_manual(values = c("Gercek Seri" = "#1b4f72", "Tahmin Serisi" = "#d35400"), name = NULL) +
    scale_x_date(date_breaks = "6 months", date_labels = "%m-%Y", expand = expansion(mult = c(0.015, 0.015))) +
    scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",")) +
    labs(
      title    = baslik,
      subtitle = "Gercek ve Tahmin Serisi Uyumu",
      x        = "Tarih",
      y        = "Yayinlanan Oyun Sayisi"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title       = element_text(face = "bold", size = 13),
      panel.grid.minor = element_blank(),
      axis.text.x      = element_text(angle = 45, hjust = 1),
      legend.position  = "top"
    )
}

# GENEL GÜVEN ARALIĞI GRAFİK FONKSİYONU
guven_araligi_ciz <- function(gercek_veri, alt_sinir, ust_sinir, date, alpha = 0.05, title = "Buraya başlık gelecek") {
  guven_yuzde <- round((1 - alpha) * 100)
  ana_baslik  <- paste0(title, " - %", guven_yuzde, " Güven Aralıkları")
  
  alt_df   <- as.data.frame(alt_sinir)
  ust_df   <- as.data.frame(ust_sinir)
  y_gercek <- as.numeric(gercek_veri)
  
  df <- data.frame(
    date   = date,
    gercek = y_gercek,
    alt_1  = as.numeric(alt_df[[1]]),
    ust_1  = as.numeric(ust_df[[1]]),
    alt_2  = as.numeric(alt_df[[ncol(alt_df)]]),
    ust_2  = as.numeric(ust_df[[ncol(ust_df)]])
  )
  
  ggplot(df, aes(x = date)) +
    geom_ribbon(aes(ymin = alt_1, ymax = ust_1, fill = "Aralık 1"), alpha = 0.25) +
    geom_line(aes(y = alt_1), color = "#4C78A8", linetype = "dashed", linewidth = 0.7) +
    geom_line(aes(y = ust_1), color = "#4C78A8", linetype = "dashed", linewidth = 0.7) +
    
    geom_ribbon(aes(ymin = alt_2, ymax = ust_2, fill = "Aralık 2"), alpha = 0.45) +
    geom_line(aes(y = alt_2), color = "#E45756", linetype = "dotted", linewidth = 0.8) +
    geom_line(aes(y = ust_2), color = "#E45756", linetype = "dotted", linewidth = 0.8) +
    
    geom_line(aes(y = gercek, color = "Gerçek Değer"), linewidth = 1.1) +
    scale_fill_manual(
      name = NULL,
      values = c("Aralık 1" = "#4C78A8", "Aralık 2" = "#E45756")
    ) +
    scale_color_manual(
      name = NULL,
      values = c("Gerçek Değer" = "#111111")
    ) +
    labs(
      title = ana_baslik,
      x = "Tarih",
      y = "Değer"
    ) +
    theme_minimal()
}

# Box-Ljung p değerlerinin grafik gösterimi
ljung_box_ciz <- function(hata_serisi, max_lag= 42, fitdf_= 0, title_ = ""){
  
  pvalues <- LjungBox(hata_serisi, lags = 1:max_lag, fitdf = fitdf_)
  
  # Çıktı matris çıktısı haline getirilir
  df_pvalues <- as.data.frame(pvalues)
  colnames(df_pvalues) <- c("Lag", "Statistic", "df", "p_value")
  
  # Sade ve net ggplot2 grafiği
  ggplot(df_pvalues, aes(x = Lag, y = p_value)) +
    geom_line(color = "#1b4f72", linewidth = 0.8, alpha = 0.6) +
    geom_point(aes(color = p_value > 0.05), size = 3) +
    geom_hline(yintercept = 0.05, linetype = "dashed", color = "#c0392b", linewidth = 0.9) +
    scale_color_manual(
      values = c("TRUE" = "#1b4f72", "FALSE" = "#c0392b"),
      labels = c("TRUE" = "p > 0.05 (Ak Gurultu)", "FALSE" = "p <= 0.05 (Anlamli)"),
      name = "Durum"
    ) +
    scale_x_continuous(breaks = seq(0, max_lag, by = 3)) +
    scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.1)) +
    labs(
      title = paste0(title_, " - Ljung-Box p-Degerleri (", as.character(max_lag), " Gecikme)"),
      subtitle = "Kirmizi kesikli cizgi: alpha = 0.05 anlamlilik esigi",
      x = "Gecikme (Lag)",
      y = "p-Degeri"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      legend.position = "top"
    )
}

#Alt ve üst sınırın bulunması
boundries <- function(gercek, tahmin, alpha=0.05){
  total <- length(tahmin)
  t <- 1: total
  t_student <- abs(qt(alpha/2,total-1))
  
  #HKO hesaplama
  HKO <- sum((gercek-tahmin)^2)/total
  sqrt_HKO <- HKO ^(1/2)
  
  #Düzeltme Terimi hesaplama
  sd_t <- sum(t^2) - (sum(t)^2 /total)
  Dt_base <- 1 + (1/total) + ((t-round(total/2)^2)/sd_t)
  Dt <- Dt_base ^(1/2)
  
  lb <- tahmin - (t_student * sqrt_HKO * Dt)
  ub <- tahmin + (t_student * sqrt_HKO * Dt)
  df <- data.frame(
    lower_bound = lb,
    upper_bound = ub)
  return(df)
  
}

#Steam üzerinden SteamSPY ile ulaşmış olduğumuz verileri SteamRGD (Steam Released Game Data)
#R programına tanıtalım
{
raw_months <- read.csv("monthly.csv")
stopifnot(nrow(raw_months) == 143)
SteamRGD <- data.frame(steam_games = raw_months$actual, year = as.integer(substr(raw_months$month,1,4)), month = as.integer(substr(raw_months$month,6,7)))[1:138, ]

SteamRGD_count <- ts(SteamRGD[[1]], start = c(2015, 1), frequency = 12)
dates <- as.Date(
  paste(SteamRGD[[2]], SteamRGD[[3]], "01", sep = "-"),
  format = "%Y-%m-%d"
)
}

#Veriyi daha iyi tanıyabilmek için grafiğini çizdirelim
{
ggplot(data = SteamRGD, aes(x = dates, y = steam_games)) +
  # Ana zaman serisi çizgisi
  geom_line(color = "#1b4f72", linewidth = 0.85) +
  # 138 noktadan tamamanı bozmadan küçük noktalarla belirginleştirir
  geom_point(color = "#2e86c1", size = 2, alpha = 0.5) +
  ## 6 aylık periyotlar ve Ay-yıl etiketi
  scale_x_date(
    date_breaks = "6 months",
    date_labels = "%m-%Y",
    expand = expansion(mult = c(0.02, 0.02))
  ) +
  # Y eksenindeki sayıları binlik ayraçla formatla
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",")) +
  labs(
    title = "Steam Aylık Yayınlanan Oyun Grafiği",
    subtitle = "Toplam 138 Gözlem",
    x = "Tarih",
    y = "Yayınlanan Oyun Sayısı"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14, color = "#17202a"),
    plot.subtitle = element_text(color = "grey40", margin = margin(b = 10)),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
  }

#Verideki trend ve Mevsimsellik analizleri için ACF ve PACF grafikleri çizimi
{
Acf(SteamRGD_count,lag.max = 42,  ylim=c(-1,1), lwd=3)
Pacf(SteamRGD_count,lag.max = 42,  ylim=c(-1,1), lwd=3)

#ilk gecikme alımı sayesinde verileri trentten arındırma
SteamRGD_count_lag1 <- diff(SteamRGD_count, lag = 1)
Acf(SteamRGD_count_lag1,lag.max = 42,  ylim=c(-1,1), lwd=3)
Pacf(SteamRGD_count_lag1,lag.max = 42,  ylim=c(-1,1), lwd=3)

#12'lik döngüye sahip olduğu belirlenen verideki mevsimsellikten arındırma işlemi
SteamRGD_count_lag1_s1 <- diff(SteamRGD_count_lag1, lag=12)
Acf(SteamRGD_count_lag1_s1,lag.max = 42,  ylim=c(-1,1), lwd=3)
Pacf(SteamRGD_count_lag1_s1,lag.max = 42,  ylim=c(-1,1), lwd=3)

}
#Seride 1 trend ve 1 mevsimsellik gecikmesi alındığında durağanlaşmıştır. Analize uygundur.

#Toplamsal Ayrıştırma ve Çarpımsal Ayrıştırma Yöntemleri Aracılığı ile Ayrıştırma Analizleri

{
  #Toplamsal Ayrıştırma Yöntemi (TAY)
  {
  #merkezsel Hareketli Ortalama Hesabı
  SteamRGD_count_TAY <- ma(SteamRGD_count, order = 12, centre = TRUE)

  #mevsimsel Farkı bulma
  SteamRGD_count_TAY_mevsimsel <- SteamRGD_count - SteamRGD_count_TAY
  
  #donemsel ortalama bulma
  TAY_donemort<-t(matrix(data=SteamRGD_count_TAY_mevsimsel, nrow = 3))
  
  colMeans(TAY_donemort, na.rm = T)  #her bir periyottaki donemlerin ortalamasi
  sum(colMeans(TAY_donemort, na.rm = T))  #donem ortalamalari toplami
  mean(colMeans(TAY_donemort, na.rm = T)) #donem ortalamalari ortalamasi
  
  #mevsimsel endeks degerlerinin bulunusu
  TAY_endeks<- colMeans(TAY_donemort, na.rm = T)-mean(colMeans(TAY_donemort, na.rm = T))
  
  #endeks degerlerini seri boyunca yazdirma islemi
  TAY_indeks<-  matrix(data = TAY_endeks, nrow = 138)
  
  #trent bileseni bulunması, hata terimiyle beraber
  TAY_trenthata<- SteamRGD_count - TAY_indeks
  
  #seriyi hatadan arindirmak icin trenthata serisine dogrusal regresyon islemi uygulanir.
  TAY_trent<-tslm(TAY_trenthata~trend)
  summary(TAY_trent)
  

  TAY_tahmin <- TAY_indeks+TAY_trent[["fitted.values"]] #tahmin serisinin bulunması
  
  TAY_hata <- SteamRGD_count - TAY_tahmin #Hata serisinin bulunması
  
  #Gerçek serisi ile Tahmin Serisi ile Alt ve Üst sınır uyumu
  uyum_grafigi_ciz(dates, SteamRGD_count, TAY_tahmin)
  
  #Thiel's U istatistiği
  TheilU(SteamRGD_count, TAY_tahmin, type = 1)
  
  #Alt sınır ve Üst sınır bulma
  TAY_guven_sinir <- boundries(SteamRGD_count, TAY_tahmin)
  guven_araligi_ciz(SteamRGD_count, TAY_guven_sinir[1], TAY_guven_sinir[2], date = dates, title = "Toplamsal Ayrıştırma Yöntemi Tahminin")
  
  #Hata serisinin Akgürültü olup olmadığı denetlenmesi için ACF ve PACF grafiği çizilir
  Acf(TAY_hata,main="Hata", lag.max = 42,  ylim=c(-1,1), lwd=3)
  Pacf(TAY_hata,main="Hata",lag.max = 42, ylim=c(-1,1), lwd=3)
  
  ljung_box_ciz(TAY_hata, max_lag = 42, fitdf_ = 0, title_ = "Toplamsal Ayrıştırma Yöntemi Box-Ljung p-değerleri grafiği")
  
  }
  #Akgürültü olma şartı sağlanmadığı için ileri bir araştırmaya gerek olmadan Çarpımsal Ayrıştırma Yöntemi;
  #Zaman serisi için uygun bir model oluşturamamıştır.
  
  #Çarpımsal Ayrıştırma Yöntemi (CAY)
  {
    #Mevsimsel Birleşimin bulunması
    CAY_seasonal <- SteamRGD_count / SteamRGD_count_TAY
    
    #Dönem Ortalamalarının bulunması
    CAY_ort<-t(matrix(data=CAY_seasonal, nrow = 6, ncol=23))
    colMeans(CAY_ort, na.rm = T)
    
    #toplam
    sum(colMeans(CAY_ort, na.rm = T))
    
    #ortalamalarin ortalamasi
    mean(colMeans(CAY_ort, na.rm = T))
    
    #mevsimsel endeks degerlerinin bulunusu
    CAY_endeks<- colMeans(CAY_ort, na.rm = T)/mean(colMeans(CAY_ort, na.rm = T))
    
    #endeks degerlerini seri boyunca yazdirma islemi
    CAY_indeks<-  matrix(data = CAY_endeks, nrow = 138)
    
    #Trent serisinin bulunması(hatalar mevcut)
    CAY_trenthata<- SteamRGD_count/CAY_indeks
    
    #lineer regresyon ile hatadan arındırma
    CAY_trent <- tslm(CAY_trenthata~trend)
    summary(CAY_trent)
    
    #tahmin serisinin bulunması
    CAY_tahmin <- CAY_indeks * CAY_trent[["fitted.values"]]
    
    #Thiel's U istatistiği
    TheilU(SteamRGD_count, CAY_tahmin, type = 1)
    
    #Gerçek serisi ile Tahmin Serisi ile Alt ve Üst sınır uyumu
    uyum_grafigi_ciz(dates, SteamRGD_count, CAY_tahmin)
    
    #Alt sınır ve Üst sınır bulma
    CAY_guven_sinir <- boundries(SteamRGD_count, CAY_tahmin)
    guven_araligi_ciz(SteamRGD_count, CAY_guven_sinir[1], CAY_guven_sinir[2], date = dates, title = "Çarpımsal Ayrıştırma Yöntemi Tahminin")
    
    #Hata serisinin bulunması
    CAY_hata <- SteamRGD_count - CAY_tahmin
    
    #Hata serisinin akgürültü olup olmadığının incelenmesi
    Acf(CAY_hata,main="Hata", lag.max = 42,  ylim=c(-1,1), lwd=3)
    Pacf(CAY_hata,main="Hata",lag.max = 42, ylim=c(-1,1), lwd=3)
    ljung_box_ciz(CAY_hata, max_lag = 120, fitdf_ = 0, title_ = "Çarpımsal Ayrıştırma Yöntemi Box-Ljung p-değerleri grafiği")
    
  }
  #Akgürültü olma şartı sağlanmadığı için ileri bir araştırmaya gerek olmadan Çarpımsal Ayrıştırma Yöntemi;
  #Zaman serisi için uygun bir model oluşturamamıştır.
  }

#Serimizde Mevsimsellik olduğu için, sadece mevsimsel serilerde Regresyon analizine uygundur.

#Regresyon Analizi
{
  #öncelikle bir t serisi oluşturulu
  t <- 1: 138
  
  #periyod 12 olarak belirtildiği için s/2 değerinden seri değeri 6 defaya kadar gitmektedir
  
  #Toplamsal Regresyon modeli
  {
  #birinci seviye
  sin_1 <- sin(2*pi*t/12)
  cos_1 <- cos(2*pi*t/12)
  
  Reg_TopModel_Step1 <- lm(SteamRGD_count ~ t + sin_1  + cos_1)
  summary(Reg_TopModel_Step1)
  
  Reg_TopModel_Step1_tahmin <- Reg_TopModel_Step1[["fitted.values"]]
  #Gerçek Seri ile Tahmin Serisi Uyumu
  uyum_grafigi_ciz(tarih = dates, SteamRGD_count, Reg_TopModel_Step1_tahmin, baslik = "Toplamsal REgresyon Modeli Tahmin-Gerçek Seri Uyum grafiği")
  
  #%95 güven aralığında Alt ve Üst Sınırları ile Gerçek Seri Uyumu
  Reg_TopModel_Step1_sinir <- predict(Reg_TopModel_Step1, interval = "confidence")
  Reg_TopModel_Step1_as <- Reg_TopModel_Step1_sinir[,2]
  Reg_TopModel_Step1_us <- Reg_TopModel_Step1_sinir[,3]
  
  guven_araligi_ciz(SteamRGD_count, Reg_TopModel_Step1_as, Reg_TopModel_Step1_us, date= dates, title = "Toplamsal Regresyon Modeli")
  
  #Hata serisinin, ACF ve PACF grafikleri ile Box-Jenkins p değerlerinin grafiği
  Reg_TopModel_Step1_hata <- Reg_TopModel_Step1[["residuals"]]
  Acf(Reg_TopModel_Step1_hata,main="Hata", lag.max = 42,  ylim=c(-1,1), lwd=3)
  Pacf(Reg_TopModel_Step1_hata,main="Hata",lag.max = 42, ylim=c(-1,1), lwd=3)
  ljung_box_ciz(Reg_TopModel_Step1_hata, max_lag = 120, fitdf_ = 0, title_ = "Toplamsal Regresyon Yöntemi Box-Ljung p-değerleri grafiği")
  
  }
  # Regresyon modelinde ilk adımda birinci harmonikler %05 güven düzeyinde anlamlı olmadığı için
  # Mevsimsel Toplamsal Regresyon modeli, bu zaman serisi için uygun model üretmemektedir.

  #Çarpımsal Regresyon Modeli
  {
    s1 <- t * sin(2*pi*t/12)
    c1 <- t * cos(2*pi*t/12)
    
    Reg_CarModel_Step1 <- lm(SteamRGD_count ~ t + s1  + c1)
    summary(Reg_CarModel_Step1)
    
    Reg_CarModel_Step1_tahmin <- Reg_CarModel_Step1[["fitted.values"]]
    #Gerçek Seri ile Tahmin Serisi Uyumu
    uyum_grafigi_ciz(tarih = dates, SteamRGD_count, Reg_CarModel_Step1_tahmin, baslik = "Toplamsal REgresyon Modeli Tahmin-Gerçek Seri Uyum grafiği")
    
    #%95 güven aralığında Alt ve Üst Sınırları ile Gerçek Seri Uyumu
    Reg_CarModel_Step1_sinir <- predict(Reg_CarModel_Step1, interval = "confidence")
    Reg_CarModel_Step1_as <- Reg_CarModel_Step1_sinir[,2]
    Reg_CarModel_Step1_us <- Reg_CarModel_Step1_sinir[,3]
    
    guven_araligi_ciz(SteamRGD_count, Reg_CarModel_Step1_as, Reg_CarModel_Step1_us, date= dates, title = "Çarpımsal Regresyon Modeli")
    
    #Hata serisinin, ACF ve PACF grafikleri ile Box-Jenkins p değerlerinin grafiği
    Reg_CarModel_Step1_hata <- Reg_CarModel_Step1[["residuals"]]
    Acf(Reg_CarModel_Step1_hata,main="Hata", lag.max = 42,  ylim=c(-1,1), lwd=3)
    Pacf(Reg_CarModel_Step1_hata,main="Hata",lag.max = 42, ylim=c(-1,1), lwd=3)
    ljung_box_ciz(Reg_CarModel_Step1_hata, max_lag = 120, fitdf_ = 0, title_ = "Çarpımsal Regresyon Yöntemi Box-Ljung p-değerleri grafiği")
    
  }
  # Regresyon modelinde ilk adımda birinci harmonikler %05 güven düzeyinde anlamlı olmadığı için
  # Mevsimsel Çarpımsal Regresyon modeli, bu zaman serisi için uygun model üretmemektedir.
  
}

#Üstel Düzleştirme Yöntemleri

  #Basit Üstel Düzleştirme Yöntemi ve Holt Üstel Düzleştirme Yöntemi bu sride var olan 
  #hem mevsimsel hem de trentten dolayı uygun değildir
  
  #Winters Üstel Düzleştirme Yöntemi
  {
    #Toplamsa Winters Üstel Düzleştirme Yöntemi
    {
      Winters_Top <- ets(SteamRGD_count, model = "AAA")
      summary(Winters_Top)  #BIC= 1870.212
      Winters_Top

      #Tahmin serisi ile Gerçek seri arasındaki uyum
      uyum_grafigi_ciz(dates, SteamRGD_count, Winters_Top[["fitted"]], "Winter's Toplamsal Üstel Düzleştirme Yönteminde Tahmin ve Gerçek Seri Arasındaki Uyum")
      
      #%95 güven aralığında uyum incelenmesi
      
      Winters_Top_as <- pmax(Winters_Top[["fitted"]] - (qnorm(0.975) * sqrt(Winters_Top$sigma2)),0)
      Winters_Top_us <- Winters_Top[["fitted"]] + (qnorm(0.975) * sqrt(Winters_Top$sigma2))
      
      guven_araligi_ciz(SteamRGD_count, Winters_Top_as, Winters_Top_us, dates, title = "Holt-Winters Toplamsal Üstel Düzleştirme Yöntemi")
      
      #hata serisini bulmak için
      Winters_Top_hata <- residuals(Winters_Top)
      Acf(Winters_Top_hata,main="Hata", lag.max = 42,  ylim=c(-1,1), lwd=3)
      Pacf(Winters_Top_hata,main="Hata",lag.max = 42, ylim=c(-1,1), lwd=3)
      ljung_box_ciz(Winters_Top_hata, max_lag =42, fitdf_ = 0,title_ = "Holt-Winters Toplamsal Üstel Düzleştirme Yöntemi")
    }
    #katsayıların 0 ve 1 arasında olması ve Hata serisinin akgürültü olması sebebiyle model uygundur.
    
    #Çarpımsal Winters Üstel Düzleştirme Yöntemi
    {
      Winters_Car <- ets(SteamRGD_count, model = "MAM")
      summary(Winters_Car)  #BIC= 1825.422
      
      Winters_Car
      
      uyum_grafigi_ciz(tarih = dates, gercek= SteamRGD_count, tahmin= Winters_Car$fitted, baslik= "Çarpımsal Holt-Winters Üstel Düzleştirme Yöntemi Uyum Grafiği")
      #%95 güven aralığında uyum incelenmesi
      Winters_Car_as <- pmax(Winters_Car[["fitted"]] - Winters_Car[["fitted"]]*(qnorm(0.975) * sqrt(Winters_Car$sigma2)))
      Winters_Car_us <- Winters_Car[["fitted"]] + Winters_Car[["fitted"]]*(qnorm(0.975) * sqrt(Winters_Car$sigma2))
      
      guven_araligi_ciz(SteamRGD_count, Winters_Car_as, Winters_Car_us, dates, title = "Holt-Winters Çarpımsal Üstel Düzleştirme Yöntemi")
      
      #hata serisini bulmak için
      Winters_Car_hata <- residuals(Winters_Car)
      Acf(Winters_Car_hata,main="Hata", lag.max = 42,  ylim=c(-1,1), lwd=3)
      Pacf(Winters_Car_hata,main="Hata",lag.max = 42, ylim=c(-1,1), lwd=3)
      
      ljung_box_ciz(Winters_Car_hata, max_lag =42, fitdf_ = 0,title_ = "Winter's Çarpımsal Üstel Düzleştirme Yöntemi")
    }
    #katsayıların 0 ve 1 arasında olması ve Hata serisinin akgürültü olması sebebiyle model uygundur.

  }
  
  #SARIMA model denemeleri
  #ACF grafiği ani azalıp, PACF grafiği yavaş azaldığı için öncelikle SMA (seasonal moving avarage) denemesi ile başlayacağız
  # qmax = 1 pmax = 3 olacaktır
  
## MA ve SMA modelleri denemesi

  #ARIMA (0,1,1)(0,1,3)12
  Steam_SARIMA_01_03 <- Arima(SteamRGD_count, order = c(0,1,1), seasonal = c(0,1,3), include.constant = TRUE)
  summary(Steam_SARIMA_01_03)
  coeftest(Steam_SARIMA_01_03)
  #Q2 ve Q3 anlamsız çıktığı için model geçersiz
  
  #ARIMA (0,1,1)(0,1,2)12
  Steam_SARIMA_01_02 <- Arima(SteamRGD_count, order = c(0,1,1), seasonal = c(0,1,2), include.constant = TRUE)
  summary(Steam_SARIMA_01_02)
  coeftest(Steam_SARIMA_01_02)
  #Q2 anlamsız çıktığı için Q1 model geçersiz
  
  #ARIMA (0,1,1)(0,1,1)12                                                               #MODEL UYGUN
  Steam_SARIMA_01_01 <- Arima(SteamRGD_count, order = c(0,1,1), seasonal = c(0,1,1), include.constant = TRUE)
  summary(Steam_SARIMA_01_01)
  coeftest(Steam_SARIMA_01_01)  #TÜM DEĞERLER ANLAMLI OLDUĞU İÇİN MODEL UYGUNDUR    BIC= 1544.39 AIC= 1525.91
  
## MA ve SAR modelleri denemesi
  
  #ARIMA (0,1,1)(3,1,0)12
  Steam_SARIMA_01_30 <- Arima(SteamRGD_count, order = c(0,1,1), seasonal = c(3,1,0), include.constant = TRUE)
  summary(Steam_SARIMA_01_30)
  coeftest(Steam_SARIMA_01_30)
  #P3 anlamsız çıktığı için model geçersiz
  
  #ARIMA (0,1,1)(2,1,0)12                                                               #MODEL UYGUNDUR
  Steam_SARIMA_01_20 <- Arima(SteamRGD_count, order = c(0,1,1), seasonal = c(2,1,0), include.constant = TRUE)
  summary(Steam_SARIMA_01_20)
  coeftest(Steam_SARIMA_01_20)  #TÜM DEĞERLER ANLAMLI OLDUĞU İÇİN MODEL UYGUNDUR    BIC= 1546.54 AIC= 1535.22

## MA ve ARMA modelleri KArşılaştırması
  
  #ARIMA (0,1,1)(3,1,3)12
  Steam_SARIMA_01_33 <- Arima(SteamRGD_count, order = c(0,1,1), seasonal = c(3,1,3), include.constant = TRUE)
  summary(Steam_SARIMA_01_33)
  coeftest(Steam_SARIMA_01_33)
  #Hiçbir mevsimsel parametre anlamlı olmadığı için Model geçersizdir
  
  #ARIMA (0,1,1)(3,1,2)12
  Steam_SARIMA_01_32 <- Arima(SteamRGD_count, order = c(0,1,1), seasonal = c(3,1,2), include.constant = TRUE)
  summary(Steam_SARIMA_01_32)
  coeftest(Steam_SARIMA_01_32)
  #Hiçbir mevsimsel parametre anlamlı olmadığı için Model geçersizdir
  
  #ARIMA (0,1,1)(2,1,2)12
  Steam_SARIMA_01_22 <- Arima(SteamRGD_count, order = c(0,1,1), seasonal = c(2,1,2), include.constant = TRUE)
  summary(Steam_SARIMA_01_22)
  coeftest(Steam_SARIMA_01_22)
  #Hiçbir mevsimsel parametre anlamlı olmadığı için Model geçersizdir
  
  #ARIMA (0,1,1)(2,1,1)12
  Steam_SARIMA_01_21 <- Arima(SteamRGD_count, order = c(0,1,1), seasonal = c(2,1,1), include.constant = TRUE)
  summary(Steam_SARIMA_01_21)
  coeftest(Steam_SARIMA_01_21)
  #Hiçbir mevsimsel parametre anlamlı olmadığı için Model geçersizdir
  
  #ARIMA (0,1,1)(1,1,1)12
  Steam_SARIMA_01_11 <- Arima(SteamRGD_count, order = c(0,1,1), seasonal = c(1,1,1), include.constant = TRUE)
  summary(Steam_SARIMA_01_11)
  coeftest(Steam_SARIMA_01_11)
  #P1 değeri anlamsız olduğu için Model geçrsizdir
  
##AR ve SMA modelleri denemesi
  
  #ARIMA (3,1,0)(0,1,3)
  Steam_SARIMA_30_03 <- Arima(SteamRGD_count, order = c(3,1,0), seasonal = c(0,1,3), include.constant = TRUE)
  summary(Steam_SARIMA_30_03)
  coeftest(Steam_SARIMA_30_03)
  #p3 Q3 ve Q2 Anlamsız olduğu için model geçersizdir
  
  #ARIMA (2,1,0)(0,1,3)
  Steam_SARIMA_20_03 <- Arima(SteamRGD_count, order = c(2,1,0), seasonal = c(0,1,3), include.constant = TRUE)
  summary(Steam_SARIMA_20_03)
  coeftest(Steam_SARIMA_20_03)
  #Q1 ve Q2 anlamsız olduğu için model geçersizdir
  
  #ARIMA (2,1,0)(0,1,2)
  Steam_SARIMA_20_02 <- Arima(SteamRGD_count, order = c(2,1,0), seasonal = c(0,1,2), include.constant = TRUE)
  summary(Steam_SARIMA_20_02)
  coeftest(Steam_SARIMA_20_02)
  #Q2 anlamsız olduğu için model geçersizdir
  
  #ARIMA (2,1,0)(0,1,1)                                                                 #MODEL UYGUNDUR                                                        
  Steam_SARIMA_20_01 <- Arima(SteamRGD_count, order = c(2,1,0), seasonal = c(0,1,1), include.constant = TRUE)
  summary(Steam_SARIMA_20_01)
  coeftest(Steam_SARIMA_20_01)  #TÜM DEĞERLER ANLAMLI OLDUĞU İÇİN MODEL UYGUNDUR BIC= 1548.39 AIC= 1537.08
  
##AR ve SAR modelleri denemesi
  
  #ARIMA (3,1,0)(3,1,0)                                                                                                                       
  Steam_SARIMA_30_30 <- Arima(SteamRGD_count, order = c(3,1,0), seasonal = c(3,1,0), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_30_30)
  coeftest(Steam_SARIMA_30_30)
  
  ##ARIMA (2,1,0)(3,1,0)                                                                                                                       
  Steam_SARIMA_20_30 <- Arima(SteamRGD_count, order = c(2,1,0), seasonal = c(3,1,0), include.constant = TRUE)
  summary(Steam_SARIMA_20_30)
  coeftest(Steam_SARIMA_20_30)
  #P3 değeri anlamsız çıktığı için model geçersizdir
  
  ##ARIMA (2,1,0)(2,1,0)                                                                #MODEL UYGUNDUR                                                                                                                       
  Steam_SARIMA_20_20 <- Arima(SteamRGD_count, order = c(2,1,0), seasonal = c(2,1,0), include.constant = TRUE)
  summary(Steam_SARIMA_20_20)
  coeftest(Steam_SARIMA_20_20)  #TÜM DEĞERLER ANLAMLI OLDUĞU İÇİN MODEL UYGUNDUR BIC= 1548.39 AIC= 1535.83
  
##AR VE SARMA modelleri denemesi
  #ARIMA (3,1,0)(3,1,3)                                                                                                                       
  Steam_SARIMA_30_33 <- Arima(SteamRGD_count, order = c(3,1,0), seasonal = c(3,1,3), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_30_33)
  coeftest(Steam_SARIMA_30_33)
  
  #ARIMA (2,1,0)(3,1,3)                                                                                                                       
  Steam_SARIMA_20_33 <- Arima(SteamRGD_count, order = c(2,1,0), seasonal = c(3,1,3), include.constant = TRUE)
  summary(Steam_SARIMA_20_33)
  coeftest(Steam_SARIMA_20_33)
  #Hiçbir mevsimsel parametre anlamlı olmadığı için Model geçersizdir
  
  #ARIMA (2,1,0)(3,1,2)                                                                                                                       
  Steam_SARIMA_20_32 <- Arima(SteamRGD_count, order = c(2,1,0), seasonal = c(3,1,2), include.constant = TRUE)
  summary(Steam_SARIMA_20_32)
  coeftest(Steam_SARIMA_20_32)
  #Hiçbir mevsimsel parametre anlamlı olmadığı için Model geçersizdir
  
  #ARIMA (2,1,0)(2,1,2)                                                                                                                       
  Steam_SARIMA_20_22 <- Arima(SteamRGD_count, order = c(2,1,0), seasonal = c(2,1,2), include.constant = TRUE)
  summary(Steam_SARIMA_20_22)
  coeftest(Steam_SARIMA_20_22)
  #Hiçbir mevsimsel parametre anlamlı olmadığı için Model geçersizdir
  
  #ARIMA (2,1,0)(2,1,1)                                                                                                                       
  Steam_SARIMA_20_21 <- Arima(SteamRGD_count, order = c(2,1,0), seasonal = c(2,1,1), include.constant = TRUE)
  summary(Steam_SARIMA_20_21)
  coeftest(Steam_SARIMA_20_21)
  #P1 ve Q1 anlmasız olduğu için model geçersizdir
  
  #ARIMA (2,1,0)(1,1,1)                                                                                                                       
  Steam_SARIMA_20_11 <- Arima(SteamRGD_count, order = c(2,1,0), seasonal = c(1,1,1), include.constant = TRUE)
  summary(Steam_SARIMA_20_11)
  coeftest(Steam_SARIMA_20_11)
  #P1 anlamsız olduğu için model geçersizdir
  
#ARMA ve SAR denemeleri
  
  #ARIMA (3,1,1)(3,1,0)                                                                                                                       
  Steam_SARIMA_31_30 <- Arima(SteamRGD_count, order = c(3,1,1), seasonal = c(3,1,0), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_31_30)
  coeftest(Steam_SARIMA_31_30)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (3,1,1)(2,1,0)                                                                                                                       
  Steam_SARIMA_31_20 <- Arima(SteamRGD_count, order = c(3,1,1), seasonal = c(2,1,0), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_31_20)
  coeftest(Steam_SARIMA_31_20)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (2,1,1)(2,1,0)                                                                                                                       
  Steam_SARIMA_21_20 <- Arima(SteamRGD_count, order = c(2,1,1), seasonal = c(2,1,0), include.constant = TRUE)
  summary(Steam_SARIMA_21_20)
  coeftest(Steam_SARIMA_21_20)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (1,1,1)(2,1,0)                                                                                                                       
  Steam_SARIMA_11_20 <- Arima(SteamRGD_count, order = c(1,1,1), seasonal = c(2,1,0), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_11_20)
  coeftest(Steam_SARIMA_11_20)
  #Anlamsız değerlerden dolayı model geçersizdir
  
##ARMA ve SMA denemeleri
  
  #ARIMA (3,1,1)(0,1,3)                                                                                                                       
  Steam_SARIMA_31_03 <- Arima(SteamRGD_count, order = c(3,1,1), seasonal = c(0,1,3), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_31_03)
  coeftest(Steam_SARIMA_31_03)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (3,1,1)(0,1,2)                                                                                                                       
  Steam_SARIMA_31_02 <- Arima(SteamRGD_count, order = c(3,1,1), seasonal = c(0,1,2), include.constant = TRUE)
  summary(Steam_SARIMA_31_02)
  coeftest(Steam_SARIMA_31_02)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (2,1,1)(0,1,2)                                                                                                                       
  Steam_SARIMA_21_02 <- Arima(SteamRGD_count, order = c(2,1,1), seasonal = c(0,1,2), include.constant = TRUE)
  summary(Steam_SARIMA_21_02)
  coeftest(Steam_SARIMA_21_02)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (2,1,1)(0,1,1)                                                                                                                       
  Steam_SARIMA_21_01 <- Arima(SteamRGD_count, order = c(2,1,1), seasonal = c(0,1,1), include.constant = TRUE)
  summary(Steam_SARIMA_21_01)
  coeftest(Steam_SARIMA_21_01)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (1,1,1)(0,1,1)                                                                                                                       
  Steam_SARIMA_11_01 <- Arima(SteamRGD_count, order = c(1,1,1), seasonal = c(0,1,1), include.constant = TRUE)
  summary(Steam_SARIMA_11_01)
  coeftest(Steam_SARIMA_11_01)
  #Anlamsız değerlerden dolayı model geçersizdir
  
##ARMA ve SAR denemeleri
  
  #ARIMA (3,1,1)(3,1,0)                                                                                                                       
  Steam_SARIMA_31_30 <- Arima(SteamRGD_count, order = c(3,1,1), seasonal = c(3,1,0), include.constant = TRUE)
  summary(Steam_SARIMA_31_30)
  coeftest(Steam_SARIMA_31_30)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (3,1,1)(2,1,0)  **                                                                                                                     
  Steam_SARIMA_31_20 <- Arima(SteamRGD_count, order = c(3,1,1), seasonal = c(2,1,0), include.constant = TRUE)
  summary(Steam_SARIMA_31_20)
  coeftest(Steam_SARIMA_31_20)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (2,1,1)(2,1,0)                                                                                                                       
  Steam_SARIMA_21_20 <- Arima(SteamRGD_count, order = c(2,1,1), seasonal = c(2,1,0), include.constant = TRUE)
  summary(Steam_SARIMA_21_20)
  coeftest(Steam_SARIMA_21_20)
  #Anlamsız değerlerden dolayı model geçersizdir 
  #(mevismsel kısımlar anlamlı olduğu için bir sonraki adımda trend adımında indiriyoruz)
  
  #ARIMA (1,1,1)(2,1,0)                                                                                                                       
  Steam_SARIMA_11_20 <- Arima(SteamRGD_count, order = c(1,1,1), seasonal = c(2,1,0), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_11_20)
  coeftest(Steam_SARIMA_11_20)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (1,1,1)(1,1,0)                                                                                                                       
  Steam_SARIMA_11_10 <- Arima(SteamRGD_count, order = c(1,1,1), seasonal = c(1,1,0), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_11_10)
  coeftest(Steam_SARIMA_11_10)
  #Anlamsız değerlerden dolayı model geçersizdir
  

## ARMA ve SARMA modelleri denemesi
  
  #ARIMA (3,1,1)(3,1,3)                                                                                                                       
  Steam_SARIMA_31_33 <- Arima(SteamRGD_count, order = c(3,1,1), seasonal = c(3,1,3), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_31_33)
  coeftest(Steam_SARIMA_31_33)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (2,1,1)(3,1,3)                                                                                                                       
  Steam_SARIMA_21_33 <- Arima(SteamRGD_count, order = c(2,1,1), seasonal = c(3,1,3), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_21_33)
  coeftest(Steam_SARIMA_21_33)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (3,1,1)(3,1,2)                                                                                                                       
  Steam_SARIMA_31_32 <- Arima(SteamRGD_count, order = c(3,1,1), seasonal = c(3,1,2), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_31_32)
  coeftest(Steam_SARIMA_31_32)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (3,1,1)(2,1,3)                                                                                                                       
  Steam_SARIMA_31_23 <- Arima(SteamRGD_count, order = c(3,1,1), seasonal = c(2,1,3), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_31_23)
  coeftest(Steam_SARIMA_31_23)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (3,1,1)(2,1,2)                                                                                                                       
  Steam_SARIMA_31_22 <- Arima(SteamRGD_count, order = c(3,1,1), seasonal = c(2,1,2), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_31_22)
  coeftest(Steam_SARIMA_31_22)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (2,1,1)(2,1,2)                                                                                                                       
  Steam_SARIMA_21_22 <- Arima(SteamRGD_count, order = c(2,1,1), seasonal = c(2,1,2), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_21_22)
  coeftest(Steam_SARIMA_21_22)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (2,1,1)(2,1,1)                                                                                                                       
  Steam_SARIMA_21_21 <- Arima(SteamRGD_count, order = c(2,1,1), seasonal = c(2,1,1), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_21_21)
  coeftest(Steam_SARIMA_21_21)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (2,1,1)(1,1,2)                                                                                                                       
  Steam_SARIMA_21_12 <- Arima(SteamRGD_count, order = c(2,1,1), seasonal = c(1,1,2), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_21_12)
  coeftest(Steam_SARIMA_21_12)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (1,1,1)(2,1,2)                                                                                                                       
  Steam_SARIMA_11_22 <- Arima(SteamRGD_count, order = c(1,1,1), seasonal = c(2,1,2), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_11_22)
  coeftest(Steam_SARIMA_11_22)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (2,1,1)(1,1,1)                                                                                                                       
  Steam_SARIMA_21_11 <- Arima(SteamRGD_count, order = c(2,1,1), seasonal = c(1,1,1), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_21_11)
  coeftest(Steam_SARIMA_21_11)
  #Anlamsız değerlerden dolayı model geçersizdir
  
  #ARIMA (1,1,1)(1,1,1)                                                                                                                       
  Steam_SARIMA_11_11 <- Arima(SteamRGD_count, order = c(1,1,1), seasonal = c(1,1,1), include.constant = TRUE, method = "CSS")
  summary(Steam_SARIMA_11_11)
  coeftest(Steam_SARIMA_11_11)
  #Anlamsız değerlerden dolayı model geçersizdir
  


  #EN DÜŞÜK AIC DEĞERİNE SAHİP OLAN MODEL SEÇİLİR
  #SARIMA (0,1,1) (0,1,1)12 modeli en düşük Bayesian Bilgisine sahip olduğu için en uygun SARIMA modeli olarak belirlenir.
  
  uyum_grafigi_ciz(tarih = dates, gercek = SteamRGD_count, tahmin = Steam_SARIMA_01_01$fitted , baslik = "SARIMA (0,1,1) (0,1,1)12 modeli ile Orijinal Seri")

  #hatalar için akgürültü testi
  Steam_SARIMA_01_01_hata <- Steam_SARIMA_01_01$residuals
  Acf(Steam_SARIMA_01_01_hata,main="Hata", lag.max = 42,  ylim=c(-1,1), lwd=3)
  Pacf(Steam_SARIMA_01_01_hata,main="Hata",lag.max = 42, ylim=c(-1,1), lwd=3)
  ljung_box_ciz(Steam_SARIMA_01_01_hata, max_lag =42, fitdf_ = 0,title_ = "Winter's Çarpımsal Üstel Düzleştirme Yöntemi")

  #En uygun model tercihi için RMSE değerlerine bakılır.
  #SARIMA (0,1,1) (0,1,1)12 için RMSE = 103.6921
  #Üstel Çarpımsal Düzleştirme için RMSE = 97.51186
  final_model <- Winters_Car
  
  sum_of_res <- sum(final_model$residuals) #hataların toplam değerine bakılır @1.602 = a çok yakın bir değer almaktadır
  shapiro.test(final_model$residuals) #Hatalar normal dağılıma sahiptir
  
  #ileri dönem tahmin 
  final_model_tahmin <- forecast(final_model, h=5, level= 95)
  
  #11 aylık gerçek veri ile tahmin verisinin karşılaştırılması. 
  #Böylece tahmin serisinin eldeki veriye aşırı uyumu test edilebilir
Steam_2026 <- data.frame(steam_games=raw_months$actual[139:143])
  
  
  #Öngörü ve gerçek verinin çizilmesi
  # 1. Serileri sayısal vektöre çevir
  tam_ongoru_grafigi_ciz <- function(tarih, gercek_seri, model, ongoru_obj, test_seri,
                                     baslik = "Steam Aylık Yayınlanan Oyun Sayısı: Uyum ve Öngörü") {
    
    vektor_yap <- function(x) {
      if (is.data.frame(x)) as.numeric(x[[1]]) else as.numeric(unlist(x))
    }
    
    gercek_gecmis <- vektor_yap(gercek_seri)
    tahmin_gecmis <- as.numeric(fitted(model))
    gercek_test   <- vektor_yap(test_seri)
    ongoru_deger  <- as.numeric(ongoru_obj$mean)
    
    # Modelin %95 örneklem içi güven aralığı
    sigma_val <- model$sigma
    if (model$components[1] == "M") {
      alt_gecmis <- tahmin_gecmis * (1 - 1.96 * sigma_val)
      ust_gecmis <- tahmin_gecmis * (1 + 1.96 * sigma_val)
    } else {
      alt_gecmis <- tahmin_gecmis - 1.96 * sigma_val
      ust_gecmis <- tahmin_gecmis + 1.96 * sigma_val
    }
    
    # Öngörü %95 güven aralığı
    son_sutun  <- ncol(as.matrix(ongoru_obj$lower))
    alt_ongoru <- as.numeric(as.matrix(ongoru_obj$lower)[, son_sutun])
    ust_ongoru <- as.numeric(as.matrix(ongoru_obj$upper)[, son_sutun])
    
    son_tarih    <- tail(tarih, 1)
    tarih_ongoru <- seq(son_tarih, by = "month", length.out = length(ongoru_deger) + 1)[-1]
    tarih_test   <- seq(son_tarih, by = "month", length.out = length(gercek_test) + 1)[-1]
    
    df_gecmis <- data.frame(
      Tarih  = tarih,
      Gercek = gercek_gecmis,
      Tahmin = tahmin_gecmis,
      Alt    = alt_gecmis,
      Ust    = ust_gecmis
    )
    
    df_ongoru <- data.frame(
      Tarih  = c(son_tarih, tarih_ongoru),
      Ongoru = c(tail(tahmin_gecmis, 1), ongoru_deger),
      Alt    = c(tail(alt_gecmis, 1), alt_ongoru),
      Ust    = c(tail(ust_gecmis, 1), ust_ongoru)
    )
    
    df_test <- data.frame(
      Tarih = c(son_tarih, tarih_test),
      Test  = c(tail(gercek_gecmis, 1), gercek_test)
    )
    
    ggplot() +
      geom_ribbon(data = df_gecmis, aes(x = Tarih, ymin = Alt, ymax = Ust, fill = "Tahmin %95 Güven Aralığı"), alpha = 0.14) +
      geom_ribbon(data = df_ongoru, aes(x = Tarih, ymin = Alt, ymax = Ust, fill = "Öngörü %95 Güven Aralığı"), alpha = 0.22) +
      geom_line(data = df_ongoru, aes(x = Tarih, y = Alt), color = "#c0392b", linetype = "dotted", linewidth = 0.5) +
      geom_line(data = df_ongoru, aes(x = Tarih, y = Ust), color = "#c0392b", linetype = "dotted", linewidth = 0.5) +
      geom_line(data = df_gecmis, aes(x = Tarih, y = Gercek, color = "1. Gerçek Seri"), linewidth = 0.85) +
      geom_line(data = df_gecmis, aes(x = Tarih, y = Tahmin, color = "2. Tahmin Serisi"), linewidth = 0.8, linetype = "dashed") +
      geom_line(data = df_ongoru, aes(x = Tarih, y = Ongoru, color = "3. Öngörü Serisi"), linewidth = 1) +
      geom_line(data = df_test,   aes(x = Tarih, y = Test,   color = "4. Gerçek Seri (2026 Test)"), linewidth = 1) +
      geom_vline(xintercept = son_tarih, color = "#2c3e50", linetype = "longdash", linewidth = 1.1) +
      scale_color_manual(
        values = c(
          "1. Gerçek Seri"             = "#1b4f72",
          "2. Tahmin Serisi"           = "#e67e22",
          "3. Öngörü Serisi"           = "#c0392b",
          "4. Gerçek Seri (2026 Test)" = "#27ae60"
        ),
        name = NULL
      ) +
      scale_fill_manual(
        values = c(
          "Tahmin %95 Güven Aralığı" = "#e67e22",
          "Öngörü %95 Güven Aralığı" = "#e74c3c"
        ),
        name = NULL
      ) +
      scale_x_date(date_breaks = "6 months", date_labels = "%m-%Y", expand = expansion(mult = c(0.02, 0.03))) +
      scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",")) +
      labs(
        title    = baslik,
        subtitle = "Örneklem içi uyum, %95 güven aralıkları ve 2026 öngörü karşılaştırması",
        x        = "Tarih",
        y        = "Yayınlanan Oyun Sayısı"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.title       = element_text(face = "bold", size = 13),
        panel.grid.minor = element_blank(),
        axis.text.x      = element_text(angle = 45, hjust = 1),
        legend.position  = "top"
      ) +
      guides(color = guide_legend(nrow = 2), fill = guide_legend(nrow = 2))
  }
  
  # Kullanım
  tam_ongoru_grafigi_ciz(
    tarih       = dates,
    gercek_seri = SteamRGD_count,
    model       = final_model,
    ongoru_obj  = final_model_tahmin,
    test_seri   = Steam_2026
  )



