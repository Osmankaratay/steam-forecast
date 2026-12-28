library(forecast)
d <- read.csv("monthly.csv")
y <- ts(d$actual[1:138],start=c(2015,1),frequency=12)
fit <- function(x) list(ETS=forecast(ets(x,model="MAM",damped=FALSE),h=5)$mean,
                       ARIMA=forecast(auto.arima(x, seasonal=TRUE),h=5)$mean,
                       SeasonalNaive=snaive(x,h=5)$mean)
score <- function(i) {
  actual <- as.numeric(y[(i+1):(i+5)])
  sapply(fit(window(y,end=time(y)[i])),function(z) mean(abs(actual-as.numeric(z))/actual)*100)
}
print(colMeans(t(sapply(seq(90,133,by=3),score))))
print(data.frame(month=d$month[139:143],actual=d$actual[139:143],lapply(fit(y),as.numeric)))
