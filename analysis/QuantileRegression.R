# Quantile regression 

library(dplyr)
library(ggplot2)
library(tidyr)
library(quantreg)

source("R/download_dwd.R")
source("R/process_dwd.R")
ffm = read.csv2("data/processed/ffm_clean.csv")

probs = c(0.025, 0.25, 0.5, 0.75, 0.975)
leads = c(61, 65, 69, 85, 89, 93)

d = ffm %>% 
  select(time_utc, year, weekday, hour, T2M, press) %>%
  mutate(doy = as.numeric(format(as.Date(time_utc), "%j")),
         s1 = sin(2*pi*doy/365.25),   # Jahresgang
         c1 = cos(2*pi*doy/365.25))

fit_forecast = function(h){
  train = d %>%
    mutate(y = lead(T2M, h)) %>%   # Temperatur in h Stunden
    filter(hour == 23) %>%         # nur Ausgabezeit 23 Uhr
    drop_na(y)
  
  fit = rq(y ~ T2M + s1 + c1 + press, tau = probs, data = train)
  
  now = tail(d, 1)
  p = sort(as.numeric(predict(fit, newdata = now)))
  names(p) = paste0("q", probs)
  p
}

horizons = c("36 hour", "40 hour", "44 hour", "60 hour", "64 hour", "68 hour")
prognosen = t(sapply(leads, fit_forecast))
rownames(prognosen) = horizons
prognosen


