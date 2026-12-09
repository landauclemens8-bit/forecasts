# combining the diffrent forecasting methods 

# load the methods 
source("analysis/K-NN.R")
source("analysis/Benchmark_temperatur.R")

probs = c(0.025, 0.25, 0.5, 0.75, 0.975)
features = c("T2M", "doy_sin", "doy_cos", "dew")
forecast_date = "2026-12-08 23:00:00"
## KNN forecast
q_temp_KNN = t(apply(KNN_function(forecast_date, features, 60),
                     1, quantile, probs = probs, na.rm = TRUE))

q_temp_KNN_h = (q_temp_KNN+1)*0.85 # weil mir die intervalle zu klein waren 
#combined quantiles , i want that the first rows depend more on emos 
weights = seq(0,1, length.out = 6)
KNN_qunatileR = (q_temp_KNN + prognosen)/2
q_temp_comb = (1 - weights)*q_temp + weights*KNN_qunatileR

sub_date = "2026-12-02"     # Mittwoch der Abgabe
su_q_temp = data.frame(
  forecast_date = forecast_date,
  target  = "temperature",
  horizon = c("36 hour", "40 hour", "44 hour", "60 hour", "64 hour", "68 hour"),
  round(q_temp_comb, 2)
)
names(su_q_temp)[4:8] = c("q0.025", "q0.25", "q0.5", "q0.75", "q0.975")
rownames(su_q_temp) = NULL

su_q_temp
write.csv(su_q_temp, "data/processed/quantiles_temp.csv", row.names = F)





