# combining the diffrent forecasting methods 

# load the methods 
source("analysis/K-NN.R")
source("analysis/Benchmark_temperatur.R")

#### forecastdate, bzw dienstag vor der abgabe 
#### 

probs = c(0.025, 0.25, 0.5, 0.75, 0.975)
features = c("T2M", "doy_sin", "doy_cos", "dew")
forecast_date = "2026-12-15 23:00:00"
hor_names = c("36 hour", "40 hour", "44 hour", "60 hour", "64 hour", "68 hour")
sub_date = "2026-12-16"     # Mittwoch der Abgabe

## KNN forecast
q_temp_KNN = t(apply(KNN_function(forecast_date, features, 60),
                     1, quantile, probs = probs, na.rm = TRUE))

q_temp_KNN_h = (q_temp_KNN+1)*0.85 # weil mir die intervalle zu klein waren 


# mischung mit benchmark ensemble 
#combined quantiles , i want that the first rows depend more on emos 
weights = seq(0.3,0.7, length.out = 6)
KNN_qunatileR = (q_temp_KNN + prognosen)/2
q_temp_comb = (1 - weights)*q_temp + weights*forecast_EMOS_ens


###
### KNN ENS EMOS prognose 

KNN_ENS = t(KNN_ens(forecast_date))

mean_today = apply(KNN_ENS, 1, mean, na.rm = TRUE)
var_today = apply(KNN_ENS, 1, var,  na.rm = TRUE)

forecast_EMOS_ens = do.call(rbind, lapply(seq_along(hor_names), function(h) {
  h_name = hor_names[h]
  
  a = param_mat["a", h_name]
  b = param_mat["b", h_name]
  c = param_mat["c", h_name]
  d = param_mat["d", h_name]
  
  mu_h = a + b * mean_today[h]
  sigma_h = sqrt(c + d * var_today[h])
  
  qs = qnorm(probs, mean = mu_h, sd = sigma_h)
  names(qs) = paste0(probs, " quantile")
  
  data.frame(as.list(qs))
}))




### formatierung für die abgabe 
###

su_q_temp = data.frame(
  forecast_date = sub_date,
  target  = "temperature",
  horizon = c("36 hour", "40 hour", "44 hour", "60 hour", "64 hour", "68 hour"),
  round(q_temp_comb, 2)
)
names(su_q_temp)[4:8] = c("q0.025", "q0.25", "q0.5", "q0.75", "q0.975")
rownames(su_q_temp) = NULL

su_q_temp
write.csv(su_q_temp, "data/processed/quantiles_temp.csv", row.names = F)


