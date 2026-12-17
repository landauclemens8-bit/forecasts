# KNN ensemble EMOS

ffm   = read.csv2("data/processed/ffm_clean.csv") 
n   = nrow(ffm)
horizon_names = c("36 hour", "40 hour", "44 hour", "60 hour", "64 hour", "68 hour")

# observations
obs_all = sapply(leads, function(l) lead(ffm$T2M, l))
names(obs_all) = c("60 hour", "64 hour", "68 hour", "84 hour", "88 hour", "92 hour")

# contains rownumbers of the simulated forecast dates (Tuesday, 23:00 Uhr)
years_back = 15 # wie weit ich daten verwenden möchte
cand = which(ffm$weekday == "Tuesday" & ffm$hour == 23 &
               seq_len(n) > n - years_back*8766 &  # 8766 stunden pro jahr 
               seq_len(n) <= n - 92)       # nicht die letzten 92 tage 

cand = cand[complete.cases(ffm_temp[cand, features]) & complete.cases(obs_all[cand, ])]



emos_data = do.call(rbind, lapply(cand, function(i){
  # compute forecasts fore the canidates 
  knn_ens = t(KNN_ens(ffm$time_utc[i]))
  dataf = data.frame(origin = ffm$time_utc[i], horizon = hor_names, obs = obs_all[i, ],
                     knn_mean = apply(knn_ens, 1, mean, na.rm = TRUE), 
                     knn_var  = apply(knn_ens, 1, var, na.rm = TRUE),
                     knn_q0.025 = apply(knn_ens, 1, quantile, probs = 0.025, na.rm = TRUE),
                     knn_q0.25 = apply(knn_ens, 1, quantile, probs = 0.25, na.rm = TRUE), 
                     knn_q0.5 = apply(knn_ens, 1, quantile, probs = 0.5, na.rm = TRUE), 
                     knn_q0.75  = apply(knn_ens, 1, quantile, probs = 0.75, na.rm = TRUE), 
                     knn_q0.975 = apply(knn_ens, 1, quantile, probs = 0.975, na.rm = TRUE)
  )
}))


# origin dates 
origin = unique(emos_data$origin)

# split into Training and test data 70/30
split_point = 0.7 * length(origin)
train_origin = origin[1:split_point]
test_origin = origin[(split_point +1):length(origin)]
# emos train
emos_train = emos_data %>%
  filter(origin %in% train_origin)
# emos test
emos_test = emos_data %>%
  filter(origin %in% test_origin)


# CRPS einer Gaussian forecast dist
crps_gaussian = function(mu, sigma, y) {
  z = (y - mu) / sigma
  sigma * (z * (2 * pnorm(z) - 1) + 2 * dnorm(z) - 1 / sqrt(pi))
}

# Ensemble means and variances
x_means = emos_train %>%
  select(origin, horizon, knn_mean) %>%
  pivot_wider(names_from = horizon, values_from = knn_mean)

x_vars = emos_train %>%
  select(origin, horizon, knn_var) %>%
  pivot_wider(names_from = horizon, values_from = knn_var)

Y = emos_train %>%
  select(origin, horizon, obs) %>%
  pivot_wider(names_from = horizon, values_from = obs)

# extract the numerical horizon colmns (without 'origin')
M = as.matrix(x_means[, -1])
V = as.matrix(x_vars[, -1])
y = as.matrix(Y[, -1])




#### negative log likelihood

nllf_emos = function(theta, M, V, y) {
  a = theta[1]
  b = theta[2]
  c = exp(theta[3])  # garantiert c > 0
  d = exp(theta[4])  # garantiert d > 0
  
  mu = a + b * M
  sigma = sqrt(c + d * V)
  
  -sum(dnorm(y, mean = mu, sd = sigma, log = TRUE), na.rm = TRUE)
}




#starting value
start = c(a = 0, b = 1, log_c = log(1), log_d = log(1))

# fit für jeden horizont: 
# Schleife / sapply über alle 6 Spalten (Horizonte)
fits = lapply(1:6, function(h) {
  optim(par = start, fn = nllf_emos, M = M[, h], V = V[, h], y = y[, h], method = "BFGS")
})

# sorted parameters for each horizon 
param_mat = sapply(fits, function(f) {
  c(a = f$par[1], b = f$par[2], c = exp(f$par[3]), d = exp(f$par[4]))
})
param_mat = as.data.frame(param_mat)
names(param_mat) = hor_names



#### prediction function 

predict_emos = function(emos_df, param_mat, probs = c(0.025, 0.25, 0.5, 0.75, 0.975)) {
  # Testdaten in breite Matrizen bringen (wie im Training)
  x_means_new = emos_df %>%
    select(origin, horizon, knn_mean) %>%
    pivot_wider(names_from = horizon, values_from = knn_mean)
  
  x_vars_new = emos_df %>%
    select(origin, horizon, knn_var) %>%
    pivot_wider(names_from = horizon, values_from = knn_var)
  
  Y_new = emos_df %>%
    select(origin, horizon, obs) %>%
    pivot_wider(names_from = horizon, values_from = obs)
  
  M_new = as.matrix(x_means_new[, -1])
  V_new = as.matrix(x_vars_new[, -1])
  y_new = as.matrix(Y_new[, -1])
  
  H = ncol(M_new)
  mu_pred    = matrix(NA_real_, nrow = nrow(M_new), ncol = H, dimnames = dimnames(M_new))
  sigma_pred = matrix(NA_real_, nrow = nrow(M_new), ncol = H, dimnames = dimnames(M_new))
  
  for (h in seq_len(H)) {
    mu_pred[, h]    = param_mat["a", h] + param_mat["b", h] * M_new[, h]
    sigma_pred[, h] = sqrt(param_mat["c", h] + param_mat["d", h] * V_new[, h])
  }
  
  # Quantil-Matrizen berechnen
  q_list = lapply(probs, function(p) {
    qnorm(p, mean = mu_pred, sd = sigma_pred)
  })
  names(q_list) = paste0(probs, " quantile")
  
  # Tabelle mit origin, hour, obs und Quantilen als data.frame aufbauen
  q_long = bind_rows(
    lapply(names(q_list), function(qname) {
      as.data.frame(q_list[[qname]]) %>%
        mutate(origin = Y_new$origin) %>%
        pivot_longer(-origin, names_to = "hour", values_to = "wert") %>%
        mutate(quantile = qname)
    })
  ) %>%
    pivot_wider(names_from = quantile, values_from = wert)
  
  obs_long = as.data.frame(y_new) %>%
    mutate(origin = Y_new$origin) %>%
    pivot_longer(-origin, names_to = "hour", values_to = "obs")
  
  wide_pred = obs_long %>%
    left_join(q_long, by = c("origin", "hour")) %>%
    select(origin, hour, obs, all_of(paste0(probs, " quantile"))) %>%
    as.data.frame()
  
  # CRPS mit deiner vorhandenen Funktion berechnen
  crps_mat = crps_gaussian(mu = mu_pred, sigma = sigma_pred, y = y_new)
  
  list(mu = mu_pred, sigma = sigma_pred, wide_pred = wide_pred, crps = crps_mat,
       crps_mean = colMeans(crps_mat, na.rm = TRUE))
}

pred_test = predict_emos(emos_test, param_mat)
head(pred_test$wide_pred)
pred_test$crps_mean

library(dplyr)

coverage_by_hour = pred_test$wide_pred %>%
  group_by(hour) %>%
  summarise(
    cov_50 = mean(obs >= `0.25 quantile`  & obs <= `0.75 quantile`,  na.rm = TRUE),
    cov_95 = mean(obs >= `0.025 quantile` & obs <= `0.975 quantile`, na.rm = TRUE),
    n      = sum(!is.na(obs)),
    .groups = "drop"
  )

coverage_by_hour


library(dplyr)
library(tidyr)
library(ggplot2)

# obs in dieselbe Matrix-Form bringen wie pred_test$mu und pred_test$sigma
Y_test = emos_test %>%
  select(origin, horizon, obs) %>%
  pivot_wider(names_from = horizon, values_from = obs)

y_mat = as.matrix(Y_test[, -1])

# PIT-Matrix berechnen: pnorm(obs, mean = mu, sd = sigma)
pit_mat = pnorm(y_mat, mean = pred_test$mu, sd = pred_test$sigma)

# In Long-Format umwandeln (Spalten: origin, hour, pit)
pit_df = as.data.frame(pit_mat) %>%
  mutate(origin = Y_test$origin) %>%
  pivot_longer(
    -origin,
    names_to  = "hour",
    values_to = "pit"
  ) %>%
  filter(!is.na(pit))


ggplot(pit_df, aes(x = pit)) +
  geom_histogram(
    breaks = seq(0, 1, by = 0.1),   # 10 Bins von 0 bis 1
    boundary = 0,
    closed = "left",
    fill = "#4C72B0",
    color = "white"
  ) +
  facet_wrap(~ hour, ncol = 3) +
  labs(
    title    = "PIT-Histogramme pro Horizont (Testdaten)",
    subtitle = "Flaches Profil = gut kalibriert | Buckel innen = zu breit | U-Form = zu schmal",
    x        = "PIT-Wert = pnorm(obs, mean = mu, sd = sigma)",
    y        = "Anzahl"
  ) +
  theme_minimal()

