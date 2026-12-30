# Benchmark EMOS 
library(dplyr)
library(tidyr)
b_ens = read.csv("data/raw/EMOS-Data/ensemble_archiv.csv")

# load dwd fdore observations 
dwd_data = read.csv2("data/processed/ffm_clean.csv")
# warum auch immer die 00:00:00 zeiten nicht übergeben werden
dwd_data = dwd_data %>%
  mutate(time_utc = as.POSIXct(paste(date, sprintf("%02d:00:00", hour)), 
                               format = "%Y-%m-%d %H:%M:%S", tz = "UTC"))

# date of last obs
current_date = tail(dwd_data$time_utc, 1)

# dates that can be used, till current_date
b_origins = b_ens$time[b_ens$time <= current_date]

# filter observations of b_origins
obs = dwd_data %>%
  filter(time_utc %in% as.POSIXct(b_origins, format = "%Y-%m-%dT%H:%M", tz = "UTC")) %>%
  select(T2M)

# b_ens 
b_ens = b_ens %>%
  filter(time %in% b_origins) %>%
  mutate(obs = obs)

# spliting data into training and test 

split = 0.7*length(b_origins)
train_b_origin = b_origins[1:split]
test_b_origin = b_origins[(split + 1):length(b_origins)]

b_train_data = b_ens %>%
  filter(b_origins %in% train_b_origin)

b_test_data = b_ens %>%
  filter(b_origins %in% test_b_origin)


# select members
b_temp_m = b_train_data |>
  dplyr::select(dplyr::starts_with("temperature_2m_member"))

# forecast mean, variance and observation
b_mean = rowMeans(b_temp_m,  na.rm = FALSE)

b_var = apply(b_temp_m, 1, var, na.rm = FALSE)

b_Y = as.numeric(as.matrix(b_train_data$obs))

# negatibe log-likelihood  
nllf_emos = function(par, y, x_mean, x_var){
  a = par[1]
  b = par[2]
  c = par[3]
  d = par[4]
  
  mu = a + b*x_mean
  var = exp(c) + exp(d)*x_var #exp damit nicht negativ
  # negativ ll
  nll = -sum(dnorm(y, mean = mu, sd = sqrt(var),  log = TRUE))
  return(nll)
}


# starting value  
start = c(a = 0, b = 1, log_c = log(1), log_d = log(1))

fit = optim(par = start, fn = nllf_emos, y = b_Y, x_mean = b_mean, x_var = b_var, method = "BFGS", hessian = TRUE)

# transform estimated parameters  
a_hat = fit$par[1]
b_hat = fit$par[2]
c_hat = exp(fit$par[3])
d_hat = exp(fit$par[4])

parameters = c(a = a_hat, b = b_hat, c = c_hat, d = d_hat)

parameters

# compute 90% prediction interval for Emos 
nintypc_prediction_intervall = function(df){
  quantiles = matrix(0, dim(df)[1], 2)
  probs <- c(0.05, 0.95)
  
  for (i in 1:dim(df)[1]) {
    member = df[i,] |>
      dplyr::select(dplyr::starts_with("temperature_2m_member"))
    #mean and variance 
    mean_m = rowMeans(member, na.rm = FALSE)
    var_m = apply(member, 1, var, na.rm = FALSE)
    
    #EMOS-distrobution
    mu_emos = a_hat + b_hat * mean_m
    var_emos = c_hat + d_hat * var_m
    sd_emos  = sqrt(var_emos)
    q = qnorm(probs, mean = mu_emos, sd = sd_emos)
    quantiles[i,] = q
  }
  return(quantiles)
}

emos_rate = as.matrix(nintypc_prediction_intervall(b_test_data))

# compute quantiles for ensemble
nintypc_ensemble = function(df){
  quantiles = matrix(0, dim(df)[1], 2)
  probs <- c(0.05, 0.95)
  
  for (i in 1:dim(df)[1]) {
    member = df[i,] |>
      dplyr::select(dplyr::starts_with("temperature_2m_member"))
    q = quantile(member, probs = probs, na.rm = T)
    quantiles[i,] = q
    
  }
  return(quantiles)
}

raw_rate = nintypc_ensemble(b_test_data)

b_Y_test = as.numeric(as.matrix(b_test_data$obs))

coverage_rate = function(df, obs){
  wor = numeric(length(obs))
  for (i in 1:length(wor)) {
    if(obs[i] >= df[i,1] && obs[i] <= df[i,2]){
      wor[i] = 1
    } else {
      wor[i] = 0
    }
  }
  return(mean(wor))
}

# PIT histogramme
X_test <- as.matrix(dplyr::select(b_test_data, dplyr::starts_with("temperature_2m_member")))
mu <- a_hat + b_hat * rowMeans(X_test)
s  <- sqrt(c_hat + d_hat * apply(X_test, 1, var))

par(mfrow = c(1, 2))
hist(rowMeans(X_test <= b_Y_test), breaks = seq(0, 1, 0.1), main = "Ensemble")
hist(pnorm(b_Y_test, mu, s), breaks = seq(0, 1, 0.1), main = "EMOS")


library(scoringRules)
# coverage Rate, crps and bias of ens and emos 
coverage = c(emos = mean(abs(b_Y_test - mu) <= qnorm(0.95) * s),
             ens  = coverage_rate(raw_rate, b_Y_test))
crps = c(emos = mean(crps_norm(b_Y_test, mu, s)),
         ens  = mean(crps_sample(b_Y_test, X_test)))
bias = c(emos = mean(mu - b_Y_test),
         ens  = mean(rowMeans(X_test) - b_Y_test))
rbind(coverage, crps, bias)




