# Backtesting KNN-ens 

ffm   = read.csv2("data/processed/ffm_clean.csv") 
n   = nrow(ffm)

# observations
obs_all = sapply(leads, function(l) lead(ffm$T2M, l))
names(obs_all) = c("60 hour", "64 hour", "68 hour", "84 hour", "88 hour", "92 hour")

# contains rownumbers of the simulated forecast dates (Tuesday, 23:00 Uhr)
years_back = 10 # wie weit ich daten verwenden möchte
cand = which(ffm$weekday == "Tuesday" & ffm$hour == 23 &
               seq_len(n) > n - years_back*8766 &  # 8766 stunden pro jahr 
               seq_len(n) <= n - 92)       # nicht die letzten 92 tage 

cand = cand[complete.cases(ffm_temp[cand, features]) & complete.cases(obs_all[cand, ])]

# PIT Histogramm for calibration
tes_ens = do.call(rbind, lapply(cand, function(i){
  nb = t(KNN_ens(ffm_temp$time_utc[i])) 
  nb = data.frame(nb)
  data.frame(nb, obs = obs_all[i, ])
}))


pit_values = rowMeans(tes_ens[, 1:124] <= tes_ens[,125])
# plot of the Histogramm
library(patchwork)
library(ggplot2)
plots = list()
for (horiz in paste0("ziel_", c(36, 40, 44, 60, 64, 68), "h")) {
  pit_values = as.data.frame(rowMeans(
    tes_ens[paste0(horiz, 1:514),][,1:124] <= tes_ens[paste0(horiz, 1:514),][,125]))
  names(pit_values) = c("pit") # für plot
  p = ggplot(pit_values) + 
    geom_histogram(aes(x = pit, y = after_stat(density)), colour = "white", fill = "blue", bins = 11) + 
    geom_hline(yintercept = 1) + # so müsste wenn uniform
    theme_classic() + 
    labs(title = horiz)  # einzelnen diagramme beschriften
  plots[[horiz]] = p
}
# alle horizonte in einem plot
(plots[[1]] | plots[[2]] | plots[[3]]) /
(plots[[4]] | plots[[5]] | plots[[5]])

# quantiles
q = t(apply(tes_ens[, 1:124], 1, quantile, probs = c(0.025, 0.25, 0.75, 0.975), na.rm = TRUE))
covrage_rates = data.frame()
# compute covrage rate 
for(horiz in paste0("ziel_", c(36, 40, 44, 60, 64, 68), "h")){
  
    quants = q[paste0(horiz, 1:514),]
    tes_ense = tes_ens[paste0(horiz, 1:514),]
  
  cov_rate = c("95% cov" = mean(quants[, "2.5%"] <= tes_ense$obs & quants[, "97.5%"] >= tes_ense$obs, na.rm = TRUE),
      "50% cov" = mean(quants[, "25%"]  <= tes_ense$obs & quants[, "75%"]   >= tes_ense$obs, na.rm = TRUE))
  covrage_rates = rbind(covrage_rates, cov_rate)
}
names(covrage_rates) = c("cov95%", "cov50%")
covrage_rates

### mean crps for KNN_ens 
library(scoringRules)
mean_crps = function(origins = cand){
  cr = t(sapply(origins, function(i){
    ens = t(KNN_ens(ffm$time_utc[i]))
    crps_sample(y = obs_all[i,], dat = ens)              
  }))
  cm = colMeans(cr, na.rm = TRUE)
  names(cm) = c("crps_36", "crps_40", "crps_44", "crps_60", "crps_64", "crps_68")
  cm
}
mean_crps(cand)

