# KNN_ensemble function

KNN_ens = function(date){
  ens_forecast = data.frame()
  features = c("WS10", "press", "dew", "doy_sin", "doy_cos")
  # diffrent feature combinations without T2M
  other_combis = unlist(lapply(1:5, function(ft){
    combn(features, ft, simplify = F)
  }), recursive = F)
  # feature cobis whith T2M in every combi
  feature_combi = lapply(other_combis, function(x) c("T2M", x))
  
  # diffrent ks
  ks = c(20, 50, 60, 90)
  
  for (feat in feature_combi) {
    for(k in ks){
      member = rowMeans(KNN_function(date, feat, k))
      ens_forecast = rbind(ens_forecast, member)
    }
  }
  names(ens_forecast) = c("ziel_36h", "ziel_40h", "ziel_44h", "ziel_60h", "ziel_64h", "ziel_68h")
  return(ens_forecast)
}
