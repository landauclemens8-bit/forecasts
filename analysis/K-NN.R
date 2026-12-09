library(dplyr)
library(tidyr)
library(FNN)
library(lubridate)


# update the date with the two skripts (nur ein mal am tag!)
source("R/download_dwd.R")
source("R/process_dwd.R")

ffm = read.csv2("data/processed/ffm_clean.csv")

# add cols with target values
ffm_temp = ffm %>%
  mutate(
    doy     = yday(as.Date(time_utc)),
    doy_sin = sin(2 * pi * doy / 365.25), # mit sin und cos damit eindeutig
    doy_cos = cos(2 * pi * doy / 365.25), # sonst könnte 1 jan mit 1 juni gleich sein usw.
    ziel_36h = lead(T2M, 61),
    ziel_40h = lead(T2M, 65),
    ziel_44h = lead(T2M, 69),
    ziel_60h = lead(T2M, 85),
    ziel_64h = lead(T2M, 89),
    ziel_68h = lead(T2M, 93)
  )

# remembering row number, remove NAs one time
ffm_train = ffm_temp %>%
  mutate(row_id = row_number()) %>%
  drop_na() %>%
  filter(hour == 23)               # always the same time, when the forecast is made

KNN_function = function(obs_time, features, k,  w = rep(1, length(features))){
  
  # cuurent state beefore removing rows 
  current_state = ffm_temp |>
    filter(time_utc == obs_time) |>
    select(all_of(features))
  
  # for filter in next step 
  i_now = which(ffm_temp$time_utc == obs_time)
  hour_now = ffm_temp$hour[i_now]
  # only rows, with known 92-h-target to obs_time, othwerwise would contain NAs
  ffm_temp = ffm_train %>%
    filter(row_id <= i_now - 92, hour == hour_now)
  
  feature_cols = features
  # scale the data
  train_scaled = scale(ffm_temp[, feature_cols])
  train_center = attr(train_scaled, "scaled:center")
  train_scale  = attr(train_scaled, "scaled:scale")
  
  current_scaled = scale(current_state, center = train_center, scale = train_scale)
  
  
  # weights of the features 
  train_w   = sweep(train_scaled, 2, w, "*")
  current_w = sweep(as.matrix(current_scaled), 2, w, "*")
  
  # brute-force statt kd-Baum
  neighbor_indices = knnx.index(data = train_w, query = current_w,
                                k = k, algorithm = "brute")[1, ]
  
  ziel_spalten = c("ziel_36h", "ziel_40h", "ziel_44h", "ziel_60h", "ziel_64h", "ziel_68h")
  neighbor_outcomes_matrix = t(as.matrix(ffm_temp[neighbor_indices, ziel_spalten]))
  
  return(neighbor_outcomes_matrix)
}



