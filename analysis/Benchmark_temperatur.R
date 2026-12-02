

library(jsonlite)
library(dplyr)
library(jsonlite)
# URL linkt von open-Meteo API
url = paste0("https://ensemble-api.open-meteo.com/v1/ensemble?latitude=50.0565&longitude=8.5925&hourly=temperature_2m,wind_speed_10m&models=ecmwf_ifs025_ensemble")

# in data frame umwandeln
om = as.data.frame(fromJSON(url)$hourly)
names(om)

# getting time in the right format 
om$time = as.POSIXct(om$time, format = "%Y-%m-%dT%H:%M", tz = "UTC")

tail(om)
# time to forecast
targets_utc = as.POSIXct(c("2026-12-04 12:00", "2026-12-04 16:00", "2026-12-04 20:00",
                            "2026-12-05 12:00", "2026-12-05 16:00", "2026-12-05 20:00"),
                          tz = "UTC")

om_t = om |> filter(time %in% targets_utc)




probs = c(0.025, 0.25, 0.5, 0.75, 0.975)

# part the data into T2M and WS10
temp_members = om_t |> select(starts_with("temperature_2m"))


# compute quantalies 
q_temp = t(apply(temp_members, 1, quantile, probs = probs, na.rm = TRUE))


# formating for submission 
forecast_date = "2026-12-02"   # Mittwoch der Abgabe
# for temperature
sub_q_temp = data.frame(
  forecast_date = forecast_date,
  target  = "temperature",
  horizon = c("36 hour", "40 hour", "44 hour", "60 hour", "64 hour", "68 hour"),
  round(q_temp, 2)
)
names(sub_q_temp)[4:8] = c("q0.025", "q0.25", "q0.5", "q0.75", "q0.975")
rownames(sub_q_temp) = NULL




