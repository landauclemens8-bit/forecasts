library(dplyr)
library(lubridate)
ffm_clean = ffm %>% 
  mutate(time_local = with_tz(time_utc, "Europe/Berlin")) |>   # 
  mutate(date  = as.Date(time_utc, tz = "utc"),
         year  = year(time_utc),
         weekday = weekdays(time_utc),
         hour  = hour(time_utc)) |>
  select(time_utc, date, year, weekday, hour, T2M, WS10, press, dew)


tail(ffm)
tail(ffm_clean, 30)

write.csv2(ffm_clean, "data/processed/ffm_clean.csv", row.names = FALSE)

