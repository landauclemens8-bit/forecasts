library("rdwd")
id = findID("Frankfurt/Main")

link_temp = selectDWD(id = id, res = "hourly", var = "air_temperature", per = "hr")
link_wind = selectDWD(id = id, res = "hourly", var = "wind", per = "hr")
link_press = selectDWD(id = id, res = "hourly", var = "pressure", per = "hr")
link_clouds = selectDWD(id = id, res = "hourly", var = "cloudiness",    per = "hr")
link_dew = selectDWD(id = id, res = "hourly", var = "dew_point",     per = "hr")

temp = dataDWD(link_temp, hr = 2, force = T)  
# Rdwd stores downloaded files and can reuse the old copy when called up again, so have to set force = T for the latest data
wind = dataDWD(link_wind, hr = 2, force = T)
press = dataDWD(link_press, hr = 2, force = T)
# clouds = dataDWD(link_clouds, hr = 2, fore = T)
dew = dataDWD(link_dew, hr = 2, force = T)

ffm = Reduce(function(x, y) merge(x, y, by = "MESS_DATUM", all = TRUE), list(
  temp[,  c("MESS_DATUM", "TT_TU")],
  wind[,  c("MESS_DATUM", "F")],
  #clouds[, c("MESS_DATUM", "V_N")],
  dew[, c("MESS_DATUM", "TD")],
  press[, c("MESS_DATUM", "P0")]
))
names(ffm) = c ("time_utc", "T2M", "WS10", "press", "dew")

saveRDS(ffm, "data/raw/ffm.rds")

