# Week 8

# da ich es ja nicht schaffe die 95% quantile kleiner zu bekommen, versuche ich jetzt nochmal
# was neues: 
# ich mache mit ein bisschen veränderten features verschiedene Punktprognosen mit KNN
# sodass ich am ende einen ensamble forecast mit so ca. 20-30 membern habe 
# dann schaue ich ob diese ensemble forecasts calibrietr sind und oder einen bias haben
# wenn nicht, will ich ein gaussian EMOS machen und dannach nochmal schauen 
# und acuh schauen ob es schmaler 95% quantile hat
# vielleicht auch noch die scores mit dem normalen KNN forecast vergleichen 

# meine herangehensweise:
# schriebe eine funktion die mir direkt einen ensemble forecast ausgibt, für ein bestimmtes
# datum und bestimmte horizonte (darauf achten, dass ich mittwoch forecasts abgeben muss 
# aber immer nur dasten bis dienstag 23:00 habe)
# calibration testen, mit PIT histogramm und coverage rate




# result:
# for the unprocessed ensemble the PIT hist is U-shaped and the covrage rates are far to low
# with 0.4169 for the 95% and 0.177 for the 50%
# with emos the covrage is close to the real value, but the intervals are again fare to large 
# about 10 to 15 degrees arrrrg
# hoffentlich kommt dazu was in der vorlesung dran 
# die crps werte sind aber für jeden horizont besser als für nur KNN und besser als von KNN_ens