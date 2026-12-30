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
# for the ensemble the PIT is strongly biased and slightly U-shaped (underdisperdes) and the covrage is 0.44
# the crps of the ensamble is 1.030
# for the emos the PIT is biased, forecasts are systematically to low, but far more 
# calibrated as the raw ensemble and the crps is also lower as the of the KNN with, 
# crps = 0.7
