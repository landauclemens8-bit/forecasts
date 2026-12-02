# Week 5

# Ich habe verscuht ein die KNN methode backzutesten

# Ich habe eine Pinball loss funktion geschrieben um folgendes bewerten zu können

# habe erst geschaut, welche features dem model überhaupt weiter helfen:
# die beste kombination ist T2M, month, day (will in zukunft auch noch month day 
# irgendwie mit sinus und cosinus machen)

# Dann habe ich geschaut, welches k am besten ist und wie sich das auf die 
# breite des 95% quantils auswirkt (das immernoch viel zu breit ist)

# Anschließen habe ich nochmal backtesting mit Gaussian emos versucht, da ich vor allem den 
# bias raus bekommen wollte und die 95% quantile kleiner machen wollte.
# das hat leider nicht so gut geklappt, nur die reliability wurde besser, intervalle breiter 

# mein problem ist, dass sieht man auch in den weekly reports, dass meine intervalle
# zu groß sind wenn ich die 50% quantle als 90 machen würde, wäre ich glaube ich 
# viel besser, das sollte also mein übergeordnetes ziel für die wioche sein
