ess <- read.csv("ESS9e03_3.csv", sep = ",", dec = ".")
essfr <- subset(ess, cntry == "FR")


yrbrn <- essfr$yrbrn
polintr <- essfr$polintr
education <- essfr$edlvdfr
party <- essfr$wrkprty


interessant <- essfr[c("yrbrn", "polintr", "edlvdfr", "wrkprty")]
données <- subset(interessant, edlvdfr < 30 & polintr < 8 & wrkprty < 7)

par(mfrow= c(1,3))
moy_intr_par_an<- tapply(données$polintr, données$yrbrn,mean,na.rm= TRUE)
moy_edu_par_an <- tapply(données$edlvdfr, données$yrbrn,mean,na.rm= TRUE)
annees <- as.numeric(names(moy_intr_par_an))
plot(annees,moy_intr_par_an, col = "#7FFFD4", pch = 16, xlab = "year born", ylab ="moyenne interet politique", main = "l'interet politique en fonction de l'année de naissance" )
abline(lm(moy_intr_par_an~annees),col ="red",lwd=2)
plot(annees,moy_edu_par_an, col = "#7FFFD4", pch = 16, xlab = "year born", ylab ="moyenne niveau d'éducation", main = "la moyenne du niveau d'étude en fonction de l'année de naissance" )
abline(lm(moy_edu_par_an~annees),col ="red",lwd=2)
plot(moy_edu_par_an ,moy_intr_par_an, col = "#7FFFD4",pch=16,xlab = "niveau d'étude", ylab ="interet politique",main = "variation interet politique en fonction du niveau d'étude")
abline(lm(moy_intr_par_an~moy_edu_par_an),col ="red",lwd=2)

# plus l'année de naissance grandit, plus l'intéret politique augmente en moyenne et le niveau d'éducation augmente en gros , par contre pas d'effet de l'année de naissance sur la corrélation interet politique niveau d'étude 
