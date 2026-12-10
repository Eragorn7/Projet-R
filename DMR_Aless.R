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


# Partie d'Antoine

# Matrice de corrélation entre les quatre variables
cor(données)


# Intérêt politique en fonction du plus haut niveau d'étude. 
# Problème : en raison de nombre limité de valeurs différentes pour les deux variables, 
# on a beaucoup de points qui se surperposent
reg <- lm(polintr ~ edlvdfr, data=données)
plot(données$edlvdfr, données$polintr, xlab = "diplome", ylab = "interet politique", pch = 16, col = "#2980b9")
abline(reg, lwd=2, col="#2c3e50")


# On s'intéresse alors aux moyennes
cor_diplome_interet <- tapply(données$polintr, données$edlvdfr, mean)
ind_diplome_interet <- as.numeric(names(cor_diplome_interet))
plot(ind_diplome_interet, cor_diplome_interet, xlab = "plus haut niveau d'étude", ylab = "moyenne du niveau d'intérêt politique", col = "#2980b9", pch = 16)
reg <- lm(cor_diplome_interet ~ ind_diplome_interet)
abline(reg, lwd = 2, col="#2c3e50")


# Etude de la corrélation entre intérêt politique et travail dans un parti
cor_interet_parti <- tapply(données$wrkprty, données$polintr, mean)
ind_interet_parti <- as.numeric(names(cor_interet_parti))
plot(ind_interet_parti, cor_interet_parti, xlab = "intérêt politique", ylab = "moyenne d'implication dans un parti", col = "#2980b9", pch = 16)
reg <- lm(cor_interet_parti ~ ind_interet_parti)
abline(reg, lwd = 2, col="#2c3e50")


m_parti_age <- tapply(données$wrkprty, données$yrbrn, mean)
m_interet_age <- tapply(données$polintr, données$yrbrn, mean)
plot(m_interet_age, m_parti_age, xlab = "moyenne de l'intérêt politique par âge", ylab = "moyenne d'implication dans un parti par âge", col = "#2980b9", pch = 16)
reg <- lm(m_parti_age ~ m_interet_age)
abline(reg, lwd = 2, col="#2c3e50")


# Parmi les gens qui ont travaillé dans un parti, regardons l'histogramme de l'intérêt politique
travaillent_parti <- subset(données, wrkprty == 1)
barplot(table(travaillent_parti$polintr), main = "Histogramme de l'intérêt pour la politique en fonction de l'engagement (wrkprty)", xlab = "intérêt politique")

