
ess <- read.csv("ESS9e03_3.csv", sep = ",", dec = ".")
essfr <- subset(ess, cntry == "FR")


yrbrn <- essfr$yrbrn
polintr <- essfr$polintr
education <- essfr$edlvdfr
party <- essfr$wrkprty


interessant <- essfr[c("yrbrn", "polintr", "edlvdfr", "wrkprty")]
données <- subset(interessant, edlvdfr < 30 & polintr < 8 & wrkprty < 7)
hist(données$edlvdfr)