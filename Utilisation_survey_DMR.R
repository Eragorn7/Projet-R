# 1. Option indispensable pour gérer les strates à une seule grappe (lonely PSU)
options(survey.lonely.psu = "adjust")

ess <- read.csv("ESS9e03_3.csv", sep = ",", dec = ".")
essfr <- subset(ess, cntry == "FR")

# 2. On déclare d'abord le plan sur TOUT l'échantillon français (avant de filtrer vos variables)
plan_fr_complet <- svydesign(
  ids = ~psu, 
  strata = ~stratum, 
  weights = ~anweight, 
  data = essfr
)

# 3. On applique votre filtre directement sur le plan d'échantillonnage
plan_fr <- subset(plan_fr_complet, edlvdfr < 30 & polintr < 8 & wrkprty < 7)

# 4. Vous pouvez maintenant lancer vos calculs sans erreur
cor_polintr_edlvdfr <- svyby(~polintr, ~edlvdfr, plan_fr, svymean)
print(cor_polintr_edlvdfr)

reg_mean_polintr_edlvdfr <- svyglm(polintr ~ edlvdfr, design = plan_fr)
summary(reg_mean_polintr_edlvdfr)

# Calcul des moyennes pondérées
cor_polintr_edlvdfr <- svyby(~polintr, ~edlvdfr, plan_fr, svymean)

# Graphique des points
plot(cor_polintr_edlvdfr$edlvdfr, cor_polintr_edlvdfr$polintr, 
     pch = 16, 
     col = "steelblue",
     xlab = "Niveau d'éducation (edlvdfr)", 
     ylab = "Intérêt politique moyen (1 = Très intéressé, 4 = Pas du tout)",
     main = "Intérêt politique selon le diplôme (France, ESS9)")

# Ajout de la droite de régression pondérée
reg_mean_polintr_edlvdfr <- svyglm(polintr ~ edlvdfr, design = plan_fr)
abline(reg_mean_polintr_edlvdfr, col = "red", lwd = 2)