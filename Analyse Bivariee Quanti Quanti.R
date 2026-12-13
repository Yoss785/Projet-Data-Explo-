#                 ANALYSE BIVARIEE : QUANTITATIVE/QUANTITATIVE

tab <- read.csv2(file.choose(), header = TRUE)

quanti = tab[, c("Buts","Passes_Dec","Tirs","Tirs_Cadres","Centres","Tacles","Interceptions")]


# Traçage de la boite de Tukey

par(mar = c(8, 4, 2, 1)) # D'abord on va tirer l'affichage pour mieux voir les noms sur l'axe X
boxplot(scale(quanti), las = 2, col = rainbow(7), main = "Dispersion des variables quantitatives (centrées-réduites)", ylab = "Variables centrées-réduites")
par(mar = c(5, 4, 4, 2))


# Matrice des nuages de points deux à deux

pairs(quanti, pch = 19, cex = 0.5, col = rgb(0, 0, 1, 0.4), main = "Nuages de points deux à deux")


# Matrice de corrélation linéaire

mat_cor <- cor(quanti)
print(round(mat_cor, 2))


# Affichage de la régression linéaire

plot(quanti$Tirs, quanti$Buts, main = "Nombre de buts en fonction du nombre de tirs", xlab = "Tirs", ylab = "Buts", pch = 19, col = "steelblue")

modele <- lm(Buts ~ Tirs, data = quanti)
abline(modele, col = "red", lwd = 2)

summary(modele)


# Moyenne nulle des résidus

mean(modele$residuals)


# Variance constante et absence de structure

plot(fitted(modele), rstandard(modele),
     ylim = range(-3, 3, rstandard(modele)),
     xlab = "Valeurs prédites (Buts estimés)", 
     ylab = "Résidus standardisés",
     main = "Analyse des résidus standardisés (Buts ~ Tirs)",
     pch = 19, col = "darkgray")
abline(h = 0, lty = 2)                    # Axe de référence
abline(h = c(-2, 2), col = "red", lwd = 2) # Seuils d'atypicité


# Test : Combien de buts prévoit-on pour un joueur qui tente 30, 60 ou 100 tirs ?

newx <- data.frame(Tirs = c(30, 60, 100))
prev <- predict(modele, newdata = newx)
print(cbind(newx, Buts_Predits = round(prev, 1)))


# Placer les prévisions sur le graphique initial

plot(quanti$Tirs, quanti$Buts,
     main = "Prévisions de buts selon le volume de tirs",
     xlab = "Tirs", ylab = "Buts", pch = 19, col = "lightgray")
abline(modele, col = "red", lwd = 2)
points(newx$Tirs, prev, col = "darkgreen", pch = 17, cex = 1.5)


# 2ème Test

plot(quanti$Tirs, quanti$Tirs_Cadres,
     main = "Tirs cadrés en fonction des tirs totaux",
     xlab = "Tirs", ylab = "Tirs cadrés",
     pch = 19, col = "darkorange")

modele2 <- lm(Tirs_Cadres ~ Tirs, data = quanti)
abline(modele2, col = "blue", lwd = 2)
summary(modele2)


# Vérification des résidus

plot(fitted(modele2), rstandard(modele2),
     ylim = range(-3, 3, rstandard(modele2)),
     xlab = "Valeurs prédites", ylab = "Résidus standardisés",
     main = "Résidus standardisés (Tirs_Cadres ~ Tirs)")
abline(h = 0, lty = 2)
abline(h = c(-2, 2), col = "red", lwd = 2)
