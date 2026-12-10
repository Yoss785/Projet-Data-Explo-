#                  ANALYSE BIVARIEE : QUANTITATIVE/QUANTITATIVE

tab <- read.csv2(file.choose(), header = TRUE)

quanti = tab[, c("Buts","Passes_Dec","Tirs","Tirs_Cadres","Centres","Tacles","Interceptions")]


# Traçage de la boite de Tukey

par(mar = c(8, 4, 2, 1)) # D'abord on va tirer l'affichage pour mieux voir les noms sur l'axe X
boxplot(scale(quanti), las = 2, col = rainbow(7), ylab ='Variables centrées réduites')
par(mar = c(5, 4, 4, 2))


# Affichage de la matrice de corrélation entre les variables quantitatives
cor(quanti)

# Affichage de la droite de régression
modele = lm(Buts ~ Tirs, data = quanti)
abline(modele, col = "red", lwd = 2)

summary(modele)

mean(modele$Residuals) # ça marche pas
