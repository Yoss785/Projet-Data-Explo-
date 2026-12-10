library(FactoMineR)

# 1. Calcul de l'ACP (colonnes 1 à 7 actives, colonnes 8 à 10 illustratives)
res.pca <- PCA(Dataset, 
               quali.sup = c(8, 9, 10), 
               scale.unit = TRUE, 
               graph = FALSE)

# 2. Choix du nombre d'axes via les valeurs propres et l'éboulis
print(res.pca$eig)
barplot(res.pca$eig[, 2], 
        names.arg = paste0("Dim ", 1:nrow(res.pca$eig)), 
        main = "Éboulis des valeurs propres (% de variance expliquée)",
        ylab = "Pourcentage de variance",
        col = "steelblue")

# 3. Cercle des corrélations pour interpréter les axes 1 et 2
plot(res.pca, 
     choix = "var", 
     title = "Cercle des corrélations",
     xlab = "Axe 1 : Profil Défensif (-) vs Offensif (+) [63.16%]",
     ylab = "Axe 2 : Finition pure (-) vs Création & Volume (+) [22.93%]")

# 4. Vérification des contributions et de la qualité de projection (cos2)
print(res.pca$var$contrib)
print(res.pca$var$cos2)

# 5. Projection des joueurs selon leur Poste (col. 8) et leur Championnat (col. 9)
plot(res.pca, 
     choix = "ind", 
     habillage = 8, 
     label = "none", 
     title = "Projection des joueurs par Poste",
     xlab = "Axe 1 : Profil Défensif (-) vs Offensif (+) [63.16%]",
     ylab = "Axe 2 : Finition pure (-) vs Création & Volume (+) [22.93%]")

plot(res.pca, 
     choix = "ind", 
     habillage = 9, 
     label = "none", 
     title = "Projection des joueurs par Championnat",
     xlab = "Axe 1 : Profil Défensif (-) vs Offensif (+) [63.16%]",
     ylab = "Axe 2 : Finition pure (-) vs Création & Volume (+) [22.93%]")

# 6. Coordonnées des barycentres des variables qualitatives supplémentaires
print(res.pca$quali.sup$coord)

# 7. Sauvegarde des données et de l'ACP pour le script de clustering
saveRDS(list(Dataset = Dataset, res.pca = res.pca), file = "donnees_acp.rds")