library(FactoMineR)

# 1. Chargement des données et des résultats de l'ACP sauvegardés
sauvegarde <- readRDS("donnees_acp.rds")
Dataset <- sauvegarde$Dataset
res.pca <- sauvegarde$res.pca

# 2. Extraction des coordonnées des joueurs sur les 3 premiers axes de l'ACP
coord_acp <- res.pca$ind$coord[, 1:3]

# 3. CAH (critère de Ward) pour repérer visuellement le nombre optimal de groupes
dist_mat <- dist(coord_acp, method = "euclidean")
cah <- hclust(dist_mat, method = "ward.D2")
plot(cah, labels = FALSE, hang = -1, main = "Dendrogramme (Méthode de Ward)")

# 4. Méthode du coude (inertie intra-classe) pour confirmer le choix de k = 4
set.seed(123)
inertie_intra <- sapply(1:10, function(k) {
  kmeans(coord_acp, centers = k, nstart = 25)$tot.withinss
})
plot(1:10, inertie_intra, type = "b", pch = 19,
     xlab = "Nombre de clusters (k)", 
     ylab = "Inertie intra-classe",
     main = "Méthode du coude")

# 5. Partitionnement final par K-means en 4 profils tactiques
k_optimal <- 4
set.seed(123)
km <- kmeans(coord_acp, centers = k_optimal, nstart = 25)
Dataset_clust <- Dataset
Dataset_clust$Cluster <- as.factor(km$cluster)

# 6. Analyse des moyennes par cluster et croisement avec les postes officiels
print(aggregate(Dataset_clust[, 1:7], by = list(Cluster = Dataset_clust$Cluster), FUN = mean))
print(table(Dataset_clust$Cluster, Dataset_clust$Poste))

# 7. Attribution des noms tactiques aux 4 clusters (ordre à vérifier avec l'étape 6)
levels(Dataset_clust$Cluster) <- c(
  "Milieux créateurs / Relanceurs",
  "Défenseurs récupérateurs",
  "Finisseurs purs",
  "Attaquants complets / Percutants"
)

# 8. Recalcul de l'ACP avec la nouvelle colonne Cluster (colonne 11)
res.pca.clust <- PCA(Dataset_clust, quali.sup = c(8, 9, 10, 11), scale.unit = TRUE, graph = FALSE)

# 9. Sélection de joueurs représentatifs par profil tactique
liste_stars <- c(
  # Attaquants complets / Percutants (Bleu)
  "Lamine Yamal", "Michael Olise", "Luis Diaz", "Kylian Mbappe", "Erling Haaland",
  # Finisseurs purs (Vert)
  "Ante Budimir",
  # Milieux créateurs / Relanceurs (Noir)
  "Declan Rice", "Joshua Kimmich",
  # Défenseurs récupérateurs (Rouge)
  "Aurelien Tchouameni", "William Saliba", "Jules Kounde"
)

joueurs_affiches <- intersect(liste_stars, rownames(Dataset_clust))

plot(res.pca.clust, 
     choix = "ind", 
     habillage = 11, 
     autoLab = "no",
     select = joueurs_affiches,
     invisible = "quali",
     unselect = 0.75,
     cex = 0.6,
     xlim = c(-5, 7),
     title = "Typologie des joueurs du Top 5 Européen (4 profils tactiques)",
     xlab = "Axe 1 : Profil Défensif (-) vs Offensif (+) [63.16%]",
     ylab = "Axe 2 : Finition pure (-) vs Création & Volume (+) [22.93%]")