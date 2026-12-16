# Projet Data Exploration - Football, saison 2025-2026

# 0. Chargement des librairies et du CSV
# A installer une seule fois si necessaire :
# install.packages(c("ggplot2", "FactoMineR", "factoextra", "corrplot"))

library(ggplot2)
library(FactoMineR)
library(factoextra)
library(corrplot)

fichier <- if (file.exists("fichier504.csv")) "fichier504.csv" else file.choose()
data <- read.csv2(fichier, header = TRUE, stringsAsFactors = FALSE)

# On selectionne les variables utiles sans le nom du joueur
noms_quanti <- c("Buts", "Passes_Dec", "Tirs", "Tirs_Cadres",
                 "Centres", "Tacles", "Interceptions")
noms_quali <- c("Poste", "Championnat", "Tranche_Age")

if (!all(c("Joueur", noms_quanti, noms_quali) %in% names(data))) {
  stop("Colonnes incorrectes : selectionner fichier504.csv (separateur ;).")
}

print(dim(data))
print(names(data))
print(head(data))
str(data)

# Le poste et le championnat sont nominaux, la tranche d'age est ordinale
data$Poste <- factor(data$Poste)
data$Championnat <- factor(data$Championnat)
data$Tranche_Age <- factor(data$Tranche_Age,
                            levels = c("Jeune", "Confirme", "Experimente"),
                            ordered = TRUE)

# Verification des donnees
print(c(Valeurs_manquantes = sum(is.na(data)),
        Lignes_en_double = sum(duplicated(data)),
        Noms_en_double = sum(duplicated(data$Joueur))))

vars_quanti <- data[, noms_quanti]
vars_quali <- data[, noms_quali]

stopifnot(all(vapply(vars_quanti, is.numeric, logical(1))))
stopifnot(!anyNA(data), !anyDuplicated(data), !anyDuplicated(data$Joueur))
stopifnot(all(as.matrix(vars_quanti) >= 0), all(data$Tirs_Cadres <= data$Tirs))
stopifnot(all(vapply(vars_quanti, sd, numeric(1)) > 0))

# 1. Analyse univariee

# Statistiques descriptives et dispersion
print(summary(vars_quanti))
print(sapply(vars_quanti, var))
print(sapply(vars_quanti, sd))

# Histogrammes des sept variables
par(mfrow = c(3, 3))
for (variable in names(vars_quanti)) {
  hist(vars_quanti[[variable]], main = variable,
       xlab = variable, ylab = "Effectif", col = "skyblue", border = "white")
}
par(mfrow = c(1, 1))

# Boxplots pour observer les quartiles et les valeurs atypiques
par(mfrow = c(3, 3))
for (variable in names(vars_quanti)) {
  boxplot(vars_quanti[[variable]], main = variable,
          ylab = variable, col = "skyblue")
}
par(mfrow = c(1, 1))

# Effectifs et frequences des trois variables qualitatives
for (variable in names(vars_quali)) {
  effectifs <- table(vars_quali[[variable]])
  print(variable)
  print(effectifs)
  print(round(prop.table(effectifs) * 100, 2))
}

par(mfrow = c(2, 2), mar = c(7, 4, 3, 1))
for (variable in names(vars_quali)) {
  barplot(table(vars_quali[[variable]]), main = variable,
          ylab = "Effectif", col = "skyblue", las = 2, cex.names = 0.8)
}
par(mfrow = c(1, 1), mar = c(5.1, 4.1, 4.1, 2.1))


# 2. Analyse bivariee : quanti x quanti

# Matrice de correlation de Pearson
mat_cor <- cor(vars_quanti, method = "pearson")
print(round(mat_cor, 2))
corrplot(mat_cor, method = "color", type = "upper",
         tl.cex = 0.8, addCoef.col = "black", number.cex = 0.7)

# Relation entre les buts et les passes decisives (paire du script initial)
print(cor.test(data$Buts, data$Passes_Dec, method = "pearson"))
# Spearman permet aussi d'etudier une association monotone sans normalite
print(cor.test(data$Buts, data$Passes_Dec, method = "spearman", exact = FALSE))

p_qq <- ggplot(data, aes(x = Buts, y = Passes_Dec)) +
  geom_point(alpha = 0.6, color = "steelblue") +
  geom_smooth(method = "lm", formula = y ~ x, color = "red", se = FALSE) +
  theme_minimal() +
  labs(title = "Relation entre les buts et les passes decisives",
       x = "Buts", y = "Passes decisives")
print(p_qq)


# 3. Analyse bivariee : quanti x quali

# Comparaison du nombre de buts selon le poste
stats_groupe <- do.call(rbind, lapply(split(data$Buts, data$Poste), function(x) {
  c(Effectif = length(x), Moyenne = mean(x), Mediane = median(x), Ecart_Type = sd(x))
}))
print(round(stats_groupe, 2))

# Verification des conditions de l'ANOVA : normalite des residus et variances
anova_res <- aov(Buts ~ Poste, data = data)
print(shapiro.test(residuals(anova_res)))
print(fligner.test(Buts ~ Poste, data = data))
print(summary(anova_res))

# Test non parametrique, utile avec des distributions asymetriques
print(kruskal.test(Buts ~ Poste, data = data))

p_qqual <- ggplot(data, aes(x = Poste, y = Buts, fill = Poste)) +
  geom_boxplot() +
  theme_minimal() +
  labs(title = "Nombre de buts selon le poste", y = "Buts") +
  theme(legend.position = "none")
print(p_qqual)


# 4. Analyse bivariee : quali x quali

# Relation entre le poste et le championnat
tab_cont <- table(data$Poste, data$Championnat)
print(tab_cont)
print(round(prop.table(tab_cont, margin = 1) * 100, 2))

test_chi2 <- suppressWarnings(chisq.test(tab_cont))
print(test_chi2$expected)

# On verifie les effectifs theoriques avant d'interpreter le test
if (any(test_chi2$expected < 1) || mean(test_chi2$expected < 5) > 0.20) {
  set.seed(123)
  test_chi2 <- chisq.test(tab_cont, simulate.p.value = TRUE, B = 10000)
}
print(test_chi2)

p_qualqual <- ggplot(data, aes(x = Poste, fill = Championnat)) +
  geom_bar(position = "fill") +
  theme_minimal() +
  labs(title = "Repartition des championnats selon le poste",
       x = "Poste", y = "Proportion")
print(p_qualqual)


# 5. ACP (analyse en composantes principales)

# On centre et reduit les variables pour tenir compte de leurs echelles
data_acp <- vars_quanti
rownames(data_acp) <- data$Joueur
res_pca <- PCA(data_acp, scale.unit = TRUE, ncp = ncol(data_acp), graph = FALSE)

# Inertie expliquee par chaque axe
print(get_eigenvalue(res_pca))
print(fviz_eig(res_pca, addlabels = TRUE, main = "Eboulis des valeurs propres"))

# Cercle des correlations
print(fviz_pca_var(res_pca, col.var = "cos2",
                   gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
                   repel = TRUE, title = "ACP - Cercle des correlations"))

# Projection des joueurs sur les deux premiers axes
print(fviz_pca_ind(res_pca, geom.ind = "point", col.ind = "cos2",
                   gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
                   title = "ACP - Projection des joueurs"))


# 6. Clustering

# K-means utilise les sept variables centrees et reduites
data_scaled <- scale(data_acp)

# Methode du coude pour comparer plusieurs nombres de groupes
set.seed(123)
print(fviz_nbclust(data_scaled, kmeans, method = "wss", k.max = 10,
                   nstart = 25, iter.max = 100) + labs(title = "Methode du coude"))

# La silhouette donne un autre indicateur pour comparer les partitions
set.seed(123)
print(fviz_nbclust(data_scaled, kmeans, method = "silhouette", k.max = 10,
                   nstart = 25, iter.max = 100) + labs(title = "Methode de la silhouette"))

# On conserve les 4 groupes du script initial, a justifier avec les graphiques
set.seed(123)
k_choisi <- 4
res_km <- kmeans(data_scaled, centers = k_choisi, nstart = 25, iter.max = 100)
print(res_km$size)
print(res_km$betweenss / res_km$totss)

# Projection des clusters sur les axes de l'ACP
print(fviz_cluster(res_km, data = data_scaled,
                   palette = "jco", geom = "point", ellipse.type = "convex",
                   ggtheme = theme_minimal(),
                   main = paste("Clustering K-means (k =", k_choisi, ")")))

# On retrouve le groupe de chaque joueur et on compare les profils
data_clustered <- data
data_clustered$Cluster <- factor(res_km$cluster)

profil_clusters <- aggregate(vars_quanti, by = list(Cluster = data_clustered$Cluster), FUN = mean)
profil_clusters[, noms_quanti] <- round(profil_clusters[, noms_quanti], 2)
print(profil_clusters)

# Repartition des postes dans chaque cluster
print(table(data_clustered$Cluster, data_clustered$Poste))
print(round(prop.table(table(data_clustered$Cluster, data_clustered$Poste), 1) * 100, 2))
