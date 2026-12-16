# Projet Data Exploration - Football, saison 2025-2026

# 0. Chargement des librairies et du CSV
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

print(summary(vars_quanti))
print(sapply(vars_quanti, var))
print(sapply(vars_quanti, sd))

par(mfrow = c(3, 3))
for (variable in names(vars_quanti)) {
  hist(vars_quanti[[variable]], main = variable,
       xlab = variable, ylab = "Effectif", col = "skyblue", border = "white")
}
par(mfrow = c(1, 1))

par(mfrow = c(3, 3))
for (variable in names(vars_quanti)) {
  boxplot(vars_quanti[[variable]], main = variable,
          ylab = variable, col = "skyblue")
}
par(mfrow = c(1, 1))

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

mat_cor <- cor(vars_quanti, method = "pearson")
print(round(mat_cor, 2))
corrplot(mat_cor, method = "color", type = "upper",
         tl.cex = 0.8, addCoef.col = "black", number.cex = 0.7)

print(cor.test(data$Buts, data$Passes_Dec, method = "pearson"))
print(cor.test(data$Buts, data$Passes_Dec, method = "spearman", exact = FALSE))

p_qq <- ggplot(data, aes(x = Buts, y = Passes_Dec)) +
  geom_point(alpha = 0.6, color = "steelblue") +
  geom_smooth(method = "lm", formula = y ~ x, color = "red", se = FALSE) +
  theme_minimal() +
  labs(title = "Relation entre les buts et les passes decisives",
       x = "Buts", y = "Passes decisives")
print(p_qq)


# 3. Analyse bivariee : quanti x quali

stats_groupe <- do.call(rbind, lapply(split(data$Buts, data$Poste), function(x) {
  c(Effectif = length(x), Moyenne = mean(x), Mediane = median(x), Ecart_Type = sd(x))
}))
print(round(stats_groupe, 2))

anova_res <- aov(Buts ~ Poste, data = data)
print(shapiro.test(residuals(anova_res)))
print(fligner.test(Buts ~ Poste, data = data))
print(summary(anova_res))
print(kruskal.test(Buts ~ Poste, data = data))

p_qqual <- ggplot(data, aes(x = Poste, y = Buts, fill = Poste)) +
  geom_boxplot() +
  theme_minimal() +
  labs(title = "Nombre de buts selon le poste", y = "Buts") +
  theme(legend.position = "none")
print(p_qqual)


# 4. Analyse bivariee : quali x quali

tab_cont <- table(data$Poste, data$Championnat)
print(tab_cont)
print(round(prop.table(tab_cont, margin = 1) * 100, 2))

test_chi2 <- suppressWarnings(chisq.test(tab_cont))
print(test_chi2$expected)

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

# MODIF 1 : Projection des joueurs coloree par Poste (au lieu de cos2)
print(fviz_pca_ind(res_pca, geom.ind = "point",
                   habillage = data$Poste,
                   addEllipses = TRUE, ellipse.level = 0.68,
                   palette = c("#B91C1C", "#2563EB", "#16A34A"),
                   ggtheme = theme_minimal(),
                   title = "ACP - Projection des joueurs par Poste"))


# 6. Clustering

data_scaled <- scale(data_acp)

# Methode du coude
set.seed(123)
print(fviz_nbclust(data_scaled, kmeans, method = "wss", k.max = 10,
                   nstart = 25, iter.max = 100) + labs(title = "Methode du coude"))

# Methode de la silhouette
set.seed(123)
print(fviz_nbclust(data_scaled, kmeans, method = "silhouette", k.max = 10,
                   nstart = 25, iter.max = 100) + labs(title = "Methode de la silhouette"))

# K-means avec k = 4
set.seed(123)
k_choisi <- 4
res_km <- kmeans(data_scaled, centers = k_choisi, nstart = 25, iter.max = 100)
print(res_km$size)
print(res_km$betweenss / res_km$totss)

# Attribution automatique des 4 noms tactiques
data_clustered <- data
ordre_dim1 <- order(tapply(res_pca$ind$coord[, 1], res_km$cluster, mean))
data_clustered$Cluster <- factor(res_km$cluster,
                                 levels = ordre_dim1,
                                 labels = c("Defenseurs recuperateurs",
                                            "Milieux polyvalents / Relanceurs",
                                            "Milieux createurs / Projection",
                                            "Attaquants & Finisseurs"))

joueurs_stars <- c("Yamal", "Olise", "Díaz", "Mbappé", "Haaland", "Kane",
                   "Rice", "Kimmich", "Tchouaméni", "Saliba", "Koundé")

noms_propres <- rownames(res_pca$ind$coord)
for (nom in joueurs_stars) {
  idx <- grep(nom, noms_propres)
  if (length(idx) == 1) noms_propres[idx] <- nom
}
rownames(res_pca$ind$coord) <- noms_propres

# Affichage des 504 joueurs + enveloppes convexes + noms des 11 joueurs repères
p_clust <- fviz_pca_ind(res_pca,
                        geom.ind = "point",
                        habillage = data_clustered$Cluster,
                        addEllipses = TRUE,
                        ellipse.type = "convex",
                        palette = c("#2563EB", "#111827", "#16A34A", "#DC2626"),
                        pointsize = 1.6,
                        alpha.ind = 0.45,
                        ggtheme = theme_minimal(),
                        title = "Typologie des joueurs du Top 5 Europeen (4 profils tactiques)",
                        xlab = "Dim 1 : Profil Defensif (-) vs Offensif (+) [53.6%]",
                        ylab = "Dim 2 : Finition pure (-) vs Creation & Volume (+) [21%]")

df_stars <- as.data.frame(res_pca$ind$coord[joueurs_stars, 1:2])
df_stars$Nom <- rownames(df_stars)
df_stars$Cluster <- data_clustered$Cluster[match(joueurs_stars, rownames(res_pca$ind$coord))]

print(p_clust +
        geom_point(data = df_stars, aes(x = Dim.1, y = Dim.2, color = Cluster), size = 2.8) +
        ggrepel::geom_text_repel(data = df_stars, aes(x = Dim.1, y = Dim.2, label = Nom, color = Cluster),
                                 size = 3.8, fontface = "bold", show.legend = FALSE))

# Statistiques moyennes par cluster et croisement avec les postes
profil_clusters <- aggregate(vars_quanti, by = list(Cluster = data_clustered$Cluster), FUN = mean)
profil_clusters[, noms_quanti] <- round(profil_clusters[, noms_quanti], 2)
print(profil_clusters)

print(table(data_clustered$Cluster, data_clustered$Poste))
print(round(prop.table(table(data_clustered$Cluster, data_clustered$Poste), 1) * 100, 2))
