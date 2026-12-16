# 0. CHARGEMENT DES LIBRAIRIES ET DES DONNÉES

library(tidyverse)
library(ggplot2)
library(FactoMineR)
library(factoextra)
library(corrplot)
library(gridExtra)

# Chargement du jeu de données principal nettoyé

data <- read.csv("joueurs_top5_europe_2025_2026.csv", sep = ",", header = TRUE, stringsAsFactors = TRUE)

# Vérification rapide de la structure
str(data)
summary(data)



# 1. ANALYSE UNIVARIÉE 

# Sélection des variables quantitatives et qualitatives clés
vars_quanti <- data %>% select(where(is.numeric))
vars_quali <- data %>% select(where(is.factor))

# Résumés statistiques univariés
summary(vars_quanti)
lapply(vars_quali, table)

# Visualisations univariées : Histogrammes, Boxplots et Diagrammes en barres
# Exemple sur les variables principales (à adapter selon les colonnes exactes du CSV)
dev.new()
par(mfrow = c(2, 4))
for (col in names(vars_quanti)[1:min(7, ncol(vars_quanti))]) {
  hist(vars_quanti[[col]], main = paste("Histogramme de", col), xlab = col, col = "skyblue", border = "white")
}

dev.new()
par(mfrow = c(2, 4))
for (col in names(vars_quanti)[1:min(7, ncol(vars_quanti))]) {
  boxplot(vars_quanti[[col]], main = paste("Boxplot de", col), col = "lightgreen")
}

dev.new()
par(mfrow = c(1, 3))
for (col in names(vars_quali)[1:min(3, ncol(vars_quali))]) {
  barplot(table(vars_quali[[col]]), main = paste("Répartition :", col), col = "coral", las = 2)
}
par(mfrow = c(1, 1)) # Réinitialisation de la fenêtre graphique

# 2. ANALYSE BIVARIÉE : QUANTI x QUANTI 

# Matrice de corrélation
mat_cor <- cor(vars_quanti, use = "complete.obs")
print(round(mat_cor, 2))

dev.new()
corrplot(mat_cor, method = "color", type = "upper", tl.cex = 0.8, addCoef.col = "black", number.cex = 0.7)

# Nuages de points et tests de corrélation (exemples sur les 2 premières variables)
if (ncol(vars_quanti) >= 2) {
  v1 <- names(vars_quanti)[1]
  v2 <- names(vars_quanti)[2]
  
  print(cor.test(vars_quanti[[v1]], vars_quanti[[v2]]))
  
  p_qq <- ggplot(data, aes_string(x = v1, y = v2)) +
    geom_point(alpha = 0.6, color = "steelblue") +
    geom_smooth(method = "lm", color = "red", se = FALSE) +
    theme_minimal() +
    labs(title = paste("Relation entre", v1, "et", v2))
  print(p_qq)
}

# 3. ANALYSE BIVARIÉE : QUANTI x QUALI 

if (ncol(vars_quanti) >= 1 && ncol(vars_quali) >= 1) {
  v_num <- names(vars_quanti)[1]
  v_cat <- names(vars_quali)[1]
  
  # Statistiques par groupe
  stats_groupe <- data %>%
    group_by(.data[[v_cat]]) %>%
    summarise(
      Effectif = n(),
      Moyenne = mean(.data[[v_num]], na.rm = TRUE),
      Mediane = median(.data[[v_num]], na.rm = TRUE),
      Ecart_Type = sd(.data[[v_num]], na.rm = TRUE)
    )
  print(stats_groupe)
  
  # Test ANOVA / Kruskal-Wallis
  anova_res <- aov(as.formula(paste(v_num, "~", v_cat)), data = data)
  print(summary(anova_res))
  print(kruskal.test(as.formula(paste(v_num, "~", v_cat)), data = data))
  
  # Boxplot comparatif
  p_qqual <- ggplot(data, aes_string(x = v_cat, y = v_num, fill = v_cat)) +
    geom_boxplot() +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    labs(title = paste("Distribution de", v_num, "selon", v_cat))
  print(p_qqual)
}


# 4. ANALYSE BIVARIÉE : QUALI x QUALI 

if (ncol(vars_quali) >= 2) {
  q1 <- names(vars_quali)[1]
  q2 <- names(vars_quali)[2]
  
  # Tableau de contingence et profils
  tab_cont <- table(data[[q1]], data[[q2]])
  print(tab_cont)
  print(prop.table(tab_cont, margin = 1) * 100) # Profils lignes (%)
  
  # Test du Chi-2
  test_chi2 <- chisq.test(tab_cont)
  print(test_chi2)
  
  # Diagramme en barres empilées (proportions)
  p_qualqual <- ggplot(data, aes_string(x = q1, fill = q2)) +
    geom_bar(position = "fill") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    labs(title = paste("Répartition de", q2, "par", q1), y = "Proportion")
  print(p_qualqual)
}


# 5. ACP

# On ne garde que les colonnes numériques sans valeurs manquantes
data_acp <- na.omit(vars_quanti)

res_pca <- PCA(data_acp, scale.unit = TRUE, ncp = 5, graph = FALSE)

# Valeurs propres (inertie)
print(get_eigenvalue(res_pca))

dev.new()
print(fviz_eig(res_pca, addlabels = TRUE, ylim = c(0, 50), main = "Éboulis des valeurs propres"))

# Cercle des corrélations (Variables)
dev.new()
print(fviz_pca_var(res_pca, col.var = "cos2",
                   gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
                   repel = TRUE,
                   title = "ACP - Cercle des corrélations"))

# Projection des individus
dev.new()
print(fviz_pca_ind(res_pca, geom.ind = "point", col.ind = "cos2",
                   gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
                   title = "ACP - Projection des joueurs"))


# 6. CLUSTERING / SEGMENTATION 

# Centrage et réduction des données numériques
data_scaled <- scale(data_acp)

# Détermination du nombre optimal de clusters (Méthode du coude)
dev.new()
print(fviz_nbclust(data_scaled, kmeans, method = "wss") +
        labs(title = "Méthode du coude pour K-means"))

# Application du K-means (par exemple avec k = 4 clusters)
set.seed(123)
k_optimal <- 4
res_km <- kmeans(data_scaled, centers = k_optimal, nstart = 25)

# Visualisation des clusters sur le plan factoriel de l'ACP
dev.new()
print(fviz_cluster(res_km, data = data_scaled,
                   palette = "jco",
                   geom = "point",
                   ellipse.type = "convex",
                   ggtheme = theme_minimal(),
                   main = paste("Clustering K-means (k =", k_optimal, ")")))

# Ajout des clusters au jeu de données pour profilage
data_clustered <- data[complete.cases(vars_quanti), ]
data_clustered$Cluster <- as.factor(res_km$cluster)

# Moyenne des variables par cluster
profil_clusters <- data_clustered %>%
  group_by(Cluster) %>%
  summarise(across(where(is.numeric), mean, na.rm = TRUE))
print(profil_clusters)
