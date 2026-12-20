# ==============================================================================
# PROJET DATA EXPLORATION - FOOTBALL (SAISON 2025-2026)
# ==============================================================================

# Chargement des packages nécessaires pour l'ACP et le Clustering
library(FactoMineR)
library(factoextra)
library(ggplot2)
library(ggrepel)


# ==============================================================================
# 1. Importation du CSV
# ==============================================================================

data <- read.csv2(file.choose(), header = TRUE)
View(data)
head(data)
dim(data)
names(data)
str(data)

# Alias pour les parties suivantes (évite de re-sélectionner le même CSV)
dataCsv <- data
joueurs <- data
tab <- data


# ==============================================================================
# 2. Preparation des donnees
# ==============================================================================

# On transforme les colonnes de texte en categories
data$Poste <- as.factor(data$Poste)
data$Championnat <- as.factor(data$Championnat)

# On fixe l'ordre des tranches d'age
data$Tranche_Age <- factor(
  data$Tranche_Age,
  levels = c("Jeune", "Confirme", "Experimente"),
  ordered = TRUE
)

str(data)
summary(data)


# ==============================================================================
# 3. Verification des donnees
# ==============================================================================

sum(is.na(data))             # Valeurs manquantes
sum(duplicated(data))        # Lignes en double
sum(duplicated(data$Joueur)) # Noms en double

# On obtient 0 pour les trois, donc on garde les 504 joueurs


# ==============================================================================
# 4. Analyse univariee quantitative
# ==============================================================================

noms_quanti <- c("Buts", "Passes_Dec", "Tirs", "Tirs_Cadres",
                 "Centres", "Tacles", "Interceptions")
quanti <- data[, noms_quanti]
vars_quanti <- quanti

# 4.1 Statistiques descriptives

summary(quanti)

# sapply permet de faire le calcul sur chaque colonne
sapply(quanti, var)
sapply(quanti, sd)

# 4.2 Histogrammes

par(mfrow = c(3, 3))

# Un graphique par variable pour voir la repartition des valeurs
for (variable in names(quanti)) {
  hist(quanti[[variable]],
       main = variable,
       xlab = variable,
       ylab = "Effectif",
       col = "skyblue",
       border = "white")
}

par(mfrow = c(1, 1))

# 4.3 Boxplots

par(mfrow = c(3, 3))

# Pour voir la dispersion et reperer les valeurs atypiques
for (variable in names(quanti)) {
  boxplot(quanti[[variable]],
          main = variable,
          ylab = variable,
          col = "skyblue")
}

par(mfrow = c(1, 1))


# ==============================================================================
# 5. Analyse univariee qualitative
# ==============================================================================

quali <- data[, c("Poste", "Championnat", "Tranche_Age")]

# 5.1 Effectifs : nombre de joueurs par categorie

table(data$Poste)
table(data$Championnat)
table(data$Tranche_Age)

# 5.2 Frequences en pourcentage

round(prop.table(table(data$Poste)) * 100, 2)
round(prop.table(table(data$Championnat)) * 100, 2)
round(prop.table(table(data$Tranche_Age)) * 100, 2)

# 5.3 Diagrammes en batons

par(mfrow = c(2, 2))

# On utilise les effectifs pour tracer les 3 diagrammes
for (variable in names(quali)) {
  barplot(table(quali[[variable]]),
          main = variable,
          ylab = "Effectif",
          col = "skyblue",
          las = 2,
          cex.names = 0.8)
}

par(mfrow = c(1, 1))


# ==============================================================================
#                 ANALYSE BIVARIEE : QUANTITATIVE/QUANTITATIVE
# ==============================================================================

quanti = tab[, c("Buts","Passes_Dec","Tirs","Tirs_Cadres","Centres","Tacles","Interceptions")]

# Traçage de la boite de Tukey

par(mar = c(8, 4, 2, 1)) # D'abord on va tirer l'affichage pour mieux voir les noms sur l'axe X
boxplot(scale(quanti), las = 2, col = rainbow(7), main = "Dispersion des variables quantitatives (centrées-réduites)", ylab = "Variables centrées-réduites")
par(mar = c(5, 4, 4, 2))

# Matrice de corrélation linéaire

mat_cor <- cor(quanti)
print(round(mat_cor, 2))

# Affichage de la régression linéaire

plot(quanti$Tirs, quanti$Buts, main = "Nombre de buts en fonction du nombre de tirs", xlab = "Tirs", ylab = "Buts", pch = 19, col = "steelblue")
modele <- lm(Buts ~ Tirs, data = quanti)
abline(modele, col = "red", lwd = 2)
summary(modele)

# Vérifier les 3 hypothèses :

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


# ==============================================================================
#                 Analyse bivariée Quanti Quali
# ==============================================================================

# setwd("~/Documents/Obsidian/Études/Ing 1 Info/Data Exploration/Projet")
# dataCsv <- read.csv2("Joueurs_top5_europe_2025_2026.csv", header = TRUE, sep = ";" )

# Hypotheses

# 1- Les attaquants plus agées sont ils plus cliniques devant le but?

dbAtt <- subset(dataCsv, Poste == "Attaquant" & Tirs >= 10)
dbAtt$Efficacite <- dbAtt$Buts / dbAtt$Tirs
dbAtt$Tranche_Age <- factor(dbAtt$Tranche_Age, levels = c("Jeune", "Confirme", "Experimente"))
table(dbAtt$Tranche_Age)
tapply(dbAtt$Efficacite, dbAtt$Tranche_Age, mean)

hyp1 <- lm(Efficacite ~ Tranche_Age , data = dbAtt)
ANOVA1 <- anova(hyp1)
print(ANOVA1)

eta_carre1_2 <- ANOVA1$`Sum Sq`[1] / sum(ANOVA1$`Sum Sq`)
eta_carre1_2
boxplot(Efficacite * 100 ~ Tranche_Age, data = dbAtt,
        main = "Efficacité devant le but selon l'âge (Attaquants, Tirs >= 10)",
        xlab = "Tranche d'âge",
        ylab = "Buts / Tirs en %",
        col = c("#AED6F1", "#5DADE2", "#2874A6"),
        border = "#1B4F72")

moyennes <- tapply(dbAtt$Efficacite * 100, dbAtt$Tranche_Age, mean, na.rm = TRUE)
points(1:length(moyennes), moyennes, pch = 18, col = "red", cex = 1.6)
moyennes
# pas de relation lineaire entre age et efficacité

# 2- Le style défensif (tacles vs interceptions) varie-t-il selon le championnat ?
dbDef <- subset(dataCsv, (Tacles + Interceptions) >= 15)
dbDef$Style_Def <- dbDef$Tacles / (dbDef$Tacles + dbDef$Interceptions)
dbDef$Championnat <- as.factor(dbDef$Championnat)

table(dbDef$Championnat)
tapply(dbDef$Style_Def, dbDef$Championnat, mean)

hyp2 <- lm(Style_Def ~ Championnat, data = dbDef)
ANOVA2 <- anova(hyp2)
print(ANOVA2)

eta_carre2 <- ANOVA2$`Sum Sq`[1] / sum(ANOVA2$`Sum Sq`)
eta_carre2

boxplot(Style_Def * 100 ~ Championnat, data = dbDef,
        main = "Part des tacles dans les actions défensives selon le championnat",
        xlab = "Championnat",
        ylab = "Tacles / (Tacles + Interceptions) en %",
        col = c("#F9E79F", "#F5B7B1", "#AED6F1", "#A9DFBF", "#D2B4DE"),
        border = "#2C3E50",
        las = 1)

moyennes2 <- tapply(dbDef$Style_Def * 100, dbDef$Championnat, mean, na.rm = TRUE)
points(1:length(moyennes2), moyennes2, pch = 18, col = "red", cex = 1.6)
moyennes2
# Variance expliquée négligeable et ecart faible entre les moyennes, alors non

# 3- La précision des tirs dépend-elle du poste ?
dbTirs <- subset(dataCsv, Tirs >= 10)
dbTirs$Precision <- dbTirs$Tirs_Cadres / dbTirs$Tirs
dbTirs$Poste <- factor(dbTirs$Poste, levels = c("Defenseur", "Milieu", "Attaquant"))

table(dbTirs$Poste)
tapply(dbTirs$Precision, dbTirs$Poste, mean)

hyp3 <- lm(Precision ~ Poste, data = dbTirs)
ANOVA3 <- anova(hyp3)
print(ANOVA3)

eta_carre3 <- ANOVA3$`Sum Sq`[1] / sum(ANOVA3$`Sum Sq`)
eta_carre3

boxplot(Precision * 100 ~ Poste, data = dbTirs,
        main = "Précision des tirs selon le poste (Tirs >= 10)",
        xlab = "Poste",
        ylab = "Tirs cadrés / Tirs en %",
        col = c("#A9DFBF", "#52BE80", "#1E8449"),
        border = "#145A32",
        las = 1)

moyennes3 <- tapply(dbTirs$Precision * 100, dbTirs$Poste, mean, na.rm = TRUE)
points(1:length(moyennes3), moyennes3, pch = 18, col = "red", cex = 1.6)
moyennes3
# variance expliquée significative et ecart lineaire entre les postes (defenseurs->millieux->attaquants)


# ==============================================================================
#                ANALYSE BIVARIEE : QUALITATIVE/QUALITATIVE
# ==============================================================================

# 1er CROISEMENT : POSTE / CHAMPIONNAT

tab <- table(joueurs$Poste, joueurs$Championnat)
print(tab)

# Calcul des pourcentages par championnat

pourcentages <- prop.table(tab, margin = 2) * 100
print(round(pourcentages, 2))

# Représentation graphique de la répartition des postes par championnat

barplot(pourcentages,
        beside = FALSE,
        col = c("orange", "blue", "green"),
        legend.text = TRUE,
        main = "Répartition des postes par championnat",
        xlab = "Championnat",
        ylab = "Pourcentage (%)",
        ylim = c(0, 100))

# Test du Khi-deux : Existe-t-il un lien entre le poste et le championnat ?

test_chi2 <- chisq.test(tab)
print(test_chi2)

# Vérification des effectifs théoriques

print(test_chi2$expected)


# 2ème CROISEMENT : POSTE / TRANCHE D'AGE

tab_age <- table(joueurs$Poste, joueurs$Tranche_Age)
print(tab_age)

# Calcul des pourcentages par tranche d'âge

pourcentages_age <- prop.table(tab_age, margin = 2) * 100
print(round(pourcentages_age, 2))

# Représentation graphique de la répartition des postes selon l'âge

barplot(pourcentages_age,
        beside = FALSE,
        col = c("orange", "blue", "green"),
        legend.text = TRUE,
        main = "Répartition des postes selon l'âge",
        xlab = "Tranche d'âge",
        ylab = "Pourcentage (%)",
        ylim = c(0, 100))

# Test du Khi-deux : Existe-t-il un lien entre le poste et la tranche d'âge ?

test_chi2_age <- chisq.test(tab_age)
print(test_chi2_age)

# Vérification des effectifs théoriques

print(test_chi2_age$expected)


# 3ème CROISEMENT : CHAMPIONNAT / TRANCHE D'AGE

tab_champ_age <- table(joueurs$Championnat, joueurs$Tranche_Age)
print(tab_champ_age)

# Calcul des pourcentages par championnat

pourcentages_champ_age <- prop.table(tab_champ_age, margin = 1) * 100
print(round(pourcentages_champ_age, 2))

# Représentation graphique de la répartition des âges par championnat
barplot(
  t(pourcentages_champ_age),
  beside = FALSE,
  col = c("orange", "blue", "green"),
  legend.text = TRUE,
  main = "Répartition des âges par championnat",
  xlab = "Championnat",
  ylab = "Pourcentage (%)",
  ylim = c(0, 100)
)

# Test du Khi-deux : Existe-t-il un lien entre le championnat et la tranche d'âge ?

test_chi2_champ_age <- chisq.test(tab_champ_age)
print(test_chi2_champ_age)

# Vérification des effectifs théoriques

print(test_chi2_champ_age$expected)


# ==============================================================================
# 5. ACP (analyse en composantes principales)
# ==============================================================================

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


# ==============================================================================
# 6. Clustering
# ==============================================================================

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
