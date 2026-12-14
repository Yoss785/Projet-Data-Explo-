# ============================================================
# PROJET DATA EXPLORATION
# Analyse des joueurs des 5 grands championnats europeens
# Saison 2025-2026 
# ============================================================


# ============================================================
# 1. IMPORTATION DES DONNEES
# ============================================================

# Importer le fichier CSV en utilisant une fenetre de selection
# header = TRUE : la premiere ligne contient les noms des colonnes
data <- read.csv2(file.choose(), header = TRUE)

# Afficher le tableau de donnees
View(data)

# Afficher les 6 premieres lignes
head(data)

# Afficher le nombre de lignes et de colonnes
dim(data)

# Afficher les noms des variables
names(data)

# Afficher la structure et le type des variables
str(data)


# ============================================================
# 2. PREPARATION DES DONNEES
# ============================================================

# Convertir les variables qualitatives en facteurs
data$Poste <- as.factor(data$Poste)
data$Championnat <- as.factor(data$Championnat)

# La tranche d'age est une variable qualitative ordinale
# On definit un ordre logique entre les categories
data$Tranche_Age <- factor(
  data$Tranche_Age,
  levels = c("Jeune", "Confirme", "Experimente"),
  ordered = TRUE
)

# Verifier la structure apres conversion
str(data)

# Afficher un resume statistique du dataset
summary(data)


# ============================================================
# 3. VERIFICATION ET NETTOYAGE DES DONNEES
# ============================================================

# Compter le nombre de valeurs manquantes
sum(is.na(data))

# Compter le nombre de lignes en double
sum(duplicated(data))

# Compter le nombre de noms de joueurs en double
sum(duplicated(data$Joueur))

# Resultats : 0 valeur manquante et 0 doublon
# Aucune suppression de ligne n'est necessaire






# ============================================================
# 4. ANALYSE UNIVARIEE QUANTITATIVE
# ============================================================

# Creer un tableau contenant uniquement les 7 variables
# quantitatives du dataset
# Selection des 7 variables quantitatives
quanti <- data[, c("Buts",
                   "Passes_Dec",
                   "Tirs",
                   "Tirs_Cadres",
                   "Centres",
                   "Tacles",
                   "Interceptions")]


# ------------------------------------------------------------
# 4.1 Statistiques descriptives
# ------------------------------------------------------------

# Calculer pour chaque variable :
# Minimum, premier quartile, mediane,
# moyenne, troisieme quartile et maximum
summary(quanti)

# Calculer la variance de chaque variable
# sapply applique la fonction var a chaque colonne
sapply(quanti, var)

# Calculer l'ecart-type de chaque variable
# L'ecart-type mesure la dispersion des valeurs
sapply(quanti, sd)


# ------------------------------------------------------------
# 4.2 Histogrammes
# ------------------------------------------------------------

# Diviser la fenetre graphique en 3 lignes et 3 colonnes
par(mfrow = c(3, 3))

# Parcourir les 7 variables quantitatives
for (variable in names(quanti)) {
  
  # Generer un histogramme pour chaque variable
  hist(quanti[[variable]],
       main = variable,
       xlab = variable,
       ylab = "Effectif",
       col = "skyblue",
       border = "white")
}

# Retablir l'affichage normal des graphiques
par(mfrow = c(1, 1))


# ------------------------------------------------------------
# 4.3 Boites a moustaches (Boxplots)
# ------------------------------------------------------------

# Diviser la fenetre graphique en 3 lignes et 3 colonnes
par(mfrow = c(3, 3))

# Parcourir les 7 variables quantitatives
for (variable in names(quanti)) {
  
  # Generer une boite a moustaches pour chaque variable
  # Permet de visualiser les quartiles, la mediane,
  # la dispersion et les valeurs atypiques
  boxplot(quanti[[variable]],
          main = variable,
          ylab = variable,
          col = "skyblue")
}

# Retablir l'affichage normal des graphiques
par(mfrow = c(1, 1))





# ============================================================
# 5. ANALYSE UNIVARIEE QUALITATIVE
# ============================================================

# Selectionner les 3 variables qualitatives
quali <- data[, c("Poste",
                  "Championnat",
                  "Tranche_Age")]


# ------------------------------------------------------------
# 5.1 Effectifs
# ------------------------------------------------------------

# Compter le nombre de joueurs dans chaque categorie
table(data$Poste)
table(data$Championnat)
table(data$Tranche_Age)


# ------------------------------------------------------------
# 5.2 Frequences
# ------------------------------------------------------------

# Calculer les pourcentages de chaque categorie
# Arrondir les resultats a 2 decimales
round(prop.table(table(data$Poste)) * 100, 2)
round(prop.table(table(data$Championnat)) * 100, 2)
round(prop.table(table(data$Tranche_Age)) * 100, 2)


# ------------------------------------------------------------
# 5.3 Diagrammes en batons
# ------------------------------------------------------------

# Diviser la fenetre graphique en 2 lignes et 2 colonnes
par(mfrow = c(2, 2))

# Parcourir les 3 variables qualitatives
for (variable in names(quali)) {
  
  # Representer les effectifs de chaque categorie
  barplot(table(quali[[variable]]),
          main = variable,
          ylab = "Effectif",
          col = "skyblue",
          las = 2,
          cex.names = 0.8)
}

# Retablir l'affichage normal
par(mfrow = c(1, 1))