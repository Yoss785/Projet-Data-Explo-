# Projet Data Exploration - Football (saison 2025-2026)

# 1. Importation du CSV

data <- read.csv2(file.choose(), header = TRUE)
View(data)
head(data)
dim(data)
names(data)
str(data)


# 2. Preparation des donnees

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


# 3. Verification des donnees

sum(is.na(data))             # Valeurs manquantes
sum(duplicated(data))        # Lignes en double
sum(duplicated(data$Joueur)) # Noms en double

# On obtient 0 pour les trois, donc on garde les 504 joueurs


# 4. Analyse univariee quantitative

quanti <- data[, c("Buts", "Passes_Dec", "Tirs", "Tirs_Cadres",
                   "Centres", "Tacles", "Interceptions")]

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


# 5. Analyse univariee qualitative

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
