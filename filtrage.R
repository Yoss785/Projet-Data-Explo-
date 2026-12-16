
# 1. Importation du fichier original

original <- read.csv(file.choose(), header = TRUE)

dim(original)


# 2. Filtrage des joueurs

# On retire les gardiens
filtre <- subset(original, Pos != "GK")

# On garde les joueurs ayant joue au moins 2160 minutes
filtre <- subset(filtre, Min >= 2160)

# Nombre de joueurs restants
nrow(filtre)


# 3. Selection des colonnes utiles

data <- filtre[, c("Player",
                   "Gls",
                   "Ast",
                   "Sh",
                   "SoT",
                   "Crs",
                   "TklW",
                   "Int",
                   "Pos",
                   "Comp",
                   "Age")]


# 4. Renommage des colonnes en francais

names(data) <- c("Joueur",
                 "Buts",
                 "Passes_Dec",
                 "Tirs",
                 "Tirs_Cadres",
                 "Centres",
                 "Tacles",
                 "Interceptions",
                 "Poste",
                 "Championnat",
                 "Tranche_Age")


# 5. Modification des postes

# On garde le poste principal du joueur
data$Poste <- sub(",.*", "", data$Poste)

data$Poste[data$Poste == "FW"] <- "Attaquant"
data$Poste[data$Poste == "MF"] <- "Milieu"
data$Poste[data$Poste == "DF"] <- "Defenseur"


# 6. Modification des championnats

# On retire le code du pays devant le championnat
data$Championnat <- sub("^[^ ]+ ", "", data$Championnat)

# On remplace les espaces par des underscores
data$Championnat <- gsub(" ", "_", data$Championnat)


# 7. Creation des tranches d'age

# Jeune : 22 ans ou moins
# Confirme : entre 23 et 28 ans
# Experimente : 29 ans ou plus

data$Tranche_Age <- ifelse(data$Tranche_Age <= 22,
                          "Jeune",
                   ifelse(data$Tranche_Age <= 28,
                          "Confirme",
                          "Experimente"))


# 8. Tri des joueurs par ordre alphabetique

data <- data[order(data$Joueur), ]


# 9. Verification du tableau final

dim(data)
sum(is.na(data))
sum(duplicated(data))
sum(duplicated(data$Joueur))

View(data)


# 10. Exportation du nouveau fichier CSV

write.csv2(data, "fichier504_filtre.csv", row.names = FALSE)

# Afficher le dossier ou le fichier a ete enregistre
getwd()
