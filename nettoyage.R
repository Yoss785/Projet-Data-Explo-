# 1. Chargement du fichier brut Kaggle
raw <- read.csv("players_data_light-2025_2026.csv", header = TRUE, sep = ",", dec = ".")

# 2. Filtrage : joueurs de champ titulaires (>= 2160 min) sans âge manquant ni doublons
df <- subset(raw, Pos != "GK" & Min >= 2160 & !is.na(Age))
df <- df[!duplicated(df$Player), ]

# 3. Nettoyage des variables qualitatives
# Poste principal (on garde ce qui précède la virgule si double poste, ex. "MF,FW" -> "MF")
poste_code <- sub(",.*", "", df$Pos)
df$Poste <- ifelse(poste_code == "FW", "Attaquant",
            ifelse(poste_code == "MF", "Milieu", "Defenseur"))

# Nom propre du championnat (on retire le préfixe pays "eng ", "es ", etc.)
df$Championnat <- gsub(" ", "_", sub("^[a-z]+ ", "", df$Comp))

# Discrétisation de l'âge en 3 tranches
df$Tranche_Age <- ifelse(df$Age < 23, "Jeune",
                  ifelse(df$Age <= 28, "Confirme", "Experimente"))

# 4. Sélection et renommage des 10 colonnes (7 quanti à gauche, 3 quali à droite)
Dataset <- df[, c("Gls", "Ast", "Sh", "SoT", "Crs", "TklW", "Int",
                  "Poste", "Championnat", "Tranche_Age")]
colnames(Dataset) <- c("Buts", "Passes_Dec", "Tirs", "Tirs_Cadres",
                       "Centres", "Tacles", "Interceptions",
                       "Poste", "Championnat", "Tranche_Age")
rownames(Dataset) <- df$Player

# 5. Tri alphabétique sur le nom des joueurs et export au format TP
Dataset <- Dataset[order(rownames(Dataset)), ]
write.table(Dataset, file = "joueurs_top5_europe_reel_2025_2026.csv",
            sep = ";", dec = ".", row.names = TRUE, col.names = NA)
