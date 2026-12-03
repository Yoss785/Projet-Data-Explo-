Dataset <- read.table("joueurs_top5_europe_2025_2026.csv", header = TRUE, row.names = 1, sep = ';', dec = '.')

# Déclarer les 3 variables qualitatives comme facteurs (comme dans le TP FrenchCities)
Dataset$Poste <- as.factor(Dataset$Poste)
Dataset$Championnat <- as.factor(Dataset$Championnat)
Dataset$Tranche_Age <- as.factor(Dataset$Tranche_Age)

str(Dataset)

