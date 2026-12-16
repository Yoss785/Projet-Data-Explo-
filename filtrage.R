# Importation du fichier original
original <- read.csv(file.choose())

# Exclusion des gardiens
filtre <- subset(original, Pos != "GK")

# On garde les joueurs ayant joue au moins 2160 minutes
filtre <- subset(filtre, Min >= 2160)

# Verification du nombre de joueurs
nrow(filtre)
