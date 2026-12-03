import pandas as pd

# 1. Chargement du fichier brut Kaggle
df = pd.read_csv("players_data_light-2025_2026.csv")

# 2. Filtrage : joueurs de champ titulaires (>= 2160 min) sans âge manquant ni doublons
sub = (
    df[(df["Pos"] != "GK") & (df["Min"] >= 2160)]
    .dropna(subset=["Age"])
    .drop_duplicates(subset=["Player"], keep="first")
    .copy()
)

# 3. Nettoyage des variables qualitatives
# Poste principal (on garde ce qui précède la virgule si double poste, ex. "MF,FW" -> "MF")
pos_map = {"FW": "Attaquant", "MF": "Milieu", "DF": "Defenseur"}
sub["Poste"] = sub["Pos"].str.split(",").str[0].map(pos_map)

# Nom propre du championnat
comp_map = {
    "eng Premier League": "Premier_League",
    "es La Liga": "La_Liga",
    "fr Ligue 1": "Ligue_1",
    "it Serie A": "Serie_A",
    "de Bundesliga": "Bundesliga",
}
sub["Championnat"] = sub["Comp"].map(comp_map)

# Discrétisation de l'âge en 3 tranches
sub["Tranche_Age"] = pd.cut(
    sub["Age"],
    bins=[0, 22, 28, 100],
    labels=["Jeune", "Confirme", "Experimente"],
)

# 4. Sélection et renommage des 10 colonnes (7 quanti à gauche, 3 quali à droite)
cols_src = [
    "Player", "Gls", "Ast", "Sh", "SoT", "Crs", "TklW", "Int",
    "Poste", "Championnat", "Tranche_Age",
]
clean = sub[cols_src].copy()
clean.columns = [
    "Joueur", "Buts", "Passes_Dec", "Tirs", "Tirs_Cadres",
    "Centres", "Tacles", "Interceptions",
    "Poste", "Championnat", "Tranche_Age",
]

# 5. Tri alphabétique sur le nom des joueurs et export au format compatible avec R
clean = clean.sort_values("Joueur").reset_index(drop=True)
clean.to_csv("joueurs_top5_europe_2025_2026.csv", sep=";", index=False, encoding="utf-8")
