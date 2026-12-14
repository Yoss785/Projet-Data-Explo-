
#                ANALYSE BIVARIEE : QUALITATIVE/QUALITATIVE

joueurs <- read.csv2(file.choose(), header = TRUE)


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
