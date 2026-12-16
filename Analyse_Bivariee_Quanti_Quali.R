#Analyse bivariée Quanti Quali
setwd("~/Documents/Obsidian/Études/Ing 1 Info/Data Exploration/Projet")
dataCsv <- read.csv2("Joueurs_top5_europe_2025_2026.csv", header = TRUE, sep = ";" )

#Hypotheses

#1- Les attaquants plus agées sont ils plus cliniques devant le but?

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
#pas de relation lineaire entre age et efficacité


#2- Le style défensif (tacles vs interceptions) varie-t-il selon le championnat ?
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
#Variance expliquée négligeable et ecart faible entre les moyennes, alors non

#3- La précision des tirs dépend-elle du poste ?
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

#variance expliquée significative et ecart lineaire entre les postes (defenseurs->millieux->attaquants)
