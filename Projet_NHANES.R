# Partie 1 - Prise en main de NHANES ----

# Installation unique si nécessaire
# install.packages(c("NHANES", "dplyr", "ggplot2", "moments", "corrplot"))

library(NHANES)
library(dplyr)
library(moments)
library(ggplot2)
library(corrplot)

groupe <- 2

# Couleurs communes
bleu <- "#276792"
vert <- "#13786E"
orange <- "#C45521"
encre <- "#19364B"
ciel <- "#90C9DE"
menthe <- "#86CDBD"
sable <- "#F3B77B"

# Q1.2 - Cycle de l'analyse ----

etapes <- c("Comprendre", "Importer", "Nettoyer", "Décrire",
            "Visualiser", "Modéliser", "Interpréter")

travail <- c("P1    Questions de recherche",
             "P1    Données et variables",
             "P2    Doublons, NA et recodage",
             "P3    Résumés par groupe",
             "P3 et P4    Distributions et lois",
             "P5 à P8    Estimation, tests et régression",
             "P9    Réponses et limites")

par(mar = c(1, 1, 3, 1))
plot(rep(1, 7), 7:1, type = "o", pch = 19, col = vert, lwd = 2,
     xlim = c(0, 14), ylim = c(0.5, 7.5), axes = FALSE, xlab = "", ylab = "",
     main = "Les étapes de l'analyse NHANES")
for (i in 1:7) {
  legend(1.1, 8 - i, etapes[i], yjust = 0.5, bty = "n",
         text.font = 2, text.col = encre)
  legend(5.1, 8 - i, travail[i], yjust = 0.5, bty = "n", text.col = bleu)
}

par(mar = c(4.4, 4.8, 3.3, 1.3), las = 1, bty = "l",
    col.main = encre, col.lab = encre, col.axis = encre)

# Q1.3 - Importation et sélection ----

data("NHANES")
print(dim(NHANES))

# Version portfolio : aller-retour CSV en mémoire depuis le package NHANES.
donnees <- read.csv(text = capture.output(write.csv(NHANES, row.names = FALSE)))
print(dim(donnees))
print(names(donnees))
str(donnees)
print(head(donnees))

# Le tableau du sujet énumère 20 colonnes.
selection <- donnees %>%
  select(ID, Gender, Age, Education, Poverty, Weight, Height, BMI, Pulse,
         BPSysAve, BPDiaAve, BPSys1, BPSys2, BPSys3, TotChol, Diabetes,
         PhysActive, SleepHrsNight, SleepTrouble, Smoke100)

print(dim(selection))
print(head(selection))

# Q1.4 - Types avant recodage ----

str(selection)

# Les types viennent de la lecture du CSV.
typologie <- data.frame(
  Variable = names(selection),
  Nature = c("Identifiant", "Nominale", "Discrète", "Ordinale",
             rep("Continue", 4), "Discrète", rep("Continue", 6),
             "Nominale", "Nominale", "Discrète", "Nominale", "Nominale"),
  Type_CSV = c("int", "chr", "int", "chr", rep("num", 4), rep("int", 6),
               "num", "chr", "chr", "int", "chr", "chr")
)
typologie$Conversion <- ifelse(typologie$Type_CSV == "chr", "Facteur", "Aucune")
typologie$Conversion[4] <- "Facteur ordonné"
print(typologie)

# Partie 2 - Préparation des données ----

# Q2.1 - Doublons ----

effectifs_id <- table(selection$ID)
id_repetes <- effectifs_id[effectifs_id > 1]
sans_doublons <- selection[!duplicated(selection), ]

print(c(lignes_avant = nrow(selection),
        id_distincts = length(effectifs_id),
        id_repetes = length(id_repetes),
        lignes_dupliquees = sum(duplicated(selection)),
        lignes_apres = nrow(sans_doublons)))
print(head(id_repetes))

# Q2.2 - Valeurs manquantes avant et après le filtre ----

adultes <- sans_doublons %>% filter(Age >= 20)

na_tous <- colSums(is.na(sans_doublons))
na_adultes <- colSums(is.na(adultes))
pct_tous <- 100 * na_tous / nrow(sans_doublons)
pct_adultes <- 100 * na_adultes / nrow(adultes)

bilan_na <- data.frame(
  NA_tous = na_tous, Pourcent_tous = round(pct_tous, 2),
  NA_adultes = na_adultes, Pourcent_adultes = round(pct_adultes, 2)
)
print(bilan_na)

# Un graphique par population
par(mar = c(4.4, 8.5, 3.3, 1.5))
barplot(pct_tous[20:1], horiz = TRUE, col = bleu, border = NA,
        main = "Valeurs manquantes avant le filtre d'âge",
        xlab = "Données manquantes (%)", xlim = c(0, 32), cex.names = 0.85)
barplot(pct_adultes[20:1], horiz = TRUE, col = vert, border = NA,
        main = "Valeurs manquantes chez les adultes de 20 ans et plus",
        xlab = "Données manquantes (%)", xlim = c(0, 8), cex.names = 0.85)
par(mar = c(4.4, 4.8, 3.3, 1.3))

# Q2.3 - Imputation du cholestérol ----

# Les autres NA restent manquants.
pop <- adultes
chol_avant <- adultes$TotChol
mediane_chol <- median(chol_avant, na.rm = TRUE)
pop$TotChol[is.na(chol_avant)] <- mediane_chol

bilan_chol <- data.frame(
  Etape = c("Avant", "Après"),
  Manquants = c(sum(is.na(chol_avant)), sum(is.na(pop$TotChol))),
  Moyenne = c(mean(chol_avant, na.rm = TRUE), mean(pop$TotChol)),
  Mediane = c(mediane_chol, median(pop$TotChol)),
  Ecart_type = c(sd(chol_avant, na.rm = TRUE), sd(pop$TotChol))
)
print(bilan_chol)

# Mêmes classes et mêmes axes
classes_chol <- seq(1, 14, by = 0.5)
hist(chol_avant, breaks = classes_chol, right = FALSE, col = bleu, border = "white",
     main = "Cholestérol total avant imputation", ylim = c(0, 1300),
     xlab = "Cholestérol total (mmol/L)", ylab = "Effectif")
hist(pop$TotChol, breaks = classes_chol, right = FALSE, col = vert, border = "white",
     main = "Cholestérol total après imputation", ylim = c(0, 1300),
     xlab = "Cholestérol total (mmol/L)", ylab = "Effectif")

# Q2.4 - Valeurs atypiques ----

variables <- c("BMI", "BPSysAve", "TotChol", "Weight")
mesures <- c("IMC", "Pression systolique", "Cholestérol total", "Poids")
unites <- c("IMC (kg/m²)", "Pression systolique (mmHg)",
            "Cholestérol total (mmol/L)", "Poids (kg)")

atypiques <- data.frame(Variable = variables, Borne_inf = 0, Borne_sup = 0,
                        Tukey = 0, Score_z = 0)
cas <- list()

for (i in 1:4) {
  v <- variables[i]
  x <- pop[[v]]

  boxplot(x, horizontal = TRUE, col = ciel, border = encre, pch = 1,
          main = paste(mesures[i], "chez les adultes"), xlab = unites[i])

  q <- quantile(x, c(0.25, 0.75), na.rm = TRUE)
  ecart <- IQR(x, na.rm = TRUE)
  bas <- q[1] - 1.5 * ecart
  haut <- q[2] + 1.5 * ecart
  tukey <- x < bas | x > haut
  z <- (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)

  atypiques$Borne_inf[i] <- bas
  atypiques$Borne_sup[i] <- haut
  atypiques$Tukey[i] <- sum(tukey, na.rm = TRUE)
  atypiques$Score_z[i] <- sum(abs(z) > 3, na.rm = TRUE)
  cas[[v]] <- which(tukey | abs(z) > 3)
}
print(atypiques)

# Cohérence de l'IMC et du poids
controle_imc <- pop[cas$BMI, c("ID", "Weight", "Height", "BMI")]
controle_imc$Calcul <- controle_imc$Weight / (controle_imc$Height / 100)^2
controle_imc$Ecart <- abs(controle_imc$BMI - controle_imc$Calcul)
print(summary(controle_imc))

controle_poids <- pop[cas$Weight, c("ID", "Height", "BMI", "Weight")]
controle_poids$Calcul <- controle_poids$BMI * (controle_poids$Height / 100)^2
controle_poids$Ecart <- abs(controle_poids$Weight - controle_poids$Calcul)
print(summary(controle_poids))

# Mesures 2 et 3, ou seule mesure disponible
controle_pas <- pop[cas$BPSysAve, c("ID", "BPSys1", "BPSys2", "BPSys3", "BPSysAve")]
pas_23 <- rowMeans(controle_pas[, c("BPSys2", "BPSys3")], na.rm = TRUE)
controle_pas$Calcul <- ifelse(is.na(pas_23), controle_pas$BPSys1, pas_23)
controle_pas$Ecart <- abs(controle_pas$BPSysAve - controle_pas$Calcul)
print(summary(controle_pas))

controle_chol <- pop[cas$TotChol, c("ID", "Age", "TotChol")]
print(summary(controle_chol))

# Q2.5 - Groupes et facteurs ----

pop$classe_age <- cut(pop$Age, breaks = c(20, 40, 60, Inf), right = FALSE,
                      labels = c("20-39", "40-59", "60+"))
pop$imc_cat <- cut(pop$BMI, breaks = c(0, 18.5, 25, 30, Inf), right = FALSE,
                   labels = c("Insuffisance", "Normal", "Surpoids", "Obésité"))
pop$hta <- ifelse(pop$BPSysAve >= 140 | pop$BPDiaAve >= 90, "OUI", "NON")
pop$delta_pas <- pop$BPSys1 - pop$BPSys3

# La première modalité sert de référence.
pop$Gender <- factor(pop$Gender, levels = c("female", "male"))
pop$Education <- factor(
  pop$Education, ordered = TRUE,
  levels = c("8th Grade", "9 - 11th Grade", "High School", "Some College", "College Grad")
)
pop$Diabetes <- factor(pop$Diabetes, levels = c("No", "Yes"))
pop$PhysActive <- factor(pop$PhysActive, levels = c("No", "Yes"))
pop$SleepTrouble <- factor(pop$SleepTrouble, levels = c("No", "Yes"))
pop$Smoke100 <- factor(pop$Smoke100, levels = c("No", "Yes"))
pop$hta <- factor(pop$hta, levels = c("NON", "OUI"))

print(table(pop$classe_age, useNA = "ifany"))
print(table(pop$imc_cat, useNA = "ifany"))
print(table(pop$hta, useNA = "ifany"))
print(table(pop$delta_pas, useNA = "ifany"))

# Q2.6 - Journal du nettoyage ----

journal <- data.frame(
  Operation = c("Doublons", "Âge", "Valeurs manquantes", "Valeurs atypiques"),
  Avant = c(nrow(selection), nrow(sans_doublons), nrow(adultes), nrow(pop)),
  Apres = c(nrow(sans_doublons), nrow(adultes), nrow(pop), nrow(pop)),
  Decision = c("Retirer les copies identiques", "Garder les 20 ans et plus",
               "Imputer seulement TotChol par sa médiane", "Conserver les cas plausibles")
)
print(journal)

# Partie 3 - Statistiques descriptives sur pop ----

# Q3.1 - Variables quantitatives ----

quantitatives <- c("Age", "BMI", "BPSysAve", "TotChol", "SleepHrsNight")
titres <- c("Âge", "IMC", "Pression systolique", "Cholestérol total", "Sommeil")
axes <- c("Âge (ans)", "IMC (kg/m²)", "Pression systolique (mmHg)",
          "Cholestérol total (mmol/L)", "Sommeil (heures par nuit)")

# Une colonne par variable
resume_quantitatif <- sapply(pop[, quantitatives], function(x) {
  x <- na.omit(x)
  c(Effectif = length(x),
    Moyenne = mean(x), Mediane = median(x),
    quantile(x, c(0.25, 0.75)),
    Variance = var(x), Ecart_type = sd(x),
    Minimum = min(x), Maximum = max(x), Etendue = max(x) - min(x),
    IQR = IQR(x), CV_pct = 100 * sd(x) / mean(x),
    Asymetrie = skewness(x), Aplatissement = kurtosis(x))
})
print(round(resume_quantitatif, 3))

# Classes adaptées aux unités
classes <- list(seq(20, 80, 5), seq(14, 84, 2), seq(75, 230, 5),
                seq(1, 14, 0.5), seq(1.5, 12.5, 1))
for (i in 1:5) {
  x <- na.omit(pop[[quantitatives[i]]])

  hist(x, breaks = classes[[i]], col = ciel, border = "white", right = FALSE,
       main = paste(titres[i], "chez les adultes"),
       xlab = axes[i], ylab = "Effectif")
  abline(v = mean(x), col = orange, lwd = 2)
  abline(v = median(x), col = encre, lwd = 2, lty = 2)
  legend("topright", c("Moyenne", "Médiane"), col = c(orange, encre),
         lty = c(1, 2), lwd = 2, bty = "n", cex = 0.9)

  boxplot(x, col = menthe, border = encre, pch = 1, ylab = axes[i],
          main = paste(titres[i], "chez les adultes"))
}

# Q3.2 - Effectifs et fréquences hors NA ----

qualitatives <- c("Gender", "Diabetes", "PhysActive", "SleepTrouble",
                  "Smoke100", "imc_cat")
for (v in qualitatives) {
  effectifs <- table(pop[[v]])
  frequences <- round(100 * prop.table(effectifs), 2)
  cat("\n", v, "\n")
  print(cbind(Effectif = effectifs, Pourcent = frequences))
}

oui_non <- c("Non", "Oui")
couleurs <- c(bleu, vert)

barplot(table(pop$Gender), names.arg = c("Femmes", "Hommes"),
        main = "Répartition des adultes par sexe", xlab = "Sexe",
        ylab = "Effectif", col = couleurs, border = NA)

barplot(table(pop$Diabetes), names.arg = oui_non,
        main = "Diabète diagnostiqué", xlab = "Diagnostic de diabète",
        ylab = "Effectif", col = couleurs, border = NA)

barplot(table(pop$PhysActive), names.arg = oui_non,
        main = "Activité physique des adultes", xlab = "Pratique régulière",
        ylab = "Effectif", col = couleurs, border = NA)

barplot(table(pop$SleepTrouble), names.arg = oui_non,
        main = "Troubles du sommeil", xlab = "Troubles déclarés",
        ylab = "Effectif", col = couleurs, border = NA)

barplot(table(pop$Smoke100), names.arg = oui_non,
        main = "Tabagisme au cours de la vie", xlab = "Au moins 100 cigarettes fumées",
        ylab = "Effectif", col = couleurs, border = NA)

barplot(table(pop$imc_cat), main = "Répartition par catégorie d'IMC",
        xlab = "Catégorie d'IMC", ylab = "Effectif",
        col = c(bleu, vert, sable, orange), border = NA, cex.names = 0.9)

# Q3.3 - Pression et IMC par groupe ----

# Les effectifs valides dépendent de la mesure.
par_sexe <- pop %>%
  group_by(Gender) %>%
  summarise(
    n_pas = sum(!is.na(BPSysAve)),
    moy_pas = mean(BPSysAve, na.rm = TRUE),
    med_pas = median(BPSysAve, na.rm = TRUE),
    sd_pas = sd(BPSysAve, na.rm = TRUE),
    n_imc = sum(!is.na(BMI)),
    moy_imc = mean(BMI, na.rm = TRUE),
    med_imc = median(BMI, na.rm = TRUE),
    sd_imc = sd(BMI, na.rm = TRUE)
  )
print(par_sexe)

par_age <- pop %>%
  group_by(classe_age) %>%
  summarise(
    n_pas = sum(!is.na(BPSysAve)),
    moy_pas = mean(BPSysAve, na.rm = TRUE),
    med_pas = median(BPSysAve, na.rm = TRUE),
    sd_pas = sd(BPSysAve, na.rm = TRUE),
    n_imc = sum(!is.na(BMI)),
    moy_imc = mean(BMI, na.rm = TRUE),
    med_imc = median(BMI, na.rm = TRUE),
    sd_imc = sd(BMI, na.rm = TRUE)
  )
print(par_age)

sexe <- c("Femmes", "Hommes")
axe_pas <- "Pression systolique (mmHg)"
axe_imc <- "IMC (kg/m²)"

boxplot(BPSysAve ~ Gender, data = pop, names = sexe, col = c(ciel, menthe),
        main = "Pression systolique selon le sexe", xlab = "Sexe", ylab = axe_pas)
boxplot(BMI ~ Gender, data = pop, names = sexe, col = c(ciel, menthe),
        main = "IMC selon le sexe", xlab = "Sexe", ylab = axe_imc)

boxplot(BPSysAve ~ classe_age, data = pop, col = c(ciel, menthe, sable),
        main = "Pression systolique selon l'âge",
        xlab = "Classe d'âge (ans)", ylab = axe_pas)
boxplot(BMI ~ classe_age, data = pop, col = c(ciel, menthe, sable),
        main = "IMC selon l'âge", xlab = "Classe d'âge (ans)", ylab = axe_imc)

# Q3.4 - HTA dans chaque catégorie d'IMC ----

tab_imc <- table(IMC = pop$imc_cat, HTA = pop$hta)
profils_ligne <- 100 * prop.table(tab_imc, margin = 1)
print(tab_imc)
print(round(profils_ligne, 2))

# Une barre par catégorie, deux segments par barre
segments <- rbind(profils_ligne[, "NON"], profils_ligne[, "OUI"])
barplot(segments, col = c(ciel, orange), border = NA, ylim = c(0, 115),
        main = "Hypertension selon la catégorie d'IMC",
        xlab = "Catégorie d'IMC", ylab = "Part des adultes (%)", cex.names = 0.9)
legend("top", c("Sans HTA", "Avec HTA"), fill = c(ciel, orange),
       horiz = TRUE, bty = "n", border = NA)

# Partie 4 - Lois de probabilité sur pop ----

# Q4.1 - Ajustement normal ----

pas_pop <- na.omit(pop$BPSysAve)
imc_pop <- na.omit(pop$BMI)
mu_pop <- mean(pas_pop)
sd_pop <- sd(pas_pop)

hist(pas_pop, breaks = seq(75, 230, 5), right = FALSE, freq = FALSE,
     main = "Pression systolique et loi normale", xlab = axe_pas,
     ylab = "Densité", col = ciel, border = "white")
curve(dnorm(x, mu_pop, sd_pop), add = TRUE, col = orange, lwd = 2.5)
legend("topright", "Loi normale ajustée", col = orange, lwd = 2.5, bty = "n")

# 5 % des valeurs dépassent le 95e centile du modèle.
comparaison_pas <- data.frame(
  Mesure = c("Part au-dessus de 140", "95e centile (mmHg)"),
  Observe = c(mean(pas_pop > 140), quantile(pas_pop, 0.95, names = FALSE)),
  Normal = c(1 - pnorm(140, mu_pop, sd_pop), qnorm(0.95, mu_pop, sd_pop))
)
print(c(mu = mu_pop, ecart_type = sd_pop))
print(comparaison_pas)

mu_imc <- mean(imc_pop)
sd_imc <- sd(imc_pop)
hist(imc_pop, breaks = seq(14, 84, 2), right = FALSE, freq = FALSE,
     main = "IMC et loi normale", xlab = axe_imc,
     ylab = "Densité", col = ciel, border = "white")
curve(dnorm(x, mu_imc, sd_imc), add = TRUE, col = orange, lwd = 2.5)
legend("topright", "Loi normale ajustée", col = orange, lwd = 2.5, bty = "n")

# Part comprise entre la moyenne moins et plus k écarts-types
regle <- data.frame(k = 1:3, Normale = c(68, 95, 99.7), PAS = 0, IMC = 0)
for (k in 1:3) {
  regle$PAS[k] <- 100 * mean(abs(pas_pop - mu_pop) <= k * sd_pop)
  regle$IMC[k] <- 100 * mean(abs(imc_pop - mu_imc) <= k * sd_imc)
}
print(round(regle, 2))

# Q4.2 - Loi binomiale ----

p_pop <- mean(pop$hta == "OUI", na.rm = TRUE)
print(p_pop)

set.seed(groupe)
simulation <- rbinom(10000, size = 20, prob = p_pop)
bilan_binom <- data.frame(
  Mesure = c("P(X = 0)", "P(X >= 5)", "Espérance", "Variance"),
  Theorie = c(dbinom(0, 20, p_pop), 1 - pbinom(4, 20, p_pop),
              20 * p_pop, 20 * p_pop * (1 - p_pop)),
  Simulation = c(mean(simulation == 0), mean(simulation >= 5),
                 mean(simulation), var(simulation))
)
print(bilan_binom)

# Inclure aussi les valeurs jamais tirées
frequences <- table(factor(simulation, levels = 0:20)) / 10000
probabilites <- dbinom(0:20, 20, p_pop)
loi_binom <- rbind(frequences, probabilites)
print(round(loi_binom, 5))

barplot(100 * loi_binom, beside = TRUE, names.arg = 0:20, cex.names = 0.85,
        col = c(bleu, orange), border = NA,
        main = "Hypertension dans des groupes de 20 adultes",
        xlab = "Nombre de personnes hypertendues", ylab = "Probabilité (%)")
legend("topright", c("10 000 simulations", "Loi binomiale"),
       fill = c(bleu, orange), border = NA, bty = "n")

# Q4.3 - Lois de Student et normale ----

curve(dnorm(x), from = -5, to = 5, col = encre, lwd = 3,
      main = "Densités de Student et de la loi normale",
      xlab = "Valeur standardisée", ylab = "Densité")
curve(dt(x, df = 3), add = TRUE, col = orange, lwd = 2.5)
curve(dt(x, df = 10), add = TRUE, col = bleu, lwd = 2.5, lty = 2)
curve(dt(x, df = 30), add = TRUE, col = vert, lwd = 2.5, lty = 3)
legend("topright", c("N(0, 1)", "Student, 3 ddl", "Student, 10 ddl", "Student, 30 ddl"),
       col = c(encre, orange, bleu, vert), lwd = 2.5, lty = c(1, 1, 2, 3),
       bty = "n", cex = 0.9)

print(data.frame(Loi = c("Student 14 ddl", "Student 399 ddl", "Normale"),
                 Quantile_975 = c(qt(0.975, 14), qt(0.975, 399), qnorm(0.975))))

# Partie 5 - Échantillonnage et estimation ----

# Q5.1 - Échantillon personnel sans remise ----

set.seed(groupe)
indices <- sample(1:nrow(pop), 400, replace = FALSE)
ech <- pop[indices, ]
print(dim(ech))

pas_ech <- na.omit(ech$BPSysAve)
comparaison <- data.frame(
  Groupe = c("Population", "Échantillon"),
  Effectif = c(nrow(pop), nrow(ech)),
  Age_moyen = c(mean(pop$Age), mean(ech$Age)),
  Femmes_pct = 100 * c(mean(pop$Gender == "female"), mean(ech$Gender == "female")),
  PAS_moyenne = c(mu_pop, mean(pas_ech))
)
print(comparaison)

# Q5.2 - Intervalles de confiance ----

# Chaque indicateur utilise ses observations valides.
n_pas <- length(pas_ech)
moy_pas <- mean(pas_ech)
sd_pas <- sd(pas_ech)
n_hta <- sum(!is.na(ech$hta))
k_hta <- sum(ech$hta == "OUI", na.rm = TRUE)
p_hat <- k_hta / n_hta
print(c(n_pas = n_pas, moyenne = moy_pas, ecart_type = sd_pas))
print(c(n_hta = n_hta, cas_hta = k_hta, proportion = p_hat))

niveaux <- c(0.90, 0.95, 0.99)
prob <- (1 + niveaux) / 2

# Moyenne de la PAS, loi de Student
marge_pas <- qt(prob, df = n_pas - 1) * sd_pas / sqrt(n_pas)
ic_pas <- data.frame(
  Confiance_pct = 100 * niveaux,
  Estimation = moy_pas,
  Borne_inf = moy_pas - marge_pas,
  Borne_sup = moy_pas + marge_pas,
  Largeur = 2 * marge_pas,
  Valeur_pop = mu_pop,
  Contient_mu = abs(moy_pas - mu_pop) <= marge_pas
)
print(ic_pas)

# Proportion d'HTA, approximation normale
marge_hta <- qnorm(prob) * sqrt(p_hat * (1 - p_hat) / n_hta)
ic_hta <- data.frame(
  Confiance_pct = 100 * niveaux,
  Estimation_pct = 100 * p_hat,
  Borne_inf_pct = 100 * (p_hat - marge_hta),
  Borne_sup_pct = 100 * (p_hat + marge_hta),
  Largeur_points = 100 * 2 * marge_hta,
  Population_pct = 100 * p_pop,
  Contient_p = abs(p_hat - p_pop) <= marge_hta
)
print(ic_hta)

# Q5.3 - Moyenne cumulée, TCL et couverture ----

# Tirages avec remise dans les PAS connues de pop
set.seed(53)
tirage <- sample(pas_pop, 400, replace = TRUE)
moyenne_cumulee <- cumsum(tirage) / (1:400)
plot(moyenne_cumulee, type = "l", col = bleu, lwd = 2,
     main = "Évolution de la moyenne cumulée de la PAS",
     xlab = "Nombre de tirages", ylab = "Moyenne cumulée (mmHg)")
abline(h = mu_pop, col = orange, lty = 2, lwd = 2)
legend("topright", c("Moyenne cumulée", "Moyenne de la population"),
       col = c(bleu, orange), lty = c(1, 2), lwd = 2, bty = "n", cex = 0.9)

# Écart-type de la population, diviseur N
sigma_pop <- sqrt(mean((pas_pop - mu_pop)^2))
tailles <- c(30, 100, 400)
bilan_tcl <- data.frame(n = tailles, Simulations = 1000, Moyenne = 0,
                        SD_empirique = 0, SD_theorique = sigma_pop / sqrt(tailles),
                        Couverture_pct = 0)
moyennes <- list()

for (i in 1:3) {
  n <- tailles[i]
  critique <- qt(0.975, df = n - 1)

  # Chaque tirage fournit sa moyenne et sa marge d'erreur.
  simulation <- replicate(1000, {
    x <- sample(pas_pop, n, replace = TRUE)
    c(mean(x), critique * sd(x) / sqrt(n))
  })

  moyennes[[i]] <- simulation[1, ]
  marges <- simulation[2, ]
  contient <- abs(moyennes[[i]] - mu_pop) <= marges
  bilan_tcl$Moyenne[i] <- mean(moyennes[[i]])
  bilan_tcl$SD_empirique[i] <- sd(moyennes[[i]])
  bilan_tcl$Couverture_pct[i] <- 100 * mean(contient)
}
print(round(bilan_tcl, 3))

# Même axe horizontal pour comparer les dispersions
limites <- range(moyennes[[1]], moyennes[[2]], moyennes[[3]])
for (i in 1:3) {
  n <- tailles[i]
  hist(moyennes[[i]], breaks = 25, freq = FALSE, xlim = limites,
       main = paste("Distribution de 1 000 moyennes de PAS  |  n =", n),
       xlab = "Moyenne de l'échantillon (mmHg)", ylab = "Densité",
       col = ciel, border = "white")
  curve(dnorm(x, mu_pop, sigma_pop / sqrt(n)), add = TRUE, col = orange, lwd = 2)
  legend("topright", "Normale théorique", col = orange, lwd = 2, bty = "n")
}

# Les trois distributions sur une même échelle
bornes <- seq(min(pas_pop), max(pas_pop), by = 0.5)
h30 <- hist(moyennes[[1]], breaks = bornes, plot = FALSE)
h100 <- hist(moyennes[[2]], breaks = bornes, plot = FALSE)
h400 <- hist(moyennes[[3]], breaks = bornes, plot = FALSE)
pic <- max(h30$density, h100$density, h400$density)

plot(h30$mids, h30$density, type = "l", col = bleu, lwd = 2,
     xlim = limites, ylim = c(0, pic), main = "Dispersion des moyennes simulées",
     xlab = "Moyenne de l'échantillon (mmHg)", ylab = "Densité")
lines(h100$mids, h100$density, col = vert, lwd = 2)
lines(h400$mids, h400$density, col = orange, lwd = 2)
legend("topright", paste("n =", tailles), col = c(bleu, vert, orange),
       lwd = 2, bty = "n")

# Q5.4 - Intervalles bootstrap à 95 % ----

set.seed(54)
chol_ech <- na.omit(ech$TotChol)
imc_ech <- na.omit(ech$BMI)
med_chol_boot <- replicate(2000, median(sample(chol_ech, replace = TRUE)))
moy_imc_boot <- replicate(2000, mean(sample(imc_ech, replace = TRUE)))

ic_chol_boot <- quantile(med_chol_boot, c(0.025, 0.975))
ic_imc_boot <- quantile(moy_imc_boot, c(0.025, 0.975))
ic_imc_student <- t.test(imc_ech)$conf.int

bilan_boot <- data.frame(
  Mesure = c("Médiane du cholestérol", "Moyenne de l'IMC", "Moyenne de l'IMC"),
  Methode = c("Bootstrap", "Bootstrap", "Student"),
  Estimation = c(median(chol_ech), mean(imc_ech), mean(imc_ech)),
  Borne_inf = c(ic_chol_boot[1], ic_imc_boot[1], ic_imc_student[1]),
  Borne_sup = c(ic_chol_boot[2], ic_imc_boot[2], ic_imc_student[2])
)
print(bilan_boot)

# Q5.5 - Tailles nécessaires à 95 % ----

z <- qnorm(0.975)
tailles_calculees <- c(
  PAS = (z * sd_pas / 1)^2,
  HTA = z^2 * p_hat * (1 - p_hat) / 0.03^2,
  HTA_prudent = z^2 * 0.5 * 0.5 / 0.03^2
)

# Arrondir à l'entier supérieur
entiers <- round(tailles_calculees)
tailles_requises <- ifelse(entiers < tailles_calculees, entiers + 1, entiers)
print(tailles_requises)

# Partie 6 - Tests sur un seul échantillon ----

alpha <- 0.05

# Q6.1 - La PAS moyenne diffère-t-elle de 120 mmHg ? ----

print(summary(pas_ech))
hist(pas_ech, breaks = 20, col = ciel, border = "white",
     main = "Pression systolique dans l'échantillon",
     xlab = axe_pas, ylab = "Effectif")
abline(v = 120, col = orange, lwd = 2, lty = 2)
legend("topright", "Référence de 120 mmHg", col = orange, lty = 2, lwd = 2, bty = "n")

# Grand effectif malgré l'asymétrie
print(shapiro.test(pas_ech))
test_pas <- t.test(pas_ech, mu = 120, alternative = "two.sided")
print(test_pas)
print(ic_pas$Borne_inf[2] <= 120 & 120 <= ic_pas$Borne_sup[2])

# Q6.2 - La proportion d'HTA est-elle inférieure à 30 % ? ----

p0 <- 0.30
print(c(n_p0 = n_hta * p0, n_q0 = n_hta * (1 - p0)))
z_obs <- (p_hat - p0) / sqrt(p0 * (1 - p0) / n_hta)
test_approche <- prop.test(k_hta, n_hta, p = p0, alternative = "less", correct = FALSE)
test_exact <- binom.test(k_hta, n_hta, p = p0, alternative = "less")
print(z_obs)
print(test_approche)
print(test_exact)

# Q6.3 - Risque de première espèce et puissance ----

set.seed(63)
moyennes_vraies <- c(120, 122, 124, 126)
taux_rejet <- rep(0, 4)

for (i in 1:4) {
  p_valeurs <- replicate(5000, {
    x <- rnorm(400, mean = moyennes_vraies[i], sd = sd_pas)
    t.test(x, mu = 120)$p.value
  })
  taux_rejet[i] <- mean(p_valeurs < alpha)
}

puissance <- data.frame(Moyenne = moyennes_vraies, Rejet_pct = 100 * taux_rejet)
print(puissance)

plot(moyennes_vraies, 100 * taux_rejet, type = "b", pch = 19, lwd = 2.5,
     col = bleu, ylim = c(0, 100), main = "Puissance du test bilatéral de la PAS",
     xlab = "Moyenne simulée (mmHg)", ylab = "Taux de rejet (%)")
abline(h = c(5, 80), lty = c(3, 2), col = c(orange, vert), lwd = 2)
legend("bottomright", c("Risque de 5 %", "Puissance de 80 %"),
       col = c(orange, vert), lty = c(3, 2), lwd = 2, bty = "n", inset = 0.09)

# Détecter un écart de 3 mmHg
taille_test <- power.t.test(delta = 3, sd = sd_pas, power = 0.80,
                            sig.level = alpha, type = "one.sample")$n
taille_min <- round(taille_test)
taille_min <- ifelse(taille_min < taille_test, taille_min + 1, taille_min)
print(c(calcul = taille_test, effectif_minimal = taille_min))

# Partie 7 - Comparaisons sur ech ----

# Q7.1 - PAS des hommes et des femmes ----

hommes <- na.omit(ech$BPSysAve[ech$Gender == "male"])
femmes <- na.omit(ech$BPSysAve[ech$Gender == "female"])
n_h <- length(hommes)
n_f <- length(femmes)

print(data.frame(Sexe = c("Hommes", "Femmes"), Effectif = c(n_h, n_f),
                 Moyenne = c(mean(hommes), mean(femmes)),
                 Ecart_type = c(sd(hommes), sd(femmes))))

boxplot(hommes, femmes, names = c("Hommes", "Femmes"), col = c(menthe, ciel),
        main = "Pression systolique par sexe dans l'échantillon",
        xlab = "Sexe", ylab = axe_pas)

test_fisher <- var.test(hommes, femmes)
print(test_fisher)

# Les variances diffèrent dans le groupe 2. On retient Welch.
test_sexe <- t.test(hommes, femmes, var.equal = FALSE)
print(test_sexe)

# d de Cohen, hommes moins femmes
variance_commune <- ((n_h - 1) * var(hommes) + (n_f - 1) * var(femmes)) / (n_h + n_f - 2)
d_cohen <- (mean(hommes) - mean(femmes)) / sqrt(variance_commune)
print(d_cohen)

# Q7.2 - Première et troisième mesures ----

paires <- na.omit(ech[, c("BPSys1", "BPSys3", "delta_pas")])
print(c(paires = nrow(paires), correlation = cor(paires$BPSys1, paires$BPSys3)))

# Tester la différence revient à apparier les mesures.
test_delta <- t.test(paires$delta_pas, mu = 0)
test_apparie <- t.test(paires$BPSys1, paires$BPSys3, paired = TRUE)
print(test_delta)
print(test_apparie)

# Comparaison demandée, les deux mesures restent liées.
test_indep <- t.test(paires$BPSys1, paires$BPSys3, paired = FALSE)
print(test_indep)

# Q7.3 - HTA et activité physique ----

tab_activite <- table(Activite = ech$PhysActive, HTA = ech$hta)
print(tab_activite)
print(round(100 * prop.table(tab_activite, margin = 1), 2))

# Actifs en premier pour la différence et le rapport
cas_hta <- c(tab_activite["Yes", "OUI"], tab_activite["No", "OUI"])
effectifs <- c(sum(tab_activite["Yes", ]), sum(tab_activite["No", ]))
proportions <- cas_hta / effectifs
test_activite <- prop.test(cas_hta, effectifs, correct = FALSE)
risque_relatif <- proportions[1] / proportions[2]
print(test_activite)
print(c(Actifs = proportions[1], Inactifs = proportions[2], RR = risque_relatif))

# Q7.4 - Rejets à tort sous H0 ----

set.seed(74)
rejets <- replicate(5000, {
  x <- rnorm(15, mean = 0, sd = 1)
  y <- rnorm(60, mean = 0, sd = 3)
  c(Student = t.test(x, y, var.equal = TRUE)$p.value < alpha,
    Welch = t.test(x, y, var.equal = FALSE)$p.value < alpha)
})
print(100 * rowMeans(rejets))

# Q7.5 - Synthèse des tests ----

p_valeurs <- c(test_pas$p.value, test_approche$p.value, test_exact$p.value,
               test_fisher$p.value, test_sexe$p.value, test_apparie$p.value,
               test_indep$p.value, test_activite$p.value)

synthese <- data.frame(
  Question = c("6.1", "6.2", "6.2", "7.1", "7.1", "7.2", "7.2", "7.3"),
  Donnees = c("PAS et 120", "HTA et 30 %", "HTA et 30 %", "Variances par sexe",
              "PAS par sexe", "PAS 1 et 3", "PAS 1 et 3", "HTA et activité"),
  Test = c("Student", "Proportion", "Binomial exact", "Fisher",
           "Welch", "Student apparié", "Welch non apparié", "Deux proportions"),
  Conditions = c("Grand effectif", "Effectifs attendus suffisants", "Variable binaire",
                 "Normalité à nuancer", "Deux groupes distincts", "Paires complètes",
                 "Indépendance violée", "Groupes distincts et effectifs suffisants"),
  P_valeur = p_valeurs,
  Decision = ifelse(p_valeurs < alpha, "Rejet de H0", "Non-rejet de H0")
)

conclusions_si_rejet <- c("Écart à 120 mmHg", "HTA sous 30 %", "HTA sous 30 %",
                          "Variances différentes", "Écart entre sexes",
                          "Écart entre mesures", "Comparaison non valide",
                          "Association avec l'activité")
synthese$Conclusion <- ifelse(p_valeurs < alpha, conclusions_si_rejet,
                              "Écart non démontré à 5 %")
synthese$Decision[7] <- "Comparaison seule"
synthese$Conclusion[7] <- "Indépendance non respectée"
print(synthese)

# Partie 8 - Corrélation et régression sur ech ----

# Q8.1 - Nuages de points ----

age_pas <- na.omit(ech[, c("Age", "BPSysAve")])
imc_pas <- na.omit(ech[, c("BMI", "BPSysAve")])

graph_age <- ggplot(age_pas, aes(x = Age, y = BPSysAve)) +
  geom_point(alpha = 0.55, color = bleu, size = 2) +
  geom_smooth(aes(color = "Droite"), method = "lm", formula = y ~ x, se = FALSE) +
  geom_smooth(aes(color = "Lissage"), method = "loess", formula = y ~ x, se = FALSE) +
  labs(title = "Pression systolique en fonction de l'âge",
       x = "Âge (ans)", y = axe_pas, color = "Tendance") +
  theme_minimal(base_size = 14)
print(graph_age)

graph_imc <- ggplot(imc_pas, aes(x = BMI, y = BPSysAve)) +
  geom_point(alpha = 0.55, color = bleu, size = 2) +
  geom_smooth(aes(color = "Droite"), method = "lm", formula = y ~ x, se = FALSE) +
  geom_smooth(aes(color = "Lissage"), method = "loess", formula = y ~ x, se = FALSE) +
  labs(title = "Pression systolique en fonction de l'IMC",
       x = axe_imc, y = axe_pas, color = "Tendance") +
  theme_minimal(base_size = 14)
print(graph_imc)

# Q8.2 - Corrélations de Pearson ----

variables_cor <- c("Age", "BMI", "BPSysAve", "BPDiaAve",
                   "TotChol", "Pulse", "SleepHrsNight")
donnees_cor <- na.omit(ech[, variables_cor])
matrice_cor <- cor(donnees_cor)
print(nrow(donnees_cor))
print(round(matrice_cor, 3))

corrplot(matrice_cor, method = "color", type = "upper", diag = FALSE,
         title = "Corrélations de Pearson dans l'échantillon",
         mar = c(0, 0, 3, 0), tl.col = encre, tl.srt = 40,
         addCoef.col = encre, number.cex = 0.95)

# Le test utilise toutes les paires âge-PAS disponibles.
test_cor <- cor.test(age_pas$Age, age_pas$BPSysAve)
print(test_cor)

# Sensibilité aux PAS extrêmes, sans modifier ech
z_pas <- (age_pas$BPSysAve - moy_pas) / sd_pas
sans_extremes <- age_pas[abs(z_pas) <= 3, ]
print(c(tous = cor(age_pas$Age, age_pas$BPSysAve),
        sans_extremes = cor(sans_extremes$Age, sans_extremes$BPSysAve)))

# Q8.3 - Régression simple et prédictions ----

modele_simple <- lm(BPSysAve ~ Age, data = age_pas)
print(summary(modele_simple))
print(confint(modele_simple))
print(range(age_pas$Age))

ages <- data.frame(Age = c(45, 70))
predictions <- predict(modele_simple, newdata = ages, interval = "prediction")
print(cbind(ages, predictions))

# Q8.4 - Résidus et observations influentes ----

# Quatre diagnostics par modèle
par(mfrow = c(2, 2), mar = c(4, 4.2, 2.5, 1.3), oma = c(0, 0, 2, 0))
titres_diag <- c("Résidus et valeurs ajustées", "Quantiles normaux (Q-Q)",
                 "Dispersion des résidus", "Distance de Cook")
plot(modele_simple, which = 1:4, caption = titres_diag,
     sub.caption = "PAS (mmHg) selon l'âge", id.n = 1, ask = FALSE)
print(shapiro.test(residuals(modele_simple)))

# Transformation logarithmique
modele_log <- lm(log(BPSysAve) ~ Age, data = age_pas)
print(summary(modele_log))
plot(modele_log, which = 1:4, caption = titres_diag,
     sub.caption = "Logarithme de la PAS selon l'âge", id.n = 1, ask = FALSE)
print(shapiro.test(residuals(modele_log)))

par(mfrow = c(1, 1), mar = c(4.4, 4.8, 3.3, 1.3), oma = c(0, 0, 0, 0))
plot(residuals(modele_simple), pch = 19, col = bleu,
     main = "Résidus du modèle simple dans l'ordre du tirage",
     xlab = "Rang dans le tirage", ylab = "Résidu (mmHg)")
abline(h = 0, lty = 2, col = orange, lwd = 2)

# Q8.5 - Trois modèles sur les mêmes adultes ----

regression <- ech %>%
  select(BPSysAve, Age, BMI, Gender, TotChol, Pulse, SleepHrsNight) %>%
  na.omit()
print(nrow(regression))

m1 <- lm(BPSysAve ~ Age, data = regression)
m2 <- lm(BPSysAve ~ Age + BMI + Gender, data = regression)
m3 <- lm(BPSysAve ~ Age + BMI + Gender + TotChol + Pulse + SleepHrsNight,
         data = regression)
print(summary(m3))

# Comparer les pentes à effectif égal
print(c(Simple = coef(modele_simple)[2], Memes_sujets = coef(m1)[2],
        Ajuste = coef(m3)[2]))

predicteurs <- regression %>% select(Age, BMI, TotChol, Pulse, SleepHrsNight)
predicteurs$Homme <- as.numeric(regression$Gender == "male")
print(round(cor(predicteurs), 3))

modeles <- data.frame(
  Modele = c("Âge", "Âge, IMC et sexe", "Complet"),
  R2 = c(summary(m1)$r.squared, summary(m2)$r.squared, summary(m3)$r.squared),
  R2_ajuste = c(summary(m1)$adj.r.squared, summary(m2)$adj.r.squared,
                summary(m3)$adj.r.squared),
  AIC = c(AIC(m1), AIC(m2), AIC(m3))
)
print(modeles)

# m2 a le plus petit AIC et un R² ajusté proche de m3.
modele_final <- m2
print(summary(modele_final))
print(shapiro.test(residuals(modele_final)))

par(mfrow = c(2, 2), mar = c(4, 4.2, 2.5, 1.3), oma = c(0, 0, 2, 0))
plot(modele_final, which = 1:4, caption = titres_diag,
     sub.caption = "PAS (mmHg) selon l'âge, l'IMC et le sexe", id.n = 1, ask = FALSE)
par(mfrow = c(1, 1), mar = c(4.4, 4.8, 3.3, 1.3), oma = c(0, 0, 0, 0))

plot(residuals(modele_final), pch = 19, col = vert,
     main = "Résidus du modèle final dans l'ordre du tirage",
     xlab = "Rang dans le tirage", ylab = "Résidu (mmHg)")
abline(h = 0, lty = 2, col = orange, lwd = 2)

# Q8.6 - Écart hommes-femmes avant et après ajustement ----

sexe_age <- na.omit(ech[, c("Gender", "Age", "BPSysAve")])
modele_brut <- lm(BPSysAve ~ Gender, data = sexe_age)
modele_ajuste <- lm(BPSysAve ~ Gender + Age, data = sexe_age)
print(summary(modele_brut))
print(summary(modele_ajuste))

print(c(Brut = coef(modele_brut)["Gendermale"],
        Ajuste = coef(modele_ajuste)["Gendermale"]))
