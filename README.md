# NHANES 2009–2012 · Âge, IMC et pression systolique

Dans mon échantillon de **382 adultes**, la pression artérielle systolique est davantage corrélée à l’âge **(r = 0,40)** qu’à l’indice de masse corporelle **(r = 0,10)**.

![Matrice de Pearson. Dans la colonne BPSysAve, la corrélation atteint 0,40 pour l’âge et 0,10 pour l’IMC.](figures/Q8_2_01_Matrice_correlations_Pearson.png)

## Démarche

J’ai préparé les 10 000 lignes du jeu pédagogique [NHANES](https://cran.r-project.org/package=NHANES) avec R et dplyr. Après déduplication et sélection des personnes de 20 ans ou plus, il restait [4 654 adultes](resultats/Q2_6_Journal.csv). J’ai remplacé les [273 valeurs manquantes du cholestérol total](resultats/Q2_3_Imputation.csv) par la médiane.

J’ai tiré au sort 400 adultes sans remise. Les 382 dossiers complets ont servi à calculer les [corrélations](resultats/Q8_2_Correlations.csv) et à [comparer trois modèles linéaires](resultats/Q8_5_Comparaison_modeles.csv). J’ai retenu le modèle associant âge, IMC et sexe. Son R² ajusté atteint 17,45 % et son critère d’Akaike est le plus faible des trois.

## Reproduire l’analyse

Depuis la racine du dépôt, dans une session R, installer les dépendances manquantes puis exécuter le script.

```r
install.packages(c("NHANES", "dplyr", "ggplot2", "moments", "corrplot"))
source("Projet_NHANES.R", encoding = "UTF-8")
```

Exécution vérifiée avec R 4.6.2 et NHANES 2.1.4. Le [script](Projet_NHANES.R) lit les données du paquet R et affiche les tableaux et graphiques. Le dépôt contient uniquement le code, les figures et les résultats agrégés.

Le [graphique du portfolio](figures/pression-systolique.png) compare les deux coefficients associés à la pression systolique. Pour le reproduire à partir du fichier CSV, exécuter `Rscript graphique_portfolio.R`.

## Limites

Les corrélations observées ne démontrent aucune causalité. La déduplication et l’absence de pondération limitent la généralisation à la population américaine. Les modèles n’ont pas été validés sur un échantillon indépendant.
