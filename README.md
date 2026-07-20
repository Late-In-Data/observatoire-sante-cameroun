# Observatoire Santé Cameroun — Analyse de consultations en centres de santé

Pipeline complet de data analyst en **R** : import → exploration → nettoyage →
transformation → analyse business → visualisation → statistiques descriptives →
rapport → dashboard interactif, appliqué à un jeu de données simulant des
consultations dans des centres de santé au Cameroun (2025).

Projet réalisé dans le cadre d'une mise en pratique du métier de data analyst,
avec un jeu de données volontairement « sale » (valeurs manquantes, doublons,
fautes de frappe, formats incohérents, valeurs aberrantes) pour reproduire les
conditions réelles d'un cas métier.

## Contexte

Un ministère de la santé collecte les données de consultations de plusieurs
centres répartis sur les 10 régions du Cameroun. Les données brutes contiennent
des problèmes typiques d'une collecte de terrain : c'est le rôle de l'analyste
de les nettoyer, de les transformer en indicateurs exploitables, puis d'en
tirer des recommandations concrètes pour le ministère.

Le jeu de données (`data/raw_data.csv`) est **simulé** — il ne contient aucune
donnée patient réelle.

## Résultats clés

- **10 300 lignes brutes → 10 000 consultations nettoyées** (300 doublons
  supprimés) réparties sur **150 centres de santé**, **30 districts** et
  **10 régions**.
- **18 %** des consultations sont concernées par une rupture de stock de
  médicaments, avec des écarts marqués entre régions.
- Seuls **33,4 %** des patients disposent d'une couverture d'assurance
  (61,6 % sans assurance, 5 % non renseigné).
- L'anémie, la malnutrition et les infections respiratoires dominent les
  diagnostics ; le diabète, la tuberculose et l'hypertension présentent les
  coûts moyens de traitement les plus élevés.
- La corrélation entre âge du patient et coût du traitement est quasi nulle
  (r ≈ 0,02) : le coût dépend du diagnostic et du type de consultation, pas
  de l'âge.

Détail complet, méthodologie et recommandations : voir le
[rapport d'analyse](report/rapport.html) et la section
[Recommandations](#recommandations) ci-dessous.

## Structure du projet

```
dataSante_cameroon/
├── R/                          # Pipeline, exécuté dans l'ordre 01 → 07
│   ├── 01_import.R             # Import du CSV brut
│   ├── 02_exploration.R        # Diagnostic qualité des données brutes
│   ├── 03_cleaning.R           # Nettoyage (dates, régions, genre, coûts, âges, doublons)
│   ├── 04_transformation.R     # Variables dérivées (mois, tranche d'âge, indicateurs...)
│   ├── 05_business_analysis.R  # 9 questions métier → tables de résultats
│   ├── 06_visualisation.R      # 9 graphiques ggplot2
│   └── 07_descriptive_stats.R  # Statistiques descriptives
├── data/
│   ├── raw_data.csv            # Données brutes (simulées)
│   ├── clean_data.csv / .rds   # Après nettoyage
│   └── transformed_data.csv / .rds  # Après transformation (dataset final)
├── outputs/
│   ├── exploration_report.txt        # Rapport d'exploration (texte)
│   ├── descriptive_stats_report.txt  # Rapport de statistiques descriptives
│   ├── figures/                      # 9 graphiques (.png)
│   └── tables/                       # 12 tables de résultats métier (.csv)
├── report/
│   ├── rapport.Rmd             # Rapport R Markdown (source)
│   └── rapport.html            # Rapport HTML généré
├── shiny_app/                  # Dashboard interactif
│   ├── global.R / ui.R / server.R
│   └── www/custom.css
├── LICENSE
└── .gitignore
```

## Le dataset

12 variables par consultation : identifiant patient, date, région, district,
centre de santé, âge, genre, diagnostic, coût du traitement, disponibilité du
médicament, type de consultation (Urgence / Externe / Suivi / Prénatal /
Vaccination), statut d'assurance.

Problèmes identifiés en phase d'exploration et traités en phase de nettoyage
(détail dans `outputs/exploration_report.txt` et `R/03_cleaning.R`) :

| Problème | Ampleur | Traitement appliqué |
|---|---|---|
| Doublons de consultations | 300 lignes | Suppression (même patient/date/centre/type) |
| Région : fautes de frappe/casse (`CENTER`, `Ctr`, `litoral`, `SW`...) | 20 variantes → 10 régions réelles | Normalisation par table de correspondance |
| Région manquante | 518 lignes (5,0 %) | Imputation via la correspondance district → région |
| Genre : variantes (`Male`, `M`, `Masculin`...) | 512 lignes manquantes (5,0 %) | Normalisation vers Homme/Femme ; non-imputable → « Non renseigné » |
| Diagnostic manquant | 800 lignes (7,8 %) | Étiqueté « Non renseigné » (pas de biais systématique détecté) |
| Coût de traitement manquant | 516 lignes (5,0 %) | Imputation par la médiane du type de consultation |
| Coût négatif | 16 lignes | Invalidé puis imputé |
| Coût aberrant (règle IQR, > 42,83 $) | 39 lignes | Invalidé puis imputé |
| Âge négatif ou > 110 ans | 50 lignes | Invalidé puis imputé par la médiane du type de consultation |
| Statut d'assurance manquant | 520 lignes (5,0 %) | Étiqueté « Non renseigné » |
| Dates sur deux formats (`AAAA-MM-JJ` et `JJ/MM/AAAA`) | 200 lignes | Détection et conversion en type `Date` unique |

Le dataset final conserve des indicateurs de transparence (`age_imputed`,
`cost_imputed`, `cost_outlier`) permettant de distinguer une valeur observée
d'une valeur imputée dans toute analyse ultérieure.

## Dashboard interactif

Le dossier `shiny_app/` contient un dashboard Shiny (`bslib` + `plotly` + `DT`)
avec 5 pages (Vue d'ensemble, Régions & centres, Diagnostics & coûts,
Démographie, Données) et des filtres globaux (période, région, type de
consultation, diagnostic, genre).

Pour le lancer localement :

```r
shiny::runApp("shiny_app")
```

## Reproduire l'analyse

Prérequis : R (≥ 4.1) et les packages suivants :

```r
install.packages(c(
  "readr", "dplyr", "stringr", "lubridate", "tidyr",
  "ggplot2", "scales", "knitr", "rmarkdown",
  "shiny", "bslib", "bsicons", "plotly", "DT"
))
```

Exécuter le pipeline dans l'ordre, depuis la racine du projet :

```r
source("R/01_import.R")
source("R/02_exploration.R")
source("R/03_cleaning.R")
source("R/04_transformation.R")
source("R/05_business_analysis.R")
source("R/06_visualisation.R")
source("R/07_descriptive_stats.R")
```

Puis générer le rapport HTML :

```r
rmarkdown::render("report/rapport.Rmd")
```

## Recommandations

Sur la base de cette analyse, les recommandations adressées au ministère de la
santé sont détaillées dans le [rapport](report/rapport.html) (section 6) :
renforcement de la chaîne d'approvisionnement en médicaments dans les régions
à fort taux de rupture, extension de la couverture d'assurance, programmes
ciblés contre l'anémie et la malnutrition, budgétisation prioritaire des
maladies chroniques, amélioration de la qualité de saisie des données en
centre de santé, et suivi mensuel via le dashboard.

## Stack technique

R · dplyr · stringr · lubridate · tidyr · ggplot2 · scales · knitr/rmarkdown ·
Shiny · bslib · plotly · DT

## Licence

Ce projet est distribué sous licence [MIT](LICENSE). Le jeu de données est
entièrement simulé et ne contient aucune donnée personnelle réelle.

---

Repo : [github.com/Late-in-data/observatoire-sante-cameroun](https://github.com/Late-in-data/observatoire-sante-cameroun)
