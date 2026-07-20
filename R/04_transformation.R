# =============================================================================
# 04_transformation.R
# Etape 4 du workflow Data Analyst : TRANSFORMATION
# Objectif : creer de nouvelles variables utiles pour l'analyse business.
# =============================================================================

library(dplyr)
library(lubridate)

clean <- readRDS("data/clean_data.rds")

mois_fr <- c("Janvier", "Fevrier", "Mars", "Avril", "Mai", "Juin",
             "Juillet", "Aout", "Septembre", "Octobre", "Novembre", "Decembre")
jours_fr <- c("Lundi", "Mardi", "Mercredi", "Jeudi", "Vendredi", "Samedi", "Dimanche")

transformed <- clean %>%
  mutate(
    year          = year(consultation_date),
    month_num     = month(consultation_date),
    month         = factor(mois_fr[month_num], levels = mois_fr),
    quarter       = quarter(consultation_date),
    day_of_week   = factor(jours_fr[wday(consultation_date, week_start = 1)], levels = jours_fr),
    is_weekend    = wday(consultation_date, week_start = 1) %in% c(6, 7),

    age_group = cut(
      patient_age,
      breaks = c(-Inf, 4, 14, 24, 44, 64, Inf),
      labels = c("0-4 ans", "5-14 ans", "15-24 ans", "25-44 ans", "45-64 ans", "65 ans et +"),
      right = TRUE
    ),

    cost_category = cut(
      treatment_cost,
      breaks = quantile(treatment_cost, c(0, .25, .5, .75, 1), na.rm = TRUE),
      labels = c("Faible", "Modere", "Eleve", "Tres eleve"),
      include.lowest = TRUE
    ),

    is_stockout   = medication_available == "Stockout",
    is_insured    = insurance_status == "Insured",
    is_emergency  = consultation_type == "Emergency",

    cost_per_year_of_age = if_else(patient_age > 0, round(treatment_cost / patient_age, 2), NA_real_)
  )

# Ordonner les facteurs pour un affichage coherent dans les graphiques/dashboard
transformed <- transformed %>%
  mutate(
    age_group = factor(age_group, levels = c("0-4 ans", "5-14 ans", "15-24 ans", "25-44 ans", "45-64 ans", "65 ans et +")),
    cost_category = factor(cost_category, levels = c("Faible", "Modere", "Eleve", "Tres eleve"))
  )

dir.create("data", showWarnings = FALSE)
saveRDS(transformed, "data/transformed_data.rds")
write.csv(transformed, "data/transformed_data.csv", row.names = FALSE, na = "")

cat("Variables ajoutees : year, month, quarter, day_of_week, is_weekend,\n")
cat("  age_group, cost_category, is_stockout, is_insured, is_emergency,\n")
cat("  cost_per_year_of_age\n")
cat("Dimensions finales :", nrow(transformed), "lignes x", ncol(transformed), "colonnes\n")
cat("Sauvegarde : data/transformed_data.rds / data/transformed_data.csv\n")
