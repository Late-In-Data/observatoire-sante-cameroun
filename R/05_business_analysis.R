# =============================================================================
# 05_business_analysis.R
# Etape 5 du workflow Data Analyst : ANALYSE BUSINESS
# Objectif : repondre a des questions metier concretes pour le ministere
# de la sante (le business attend des reponses, pas juste des tableaux).
# =============================================================================

library(dplyr)
library(tidyr)

df <- readRDS("data/transformed_data.rds")
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

save_table <- function(x, name) {
  write.csv(x, file.path("outputs/tables", paste0(name, ".csv")), row.names = FALSE)
}

# -----------------------------------------------------------------------
# Q1. Quelles regions concentrent le plus de consultations et de couts ?
# -----------------------------------------------------------------------
q1_region <- df %>%
  group_by(region) %>%
  summarise(
    consultations = n(),
    cout_total    = sum(treatment_cost),
    cout_moyen    = round(mean(treatment_cost), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(consultations))
save_table(q1_region, "q1_consultations_par_region")

# -----------------------------------------------------------------------
# Q2. Quels sont les diagnostics les plus frequents, globalement et par region ?
# -----------------------------------------------------------------------
q2_diag <- df %>%
  filter(diagnosis != "Non renseigné") %>%
  count(diagnosis, sort = TRUE) %>%
  mutate(pct = round(100 * n / sum(n), 1))
save_table(q2_diag, "q2_diagnostics_frequents")

q2_diag_region <- df %>%
  filter(diagnosis != "Non renseigné") %>%
  count(region, diagnosis) %>%
  group_by(region) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  rename(diagnostic_principal = diagnosis, n_cas = n)
save_table(q2_diag_region, "q2_diagnostic_principal_par_region")

# -----------------------------------------------------------------------
# Q3. Cout moyen du traitement par diagnostic et par type de consultation
# -----------------------------------------------------------------------
q3_cost_diag <- df %>%
  filter(diagnosis != "Non renseigné") %>%
  group_by(diagnosis) %>%
  summarise(cout_moyen = round(mean(treatment_cost), 2),
            cout_median = round(median(treatment_cost), 2),
            n = n(), .groups = "drop") %>%
  arrange(desc(cout_moyen))
save_table(q3_cost_diag, "q3_cout_par_diagnostic")

q3_cost_type <- df %>%
  group_by(consultation_type) %>%
  summarise(cout_moyen = round(mean(treatment_cost), 2), n = n(), .groups = "drop") %>%
  arrange(desc(cout_moyen))
save_table(q3_cost_type, "q3_cout_par_type_consultation")

# -----------------------------------------------------------------------
# Q4. Rupture de stock de medicaments : ou est-elle la plus critique ?
# -----------------------------------------------------------------------
q4_stockout_region <- df %>%
  group_by(region) %>%
  summarise(
    consultations = n(),
    taux_rupture = round(100 * mean(is_stockout), 1),
    .groups = "drop"
  ) %>%
  arrange(desc(taux_rupture))
save_table(q4_stockout_region, "q4_taux_rupture_stock_par_region")

q4_stockout_diag <- df %>%
  filter(diagnosis != "Non renseigné") %>%
  group_by(diagnosis) %>%
  summarise(taux_rupture = round(100 * mean(is_stockout), 1), n = n(), .groups = "drop") %>%
  arrange(desc(taux_rupture))
save_table(q4_stockout_diag, "q4_taux_rupture_stock_par_diagnostic")

# -----------------------------------------------------------------------
# Q5. Couverture assurance : qui est couvert, et quel impact sur le cout ?
# -----------------------------------------------------------------------
q5_insurance <- df %>%
  group_by(insurance_status) %>%
  summarise(
    consultations = n(),
    pct = round(100 * n() / nrow(df), 1),
    cout_moyen = round(mean(treatment_cost), 2),
    .groups = "drop"
  )
save_table(q5_insurance, "q5_couverture_assurance")

q5_insurance_region <- df %>%
  group_by(region) %>%
  summarise(taux_couverture = round(100 * mean(is_insured), 1), .groups = "drop") %>%
  arrange(taux_couverture)
save_table(q5_insurance_region, "q5_taux_couverture_par_region")

# -----------------------------------------------------------------------
# Q6. Profil demographique : repartition par age et par genre
# -----------------------------------------------------------------------
q6_age_gender <- df %>%
  count(age_group, gender) %>%
  pivot_wider(names_from = gender, values_from = n, values_fill = 0)
save_table(q6_age_gender, "q6_pyramide_ages_genre")

q6_diag_age <- df %>%
  filter(diagnosis != "Non renseigné") %>%
  count(age_group, diagnosis) %>%
  group_by(age_group) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup()
save_table(q6_diag_age, "q6_diagnostic_dominant_par_tranche_age")

# -----------------------------------------------------------------------
# Q7. Tendance temporelle : evolution mensuelle des consultations
# -----------------------------------------------------------------------
q7_month <- df %>%
  group_by(month_num, month) %>%
  summarise(consultations = n(), cout_total = sum(treatment_cost), .groups = "drop") %>%
  arrange(month_num)
save_table(q7_month, "q7_evolution_mensuelle")

# -----------------------------------------------------------------------
# Q8. Centres de sante : charge de travail et urgences
# -----------------------------------------------------------------------
q8_facility <- df %>%
  group_by(facility_name, region) %>%
  summarise(
    consultations = n(),
    pct_urgences  = round(100 * mean(is_emergency), 1),
    taux_rupture  = round(100 * mean(is_stockout), 1),
    .groups = "drop"
  ) %>%
  arrange(desc(consultations))
save_table(q8_facility, "q8_charge_par_centre")

# -----------------------------------------------------------------------
# Q9. Type de consultation : repartition et poids dans les urgences
# -----------------------------------------------------------------------
q9_type <- df %>%
  count(consultation_type, sort = TRUE) %>%
  mutate(pct = round(100 * n / sum(n), 1))
save_table(q9_type, "q9_repartition_type_consultation")

cat("Tables d'analyse business sauvegardees dans outputs/tables/\n")
cat(" -", nrow(q1_region), "regions analysees\n")
cat(" -", nrow(q2_diag), "diagnostics distincts\n")
cat(" -", nrow(q8_facility), "centres de sante analyses\n")
