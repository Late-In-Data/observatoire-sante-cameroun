# =============================================================================
# 07_descriptive_stats.R
# Etape 7 du workflow Data Analyst : STATISTIQUES DESCRIPTIVES
# Objectif : resumer les donnees (moyenne, mediane, variance, distribution)
# pour comprendre les tendances generales.
# =============================================================================

library(dplyr)

df <- readRDS("data/transformed_data.rds")

sink("outputs/descriptive_stats_report.txt", split = TRUE)

cat("=============================================================\n")
cat("STATISTIQUES DESCRIPTIVES - consultations de sante (Cameroun, 2025)\n")
cat("=============================================================\n\n")

cat("Nombre total de consultations :", nrow(df), "\n")
cat("Nombre de centres de sante :", n_distinct(df$facility_name), "\n")
cat("Nombre de districts :", n_distinct(df$district), "\n")
cat("Nombre de regions :", n_distinct(df$region), "\n\n")

describe_num <- function(x, label) {
  cat("---", label, "---\n")
  cat("Moyenne  :", round(mean(x, na.rm = TRUE), 2), "\n")
  cat("Mediane  :", round(median(x, na.rm = TRUE), 2), "\n")
  cat("Ecart-type :", round(sd(x, na.rm = TRUE), 2), "\n")
  cat("Variance :", round(var(x, na.rm = TRUE), 2), "\n")
  cat("Min / Max :", round(min(x, na.rm = TRUE), 2), "/", round(max(x, na.rm = TRUE), 2), "\n")
  q <- quantile(x, c(.25, .5, .75), na.rm = TRUE)
  cat("Q1 / Q3  :", round(q[1], 2), "/", round(q[3], 2), "\n\n")
}

describe_num(df$patient_age, "Age des patients (ans)")
describe_num(df$treatment_cost, "Cout du traitement ($)")

cat("--- Distribution par tranche d'age ---\n")
print(round(100 * prop.table(table(df$age_group)), 1))

cat("\n--- Distribution par genre ---\n")
print(round(100 * prop.table(table(df$gender)), 1))

cat("\n--- Distribution par type de consultation ---\n")
print(round(100 * prop.table(table(df$consultation_type)), 1))

cat("\n--- Distribution par statut d'assurance ---\n")
print(round(100 * prop.table(table(df$insurance_status)), 1))

cat("\n--- Taux global de rupture de stock ---\n")
cat(round(100 * mean(df$is_stockout), 1), "%\n")

cat("\n--- Correlation age / cout du traitement ---\n")
cat("Coefficient de correlation (Pearson) :", round(cor(df$patient_age, df$treatment_cost), 3), "\n")

cat("\n--- Cout du traitement par region (resume) ---\n")
print(df %>%
  group_by(region) %>%
  summarise(moyenne = round(mean(treatment_cost), 2),
            mediane = round(median(treatment_cost), 2),
            ecart_type = round(sd(treatment_cost), 2),
            .groups = "drop") %>%
  arrange(desc(moyenne)), n = Inf)

cat("\n--- Qualite des donnees apres nettoyage ---\n")
cat("Ages imputes (valeur aberrante remplacee par la mediane) :", sum(df$age_imputed), "\n")
cat("Couts imputes (valeur manquante/aberrante remplacee par la mediane) :", sum(df$cost_imputed), "\n")
cat("Couts identifies comme aberrants (regle IQR) :", sum(df$cost_outlier), "\n")

sink()

cat("Rapport de statistiques descriptives ecrit dans outputs/descriptive_stats_report.txt\n")
