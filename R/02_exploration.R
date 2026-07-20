# =============================================================================
# 02_exploration.R
# Etape 2 du workflow Data Analyst : EXPLORATION
# Objectif : comprendre les donnees avant d'agir - structure, valeurs
# manquantes, doublons, categories incoherentes, valeurs aberrantes.
# =============================================================================

library(dplyr)

raw <- readRDS("data/01_raw.rds")

sink("outputs/exploration_report.txt", split = TRUE)

cat("=============================================================\n")
cat("RAPPORT D'EXPLORATION - donnees brutes de consultations\n")
cat("=============================================================\n\n")

cat("--- Structure ---\n")
str(raw)

cat("\n--- Apercu (6 premieres lignes) ---\n")
print(head(raw))

cat("\n--- Valeurs manquantes par colonne ---\n")
na_counts <- sapply(raw, function(x) sum(is.na(x)))
na_pct <- round(100 * na_counts / nrow(raw), 2)
print(data.frame(colonne = names(na_counts), n_manquant = na_counts, pct = na_pct, row.names = NULL))

cat("\n--- Doublons ---\n")
cat("Lignes strictement identiques :", sum(duplicated(raw)), "\n")
dup_ids <- raw %>% count(patient_id) %>% filter(n > 1)
cat("patient_id apparaissant plus d'une fois :", nrow(dup_ids), "\n")

cat("\n--- Categories incoherentes : region ---\n")
print(sort(table(raw$region, useNA = "ifany")))

cat("\n--- Categories incoherentes : gender ---\n")
print(sort(table(raw$gender, useNA = "ifany")))

cat("\n--- Categories : diagnosis ---\n")
print(sort(table(raw$diagnosis, useNA = "ifany")))

cat("\n--- Categories : consultation_type ---\n")
print(sort(table(raw$consultation_type, useNA = "ifany")))

cat("\n--- Categories : medication_available ---\n")
print(sort(table(raw$medication_available, useNA = "ifany")))

cat("\n--- Categories : insurance_status ---\n")
print(sort(table(raw$insurance_status, useNA = "ifany")))

cat("\n--- Valeurs aberrantes : patient_age ---\n")
cat("Min :", min(raw$patient_age, na.rm = TRUE), "| Max :", max(raw$patient_age, na.rm = TRUE), "\n")
cat("Ages negatifs :", sum(raw$patient_age < 0, na.rm = TRUE), "\n")
cat("Ages > 110 ans :", sum(raw$patient_age > 110, na.rm = TRUE), "\n")

cat("\n--- Valeurs aberrantes : treatment_cost ---\n")
cat("Min :", min(raw$treatment_cost, na.rm = TRUE), "| Max :", max(raw$treatment_cost, na.rm = TRUE), "\n")
cat("Couts negatifs :", sum(raw$treatment_cost < 0, na.rm = TRUE), "\n")
q <- quantile(raw$treatment_cost, c(.25, .5, .75, .95, .99), na.rm = TRUE)
print(q)
iqr <- IQR(raw$treatment_cost, na.rm = TRUE)
upper_fence <- q["75%"] + 1.5 * iqr
cat("Borne superieure IQR (outliers) :", round(upper_fence, 2), "\n")
cat("Nb valeurs au-dessus de la borne IQR :", sum(raw$treatment_cost > upper_fence, na.rm = TRUE), "\n")

cat("\n--- Dates ---\n")
dates_parsed <- as.Date(raw$consultation_date)
cat("Dates non convertibles :", sum(is.na(dates_parsed) & !is.na(raw$consultation_date)), "\n")
cat("Etendue :", as.character(min(dates_parsed, na.rm = TRUE)), "->", as.character(max(dates_parsed, na.rm = TRUE)), "\n")

cat("\n--- Coherence district / region (avant nettoyage) ---\n")
tab <- raw %>% filter(!is.na(region)) %>% count(district, region) %>% arrange(district)
cat("Nombre de couples district-region distincts :", nrow(tab), "\n")
cat("(un district devrait correspondre a une seule region reelle ; les variantes\n")
cat(" ci-dessus sont des fautes de frappe/casse a corriger)\n")

sink()

cat("Rapport d'exploration ecrit dans outputs/exploration_report.txt\n")
