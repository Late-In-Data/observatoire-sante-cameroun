# =============================================================================
# 01_import.R
# Etape 1 du workflow Data Analyst : IMPORT
# Objectif : charger le dataset brut de consultations de sante (Cameroun)
# =============================================================================

library(readr)
library(dplyr)

raw <- read_csv(
  "data/raw_data.csv",
  col_types = cols(
    patient_id            = col_character(),
    consultation_date     = col_character(),
    region                = col_character(),
    district              = col_character(),
    facility_name         = col_character(),
    patient_age           = col_double(),
    gender                = col_character(),
    diagnosis             = col_character(),
    treatment_cost        = col_double(),
    medication_available  = col_character(),
    consultation_type     = col_character(),
    insurance_status      = col_character()
  ),
  na = c("", "NA", "N/A")
)

cat("Dimensions du dataset brut :", nrow(raw), "lignes x", ncol(raw), "colonnes\n")

dir.create("data", showWarnings = FALSE)
saveRDS(raw, "data/01_raw.rds")

cat("Fichier sauvegarde : data/01_raw.rds\n")
