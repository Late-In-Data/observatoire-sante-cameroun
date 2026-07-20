# =============================================================================
# 03_cleaning.R
# Etape 3 du workflow Data Analyst : DATA CLEANING
# Objectif : produire un dataset fiable a partir des donnees brutes.
#
# Problemes traites (identifies en phase d'exploration) :
#   - doublons de consultations (meme patient/date/centre saisis deux fois)
#   - fautes de frappe / incoherences de casse dans "region" et "gender"
#   - regions manquantes -> imputees via la correspondance district -> region
#   - dates dans deux formats (YYYY-MM-DD et DD/MM/YYYY)
#   - ages invalides (negatifs ou > 110 ans)
#   - couts de traitement invalides (negatifs ou aberrants au sens IQR)
#   - valeurs manquantes categorielles -> categorie explicite "Non renseigne"
# =============================================================================

library(dplyr)
library(stringr)
library(lubridate)

raw <- readRDS("data/01_raw.rds")

# -----------------------------------------------------------------------
# 1. Dates : deux formats coexistent (2025-05-06 et 01/05/2025)
# -----------------------------------------------------------------------
parse_mixed_date <- function(x) {
  iso  <- as.Date(x, format = "%Y-%m-%d")
  dmy_ <- as.Date(x, format = "%d/%m/%Y")
  coalesce(iso, dmy_)
}

# -----------------------------------------------------------------------
# 2. Region : normalisation des fautes de frappe / casse
# -----------------------------------------------------------------------
normalize_region <- function(x) {
  key <- str_trim(str_to_lower(x))
  case_when(
    key %in% c("centre", "center", "ctr")            ~ "Centre",
    key %in% c("littoral", "litoral")                 ~ "Littoral",
    key %in% c("sud-ouest", "sw", "sud ouest")         ~ "Sud-Ouest",
    key == "adamaoua"                                  ~ "Adamaoua",
    key == "est"                                       ~ "Est",
    key == "extrême-nord"                              ~ "Extrême-Nord",
    key == "nord"                                      ~ "Nord",
    key == "nord-ouest"                                ~ "Nord-Ouest",
    key == "ouest"                                     ~ "Ouest",
    key == "sud"                                       ~ "Sud",
    TRUE                                                ~ NA_character_
  )
}

# -----------------------------------------------------------------------
# 3. Gender : normalisation
# -----------------------------------------------------------------------
normalize_gender <- function(x) {
  key <- str_trim(str_to_lower(x))
  case_when(
    key %in% c("m", "male", "masculin")   ~ "Homme",
    key %in% c("f", "female", "feminin")  ~ "Femme",
    TRUE                                    ~ NA_character_
  )
}

clean <- raw %>%
  mutate(
    consultation_date = parse_mixed_date(consultation_date),
    region             = normalize_region(region),
    gender             = normalize_gender(gender),
    district           = str_trim(district),
    facility_name      = str_trim(facility_name),
    diagnosis          = str_trim(diagnosis),
    patient_age        = if_else(patient_age < 0 | patient_age > 110, NA_real_, patient_age),
    treatment_cost      = if_else(treatment_cost < 0, NA_real_, treatment_cost)
  )

# -----------------------------------------------------------------------
# 4. Imputation region manquante via la correspondance district -> region
#    (un district appartient toujours a une seule region reelle)
# -----------------------------------------------------------------------
district_region_map <- clean %>%
  filter(!is.na(region)) %>%
  count(district, region) %>%
  group_by(district) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(district, region_ref = region)

clean <- clean %>%
  left_join(district_region_map, by = "district") %>%
  mutate(region = coalesce(region, region_ref)) %>%
  select(-region_ref)

# -----------------------------------------------------------------------
# 5. Cout du traitement : traitement des valeurs aberrantes (regle IQR)
#    puis imputation par la mediane du meme type de consultation.
# -----------------------------------------------------------------------
cost_q <- quantile(clean$treatment_cost, c(.25, .75), na.rm = TRUE)
cost_iqr <- IQR(clean$treatment_cost, na.rm = TRUE)
cost_upper_fence <- cost_q[["75%"]] + 1.5 * cost_iqr

clean <- clean %>%
  mutate(
    cost_outlier = !is.na(treatment_cost) & treatment_cost > cost_upper_fence,
    treatment_cost = if_else(cost_outlier, NA_real_, treatment_cost)
  )

cost_median_by_type <- clean %>%
  filter(!is.na(treatment_cost)) %>%
  group_by(consultation_type) %>%
  summarise(median_cost = median(treatment_cost), .groups = "drop")

clean <- clean %>%
  left_join(cost_median_by_type, by = "consultation_type") %>%
  mutate(
    cost_imputed   = is.na(treatment_cost),
    treatment_cost = round(coalesce(treatment_cost, median_cost), 2)
  ) %>%
  select(-median_cost)

# -----------------------------------------------------------------------
# 6. Age : imputation par la mediane du meme type de consultation
# -----------------------------------------------------------------------
age_median_by_type <- clean %>%
  filter(!is.na(patient_age)) %>%
  group_by(consultation_type) %>%
  summarise(median_age = median(patient_age), .groups = "drop")

clean <- clean %>%
  left_join(age_median_by_type, by = "consultation_type") %>%
  mutate(
    age_imputed = is.na(patient_age),
    patient_age = round(coalesce(patient_age, median_age))
  ) %>%
  select(-median_age)

# -----------------------------------------------------------------------
# 7. Categories manquantes restantes -> libelle explicite
# -----------------------------------------------------------------------
clean <- clean %>%
  mutate(
    region            = coalesce(region, "Non renseigné"),
    gender            = coalesce(gender, "Non renseigné"),
    diagnosis         = if_else(is.na(diagnosis) | diagnosis == "", "Non renseigné", diagnosis),
    insurance_status  = coalesce(insurance_status, "Non renseigné")
  )

# -----------------------------------------------------------------------
# 8. Doublons : memes consultations saisies deux fois
# -----------------------------------------------------------------------
n_before <- nrow(clean)
clean <- clean %>%
  distinct(patient_id, consultation_date, facility_name, consultation_type, .keep_all = TRUE)
n_after <- nrow(clean)

cat("Doublons supprimes :", n_before - n_after, "\n")
cat("Lignes avant nettoyage :", nrow(raw), "\n")
cat("Lignes apres nettoyage :", n_after, "\n")

# -----------------------------------------------------------------------
# 9. Sauvegarde
# -----------------------------------------------------------------------
dir.create("data", showWarnings = FALSE)
saveRDS(clean, "data/clean_data.rds")
write.csv(clean, "data/clean_data.csv", row.names = FALSE, na = "")

cat("\nDonnees propres sauvegardees : data/clean_data.rds / data/clean_data.csv\n")
cat("Valeurs manquantes restantes :\n")
print(sapply(clean, function(x) sum(is.na(x))))
