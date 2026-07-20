# =============================================================================
# 06_visualisation.R
# Etape 6 du workflow Data Analyst : VISUALISATION
# Objectif : creer des graphiques clairs pour communiquer les resultats.
# Charte graphique "sante" validee (voir skill dataviz - palette CVD-safe) :
#   bleu clinique #2a78d6 (mesure/magnitude), vert #1baf7a (feminin/bon etat),
#   rouge #d03b3b (critique/rupture), gris ardoise pour texte/grilles.
# =============================================================================

library(dplyr)
library(ggplot2)
library(scales)

df <- readRDS("data/transformed_data.rds")
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)

# --- Palette sante (validee CVD-safe) --------------------------------------
col_blue   <- "#2a78d6"   # mesure / magnitude generique
col_aqua   <- "#1baf7a"   # feminin / disponible / bon
col_navy   <- "#184f95"   # accent fonce
col_red    <- "#d03b3b"   # critique (rupture de stock)
col_amber  <- "#eda100"   # attention moderee
col_grid   <- "#e1e0d9"
col_axis   <- "#c3c2b7"
col_text   <- "#0b0b0b"
col_text2  <- "#52514e"
col_muted  <- "#898781"
bg         <- "#fcfcfb"

theme_sante <- function(base_size = 12) {
  theme_minimal(base_size = base_size, base_family = "sans") %+replace%
    theme(
      plot.background   = element_rect(fill = bg, colour = NA),
      panel.background  = element_rect(fill = bg, colour = NA),
      panel.grid.major  = element_line(colour = col_grid, linewidth = 0.35),
      panel.grid.minor  = element_blank(),
      axis.line         = element_line(colour = col_axis, linewidth = 0.4),
      axis.ticks        = element_blank(),
      axis.text         = element_text(colour = col_text2, size = rel(0.85)),
      axis.title        = element_text(colour = col_text2, size = rel(0.9)),
      plot.title        = element_text(colour = col_text, face = "bold", size = rel(1.25), margin = margin(b = 4)),
      plot.subtitle     = element_text(colour = col_muted, size = rel(0.95), margin = margin(b = 10)),
      plot.caption      = element_text(colour = col_muted, size = rel(0.75), hjust = 0),
      legend.title      = element_text(colour = col_text2, size = rel(0.85)),
      legend.text       = element_text(colour = col_text2, size = rel(0.8)),
      legend.position   = "top",
      legend.justification = "left",
      plot.margin       = margin(16, 20, 12, 16)
    )
}

save_plot <- function(p, name, width = 8, height = 5.5) {
  ggsave(file.path("outputs/figures", paste0(name, ".png")), p,
         width = width, height = height, dpi = 200, bg = bg)
}

# -----------------------------------------------------------------------
# 1. Consultations par region
# -----------------------------------------------------------------------
p1_data <- df %>% count(region, sort = TRUE)
p1 <- ggplot(p1_data, aes(x = reorder(region, n), y = n)) +
  geom_col(fill = col_blue, width = 0.7) +
  geom_text(aes(label = comma(n)), hjust = -0.15, size = 3.2, colour = col_text2) +
  coord_flip(clip = "off") +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.18))) +
  labs(title = "Consultations par region", subtitle = "Nombre total de consultations enregistrees en 2025",
       x = NULL, y = "Nombre de consultations") +
  theme_sante()
save_plot(p1, "01_consultations_par_region")

# -----------------------------------------------------------------------
# 2. Diagnostics les plus frequents
# -----------------------------------------------------------------------
p2_data <- df %>% filter(diagnosis != "Non renseigné") %>% count(diagnosis, sort = TRUE)
p2 <- ggplot(p2_data, aes(x = reorder(diagnosis, n), y = n)) +
  geom_col(fill = col_blue, width = 0.7) +
  geom_text(aes(label = comma(n)), hjust = -0.15, size = 3.2, colour = col_text2) +
  coord_flip(clip = "off") +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.18))) +
  labs(title = "Diagnostics les plus frequents", subtitle = "Cas enregistres (hors diagnostics non renseignes)",
       x = NULL, y = "Nombre de cas") +
  theme_sante()
save_plot(p2, "02_diagnostics_frequents")

# -----------------------------------------------------------------------
# 3. Evolution mensuelle des consultations
# -----------------------------------------------------------------------
p3_data <- df %>% count(month_num, month)
p3 <- ggplot(p3_data, aes(x = month_num, y = n)) +
  geom_area(fill = col_blue, alpha = 0.12) +
  geom_line(colour = col_blue, linewidth = 1) +
  geom_point(colour = col_blue, size = 2) +
  scale_x_continuous(breaks = 1:12, labels = p3_data$month[order(p3_data$month_num)]) +
  scale_y_continuous(labels = comma, limits = c(0, NA)) +
  labs(title = "Evolution mensuelle des consultations", subtitle = "Annee 2025, toutes regions confondues",
       x = NULL, y = "Nombre de consultations") +
  theme_sante() +
  theme(axis.text.x = element_text(angle = 40, hjust = 1))
save_plot(p3, "03_evolution_mensuelle")

# -----------------------------------------------------------------------
# 4. Cout moyen par diagnostic
# -----------------------------------------------------------------------
p4_data <- df %>% filter(diagnosis != "Non renseigné") %>%
  group_by(diagnosis) %>% summarise(cout_moyen = mean(treatment_cost), .groups = "drop")
p4 <- ggplot(p4_data, aes(x = reorder(diagnosis, cout_moyen), y = cout_moyen)) +
  geom_col(fill = col_navy, width = 0.7) +
  geom_text(aes(label = dollar(cout_moyen, prefix = "", suffix = " $")), hjust = -0.15, size = 3.2, colour = col_text2) +
  coord_flip(clip = "off") +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.2))) +
  labs(title = "Cout moyen du traitement par diagnostic", subtitle = "En dollars US par consultation",
       x = NULL, y = "Cout moyen ($)") +
  theme_sante()
save_plot(p4, "04_cout_moyen_par_diagnostic")

# -----------------------------------------------------------------------
# 5. Taux de rupture de stock par region
# -----------------------------------------------------------------------
p5_data <- df %>% group_by(region) %>% summarise(taux = 100 * mean(is_stockout), .groups = "drop")
p5 <- ggplot(p5_data, aes(x = reorder(region, taux), y = taux)) +
  geom_col(aes(fill = taux), width = 0.7, show.legend = FALSE) +
  geom_text(aes(label = paste0(round(taux, 1), "%")), hjust = -0.15, size = 3.2, colour = col_text2) +
  coord_flip(clip = "off") +
  scale_fill_gradient(low = "#9ec5f4", high = col_red) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, 0.18))) +
  labs(title = "Taux de rupture de stock de medicaments par region",
       subtitle = "Part des consultations avec medicament indisponible (Stockout)",
       x = NULL, y = "Taux de rupture") +
  theme_sante()
save_plot(p5, "05_taux_rupture_stock_region")

# -----------------------------------------------------------------------
# 6. Couverture d'assurance
# -----------------------------------------------------------------------
p6_data <- df %>% count(insurance_status) %>% mutate(pct = n / sum(n))
p6 <- ggplot(p6_data, aes(x = reorder(insurance_status, n), y = n)) +
  geom_col(fill = col_blue, width = 0.55) +
  geom_text(aes(label = percent(pct, accuracy = 0.1)), hjust = -0.15, size = 3.4, colour = col_text2) +
  coord_flip(clip = "off") +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.18))) +
  labs(title = "Couverture d'assurance des patients", subtitle = "Repartition des consultations par statut d'assurance",
       x = NULL, y = "Nombre de consultations") +
  theme_sante()
save_plot(p6, "06_couverture_assurance", height = 3.8)

# -----------------------------------------------------------------------
# 7. Pyramide des ages (Homme / Femme)
# -----------------------------------------------------------------------
p7_data <- df %>%
  filter(gender %in% c("Homme", "Femme")) %>%
  count(age_group, gender) %>%
  mutate(n_signed = if_else(gender == "Homme", -n, n))
p7 <- ggplot(p7_data, aes(x = age_group, y = n_signed, fill = gender)) +
  geom_col(width = 0.7) +
  geom_hline(yintercept = 0, colour = col_axis, linewidth = 0.4) +
  coord_flip() +
  scale_y_continuous(labels = function(x) comma(abs(x))) +
  scale_fill_manual(values = c("Homme" = col_blue, "Femme" = col_aqua), name = NULL) +
  labs(title = "Pyramide des ages des patients", subtitle = "Repartition des consultations par tranche d'age et genre",
       x = NULL, y = "Nombre de consultations") +
  theme_sante()
save_plot(p7, "07_pyramide_ages")

# -----------------------------------------------------------------------
# 8. Distribution des couts par type de consultation
# -----------------------------------------------------------------------
p8 <- ggplot(df, aes(x = reorder(consultation_type, treatment_cost, FUN = median), y = treatment_cost)) +
  geom_boxplot(fill = col_blue, alpha = 0.65, colour = col_navy, outlier.colour = col_muted, outlier.size = 0.8, width = 0.55) +
  coord_flip() +
  scale_y_continuous(labels = comma) +
  labs(title = "Distribution du cout du traitement par type de consultation",
       subtitle = "Mediane, quartiles et valeurs extremes (apres nettoyage des aberrations)",
       x = NULL, y = "Cout du traitement ($)") +
  theme_sante()
save_plot(p8, "08_distribution_cout_par_type")

# -----------------------------------------------------------------------
# 9. Repartition par type de consultation
# -----------------------------------------------------------------------
p9_data <- df %>% count(consultation_type, sort = TRUE) %>% mutate(pct = n / sum(n))
p9 <- ggplot(p9_data, aes(x = reorder(consultation_type, n), y = n)) +
  geom_col(fill = col_blue, width = 0.65) +
  geom_text(aes(label = percent(pct, accuracy = 0.1)), hjust = -0.15, size = 3.2, colour = col_text2) +
  coord_flip(clip = "off") +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.18))) +
  labs(title = "Repartition des consultations par type", subtitle = NULL,
       x = NULL, y = "Nombre de consultations") +
  theme_sante()
save_plot(p9, "09_repartition_type_consultation", height = 4.5)

cat("9 graphiques sauvegardes dans outputs/figures/\n")
