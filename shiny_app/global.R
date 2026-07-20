# =============================================================================
# global.R - Observatoire Sante Cameroun
# Chargement des donnees, palette et helpers partages par ui.R / server.R
# =============================================================================

library(shiny)
library(bslib)
library(bsicons)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)
library(scales)

# -----------------------------------------------------------------------
# Donnees
# -----------------------------------------------------------------------
df <- readRDS("data/transformed_data.rds")

regions_list     <- sort(unique(df$region))
diagnostics_list <- sort(unique(df$diagnosis[df$diagnosis != "Non renseigné"]))
types_list       <- sort(unique(df$consultation_type))
gender_list       <- sort(unique(df$gender))
date_min <- min(df$consultation_date)
date_max <- max(df$consultation_date)

# -----------------------------------------------------------------------
# Charte graphique "sante" - palette CVD-safe (skill dataviz)
# -----------------------------------------------------------------------
pal <- list(
  teal        = "#0f766e",  # marque / identite principale
  teal_dark   = "#0b544e",
  teal_light  = "#e6f5f3",
  blue        = "#2a78d6",  # mesure / magnitude
  navy        = "#184f95",
  aqua        = "#1baf7a",  # feminin / disponible / bon
  red         = "#d03b3b",  # critique / rupture
  amber       = "#eda100",  # attention
  ink         = "#0b1120",
  ink2        = "#52514e",
  muted       = "#8a94a6",
  grid        = "#e6e9ef",
  surface     = "#ffffff",
  page_bg     = "#f4f7fa"
)

# -----------------------------------------------------------------------
# Theme ggplot partage (coherent avec les figures statiques du rapport)
# -----------------------------------------------------------------------
theme_sante <- function(base_size = 12) {
  theme_minimal(base_size = base_size, base_family = "sans") %+replace%
    theme(
      plot.background   = element_rect(fill = pal$surface, colour = NA),
      panel.background  = element_rect(fill = pal$surface, colour = NA),
      panel.grid.major  = element_line(colour = pal$grid, linewidth = 0.35),
      panel.grid.minor  = element_blank(),
      axis.line         = element_blank(),
      axis.ticks        = element_blank(),
      axis.text         = element_text(colour = pal$ink2, size = rel(0.85)),
      axis.title        = element_text(colour = pal$ink2, size = rel(0.9)),
      plot.title        = element_text(colour = pal$ink, face = "bold", size = rel(1.05), hjust = 0),
      plot.subtitle     = element_text(colour = pal$muted, size = rel(0.85), margin = margin(b = 8)),
      legend.title      = element_blank(),
      legend.text       = element_text(colour = pal$ink2, size = rel(0.85)),
      legend.position   = "top",
      legend.justification = "left",
      strip.text        = element_text(colour = pal$ink, face = "bold"),
      plot.margin       = margin(6, 14, 6, 6)
    )
}

# Rendu plotly homogene : police, fond, marges, barre d'outils epuree
style_plotly <- function(p, height = NULL) {
  p <- ggplotly(p, tooltip = "text", height = height) %>%
    layout(
      font = list(family = "Segoe UI, -apple-system, sans-serif", color = pal$ink2, size = 12),
      paper_bgcolor = pal$surface,
      plot_bgcolor  = pal$surface,
      margin = list(t = 36, r = 16, b = 36, l = 8),
      legend = list(orientation = "h", y = 1.12, x = 0)
    ) %>%
    config(displaylogo = FALSE, modeBarButtonsToRemove = c(
      "select2d", "lasso2d", "autoScale2d", "hoverClosestCartesian", "hoverCompareCartesian"
    ))
  p
}

fmt_int <- function(x) format(round(x), big.mark = " ", scientific = FALSE)
fmt_money <- function(x) paste0(format(round(x, 1), big.mark = " ", nsmall = 1), " $")
fmt_pct <- function(x, digits = 1) paste0(format(round(x, digits), nsmall = digits), " %")

# Format compact, une seule ligne, pour les valeurs pouvant devenir tres grandes
# (evite le retour a la ligne dans les cartes KPI a largeur fixe)
fmt_money_compact <- function(x) {
  if (x >= 1e6) paste0(format(round(x / 1e6, 2), nsmall = 2), " M$")
  else if (x >= 1e3) paste0(format(round(x / 1e3, 1), nsmall = 1), " k$")
  else paste0(format(round(x, 1), nsmall = 1), " $")
}

# tone -> role du theme bootstrap defini dans ui.R (primary=teal, info=bleu,
# success=aqua, warning=ambre, danger=rouge, secondary=navy)
kpi_box <- function(title, value, subtitle = NULL, icon_name = "clipboard-pulse", tone = "primary") {
  value_box(
    title = title,
    value = value,
    if (!is.null(subtitle)) p(subtitle),
    theme_color = tone,
    showcase = bs_icon(icon_name, size = "1.7rem"),
    showcase_layout = showcase_top_right(),
    full_screen = FALSE,
    height = "148px"
  )
}
