# =============================================================================
# ui.R - Observatoire Sante Cameroun
# Dashboard Shiny professionnel : navbar + sidebar de filtres globaux + 5 pages
# =============================================================================

sante_theme <- bs_theme(
  version      = 5,
  bg           = pal$page_bg,
  fg           = pal$ink,
  primary      = pal$teal,     # KPI "volume / identite"
  secondary    = pal$navy,     # accents secondaires
  success      = pal$aqua,     # KPI "positif / disponibilite"
  info         = pal$blue,     # KPI "mesure financiere"
  warning      = pal$amber,    # KPI "attention"
  danger       = pal$red,      # KPI "critique / rupture"
  base_font    = "Segoe UI, -apple-system, BlinkMacSystemFont, Helvetica Neue, Arial, sans-serif",
  heading_font = "Segoe UI, -apple-system, BlinkMacSystemFont, Helvetica Neue, Arial, sans-serif",
  "border-radius" = "0.7rem",
  "card-border-color" = "#e4e9f0"
)

filters_sidebar <- sidebar(
  title = NULL,
  width = 300,
  bg = "#ffffff",
  open = "desktop",
  div(class = "sidebar-title", "Filtres"),
  div(class = "sidebar-caption", "S'appliquent a l'ensemble du tableau de bord"),
  dateRangeInput(
    "flt_dates", "Periode",
    start = date_min, end = date_max,
    min = date_min, max = date_max,
    language = "fr", format = "dd/mm/yyyy", separator = " → "
  ),
  selectizeInput(
    "flt_region", "Region",
    choices = regions_list, selected = regions_list, multiple = TRUE,
    options = list(plugins = list("remove_button"))
  ),
  selectizeInput(
    "flt_type", "Type de consultation",
    choices = types_list, selected = types_list, multiple = TRUE,
    options = list(plugins = list("remove_button"))
  ),
  selectizeInput(
    "flt_diag", "Diagnostic",
    choices = diagnostics_list, selected = diagnostics_list, multiple = TRUE,
    options = list(plugins = list("remove_button"))
  ),
  selectizeInput(
    "flt_gender", "Genre",
    choices = gender_list, selected = gender_list, multiple = TRUE,
    options = list(plugins = list("remove_button"))
  ),
  actionButton("flt_reset", "Reinitialiser les filtres", class = "btn-reset", icon = icon("rotate-left")),
  hr(),
  p(class = "sidebar-caption", textOutput("flt_summary", inline = TRUE))
)

page_navbar(
  title = tags$span(
    tags$span(class = "brand-badge", bs_icon("heart-pulse-fill", size = "1.15rem")),
    tags$span(
      "Observatoire Sante Cameroun",
      tags$span(class = "brand-sub", "Consultations en centres de sante — 2025")
    )
  ),
  id = "nav",
  theme = sante_theme,
  sidebar = filters_sidebar,
  fillable = TRUE,
  window_title = "Observatoire Sante Cameroun",
  header = tags$head(tags$link(rel = "stylesheet", href = "custom.css")),

  nav_panel(
    title = "Vue d'ensemble", icon = bs_icon("speedometer2"),
    uiOutput("kpi_row"),
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Evolution mensuelle des consultations"),
        plotlyOutput("plot_trend", height = 320)
      ),
      card(
        card_header("Repartition par type de consultation"),
        plotlyOutput("plot_type", height = 320)
      )
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Consultations par region"),
        plotlyOutput("plot_region_overview", height = 320)
      ),
      card(
        card_header("Diagnostics les plus frequents"),
        plotlyOutput("plot_diag_overview", height = 320)
      )
    )
  ),

  nav_panel(
    title = "Regions & centres", icon = bs_icon("geo-alt-fill"),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Consultations par region"),
        plotlyOutput("plot_region", height = 360)
      ),
      card(
        card_header("Taux de rupture de stock par region"),
        plotlyOutput("plot_stockout_region", height = 360)
      )
    ),
    card(
      card_header("Charge par centre de sante (top 15)"),
      DTOutput("table_facility")
    )
  ),

  nav_panel(
    title = "Diagnostics & couts", icon = bs_icon("capsule"),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Cout moyen du traitement par diagnostic"),
        plotlyOutput("plot_cost_diag", height = 360)
      ),
      card(
        card_header("Distribution du cout par type de consultation"),
        plotlyOutput("plot_cost_box", height = 360)
      )
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Taux de rupture de stock par diagnostic"),
        plotlyOutput("plot_stockout_diag", height = 320)
      ),
      card(
        card_header("Cout moyen selon la couverture d'assurance"),
        plotlyOutput("plot_cost_insurance", height = 320)
      )
    )
  ),

  nav_panel(
    title = "Demographie", icon = bs_icon("people-fill"),
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Pyramide des ages (par genre)"),
        plotlyOutput("plot_pyramid", height = 380)
      ),
      card(
        card_header("Couverture d'assurance"),
        plotlyOutput("plot_insurance", height = 380)
      )
    ),
    card(
      card_header("Diagnostic dominant par tranche d'age"),
      DTOutput("table_age_diag")
    )
  ),

  nav_panel(
    title = "Donnees", icon = bs_icon("table"),
    card(
      card_header("Consultations filtrees (donnees nettoyees et enrichies)"),
      DTOutput("table_raw")
    )
  ),

  nav_spacer(),
  nav_item(tags$a(bs_icon("download"), " Exporter (CSV)", href = "#", id = "export_hint",
                   class = "nav-link", onclick = "return false;", title = "Utilisez le bouton Export de l'onglet Donnees"))
)
