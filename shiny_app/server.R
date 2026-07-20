# =============================================================================
# server.R - Observatoire Sante Cameroun
# =============================================================================

function(input, output, session) {

  # -----------------------------------------------------------------------
  # Reinitialisation des filtres
  # -----------------------------------------------------------------------
  observeEvent(input$flt_reset, {
    updateDateRangeInput(session, "flt_dates", start = date_min, end = date_max)
    updateSelectizeInput(session, "flt_region", selected = regions_list)
    updateSelectizeInput(session, "flt_type", selected = types_list)
    updateSelectizeInput(session, "flt_diag", selected = diagnostics_list)
    updateSelectizeInput(session, "flt_gender", selected = gender_list)
  })

  # -----------------------------------------------------------------------
  # Donnees filtrees (reactive partagee par toute l'app)
  # -----------------------------------------------------------------------
  filtered <- reactive({
    req(input$flt_dates, input$flt_region, input$flt_type, input$flt_gender)
    d <- df %>%
      filter(
        consultation_date >= input$flt_dates[1],
        consultation_date <= input$flt_dates[2],
        region %in% input$flt_region,
        consultation_type %in% input$flt_type,
        gender %in% input$flt_gender,
        diagnosis %in% input$flt_diag | diagnosis == "Non renseigné"
      )
    d
  })

  output$flt_summary <- renderText({
    d <- filtered()
    paste0(fmt_int(nrow(d)), " consultations correspondent aux filtres actifs.")
  })

  # -----------------------------------------------------------------------
  # KPI - vue d'ensemble
  # -----------------------------------------------------------------------
  output$kpi_row <- renderUI({
    d <- filtered()
    n_total     <- nrow(d)
    cout_total  <- sum(d$treatment_cost)
    cout_moyen  <- if (n_total > 0) mean(d$treatment_cost) else 0
    taux_stock  <- if (n_total > 0) 100 * mean(d$is_stockout) else 0
    taux_assur  <- if (n_total > 0) 100 * mean(d$is_insured) else 0
    age_moyen   <- if (n_total > 0) mean(d$patient_age) else 0

    layout_columns(
      col_widths = c(2, 2, 2, 2, 2, 2),
      kpi_box("Consultations", fmt_int(n_total), "Total periode filtree", "clipboard2-pulse", "primary"),
      kpi_box("Cout total", fmt_money_compact(cout_total), "Cumule sur la periode", "cash-coin", "info"),
      kpi_box("Cout moyen", fmt_money(cout_moyen), "Par consultation", "graph-up-arrow", "secondary"),
      kpi_box("Age moyen", paste(round(age_moyen, 1), "ans"), "Des patients", "people-fill", "success"),
      kpi_box("Assurance", fmt_pct(taux_assur), "Patients assures", "shield-check", "success"),
      kpi_box("Rupture stock", fmt_pct(taux_stock), "Consultations concernees", "exclamation-triangle-fill", "danger")
    )
  })

  # -----------------------------------------------------------------------
  # Vue d'ensemble
  # -----------------------------------------------------------------------
  output$plot_trend <- renderPlotly({
    d <- filtered() %>% count(month_num, month)
    p <- ggplot(d, aes(x = month_num, y = n,
                       text = paste0(month, " : ", fmt_int(n), " consultations"))) +
      geom_area(fill = pal$blue, alpha = 0.12) +
      geom_line(colour = pal$blue, linewidth = 1) +
      geom_point(colour = pal$blue, size = 1.6) +
      scale_x_continuous(breaks = 1:12, labels = function(x) substr(month.abb, 1, 3)[x]) +
      scale_y_continuous(labels = comma, limits = c(0, NA)) +
      labs(x = NULL, y = "Consultations") +
      theme_sante()
    style_plotly(p)
  })

  output$plot_type <- renderPlotly({
    d <- filtered() %>% count(consultation_type, sort = TRUE) %>% mutate(pct = n / sum(n))
    p <- ggplot(d, aes(x = reorder(consultation_type, n), y = n,
                       text = paste0(consultation_type, " : ", fmt_int(n), " (", percent(pct, accuracy = 0.1), ")"))) +
      geom_col(fill = pal$teal, width = 0.65) +
      coord_flip() +
      scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.12))) +
      labs(x = NULL, y = "Consultations") +
      theme_sante()
    style_plotly(p)
  })

  output$plot_region_overview <- renderPlotly({
    d <- filtered() %>% count(region, sort = TRUE)
    p <- ggplot(d, aes(x = reorder(region, n), y = n, text = paste0(region, " : ", fmt_int(n)))) +
      geom_col(fill = pal$blue, width = 0.7) +
      coord_flip() +
      scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.12))) +
      labs(x = NULL, y = "Consultations") +
      theme_sante()
    style_plotly(p)
  })

  output$plot_diag_overview <- renderPlotly({
    d <- filtered() %>% filter(diagnosis != "Non renseigné") %>% count(diagnosis, sort = TRUE) %>% head(8)
    p <- ggplot(d, aes(x = reorder(diagnosis, n), y = n, text = paste0(diagnosis, " : ", fmt_int(n)))) +
      geom_col(fill = pal$teal, width = 0.7) +
      coord_flip() +
      scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.12))) +
      labs(x = NULL, y = "Cas") +
      theme_sante()
    style_plotly(p)
  })

  # -----------------------------------------------------------------------
  # Regions & centres
  # -----------------------------------------------------------------------
  output$plot_region <- renderPlotly({
    d <- filtered() %>% count(region, sort = TRUE)
    p <- ggplot(d, aes(x = reorder(region, n), y = n, text = paste0(region, " : ", fmt_int(n)))) +
      geom_col(fill = pal$blue, width = 0.7) +
      coord_flip() +
      scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.12))) +
      labs(x = NULL, y = "Consultations") +
      theme_sante()
    style_plotly(p)
  })

  output$plot_stockout_region <- renderPlotly({
    d <- filtered() %>% group_by(region) %>% summarise(taux = 100 * mean(is_stockout), .groups = "drop")
    p <- ggplot(d, aes(x = reorder(region, taux), y = taux, fill = taux,
                       text = paste0(region, " : ", round(taux, 1), " %"))) +
      geom_col(width = 0.7, show.legend = FALSE) +
      coord_flip() +
      scale_fill_gradient(low = "#9ec5f4", high = pal$red) +
      scale_y_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, 0.12))) +
      labs(x = NULL, y = "Taux de rupture") +
      theme_sante()
    style_plotly(p)
  })

  output$table_facility <- renderDT({
    d <- filtered() %>%
      group_by(facility_name, region) %>%
      summarise(
        Consultations = n(),
        `% urgences`  = round(100 * mean(is_emergency), 1),
        `% rupture`   = round(100 * mean(is_stockout), 1),
        `Cout moyen`  = round(mean(treatment_cost), 2),
        .groups = "drop"
      ) %>%
      arrange(desc(Consultations)) %>%
      head(15) %>%
      rename(`Centre de sante` = facility_name, `Region` = region)
    datatable(d, rownames = FALSE, options = list(dom = "tp", pageLength = 15,
              language = list(paginate = list(previous = "Precedent", `next` = "Suivant"))),
              class = "stripe hover")
  })

  # -----------------------------------------------------------------------
  # Diagnostics & couts
  # -----------------------------------------------------------------------
  output$plot_cost_diag <- renderPlotly({
    d <- filtered() %>% filter(diagnosis != "Non renseigné") %>%
      group_by(diagnosis) %>% summarise(cout = mean(treatment_cost), .groups = "drop")
    p <- ggplot(d, aes(x = reorder(diagnosis, cout), y = cout, text = paste0(diagnosis, " : ", round(cout, 2), " $"))) +
      geom_col(fill = pal$navy, width = 0.7) +
      coord_flip() +
      scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.12))) +
      labs(x = NULL, y = "Cout moyen ($)") +
      theme_sante()
    style_plotly(p)
  })

  output$plot_cost_box <- renderPlotly({
    d <- filtered()
    p <- ggplot(d, aes(x = reorder(consultation_type, treatment_cost, FUN = median), y = treatment_cost)) +
      geom_boxplot(fill = pal$blue, alpha = 0.65, colour = pal$navy, outlier.size = 0.6, width = 0.55) +
      coord_flip() +
      scale_y_continuous(labels = comma) +
      labs(x = NULL, y = "Cout du traitement ($)") +
      theme_sante()
    style_plotly(p, height = NULL) %>% layout(hovermode = "closest")
  })

  output$plot_stockout_diag <- renderPlotly({
    d <- filtered() %>% filter(diagnosis != "Non renseigné") %>%
      group_by(diagnosis) %>% summarise(taux = 100 * mean(is_stockout), .groups = "drop")
    p <- ggplot(d, aes(x = reorder(diagnosis, taux), y = taux, fill = taux,
                       text = paste0(diagnosis, " : ", round(taux, 1), " %"))) +
      geom_col(width = 0.65, show.legend = FALSE) +
      coord_flip() +
      scale_fill_gradient(low = "#9ec5f4", high = pal$red) +
      scale_y_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, 0.12))) +
      labs(x = NULL, y = "Taux de rupture") +
      theme_sante()
    style_plotly(p)
  })

  output$plot_cost_insurance <- renderPlotly({
    d <- filtered() %>% group_by(insurance_status) %>% summarise(cout = mean(treatment_cost), .groups = "drop")
    p <- ggplot(d, aes(x = reorder(insurance_status, cout), y = cout, text = paste0(insurance_status, " : ", round(cout, 2), " $"))) +
      geom_col(fill = pal$teal, width = 0.55) +
      coord_flip() +
      scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.12))) +
      labs(x = NULL, y = "Cout moyen ($)") +
      theme_sante()
    style_plotly(p)
  })

  # -----------------------------------------------------------------------
  # Demographie
  # -----------------------------------------------------------------------
  output$plot_pyramid <- renderPlotly({
    d <- filtered() %>%
      filter(gender %in% c("Homme", "Femme")) %>%
      count(age_group, gender) %>%
      mutate(n_signed = if_else(gender == "Homme", -n, n),
             lbl = paste0(gender, ", ", age_group, " : ", fmt_int(n)))
    p <- ggplot(d, aes(x = age_group, y = n_signed, fill = gender, text = lbl)) +
      geom_col(width = 0.7) +
      geom_hline(yintercept = 0, colour = "#c3c2b7", linewidth = 0.4) +
      coord_flip() +
      scale_y_continuous(labels = function(x) comma(abs(x))) +
      scale_fill_manual(values = c("Homme" = pal$blue, "Femme" = pal$aqua), name = NULL) +
      labs(x = NULL, y = "Consultations") +
      theme_sante()
    style_plotly(p) %>% layout(legend = list(title = list(text = "")))
  })

  output$plot_insurance <- renderPlotly({
    d <- filtered() %>% count(insurance_status) %>% mutate(pct = n / sum(n))
    p <- ggplot(d, aes(x = reorder(insurance_status, n), y = n,
                       text = paste0(insurance_status, " : ", fmt_int(n), " (", percent(pct, accuracy = 0.1), ")"))) +
      geom_col(fill = pal$teal, width = 0.55) +
      coord_flip() +
      scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.15))) +
      labs(x = NULL, y = "Consultations") +
      theme_sante()
    style_plotly(p)
  })

  output$table_age_diag <- renderDT({
    d <- filtered() %>%
      filter(diagnosis != "Non renseigné") %>%
      count(age_group, diagnosis) %>%
      group_by(age_group) %>%
      slice_max(n, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      rename(`Tranche d'age` = age_group, `Diagnostic dominant` = diagnosis, `Nombre de cas` = n)
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 10), class = "stripe hover")
  })

  # -----------------------------------------------------------------------
  # Donnees
  # -----------------------------------------------------------------------
  output$table_raw <- renderDT({
    d <- filtered() %>%
      select(patient_id, consultation_date, region, district, facility_name,
             patient_age, gender, diagnosis, treatment_cost, medication_available,
             consultation_type, insurance_status) %>%
      rename(
        `ID patient` = patient_id, Date = consultation_date, Region = region,
        District = district, `Centre de sante` = facility_name, Age = patient_age,
        Genre = gender, Diagnostic = diagnosis, `Cout ($)` = treatment_cost,
        Medicament = medication_available, `Type` = consultation_type, Assurance = insurance_status
      )
    datatable(d, rownames = FALSE, filter = "top",
              extensions = "Buttons",
              options = list(
                dom = "Bfrtip", buttons = c("csv", "excel"),
                pageLength = 15, scrollX = TRUE,
                language = list(paginate = list(previous = "Precedent", `next` = "Suivant"))
              ), class = "stripe hover")
  })
}
