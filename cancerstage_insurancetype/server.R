# server.R
# Builds the plots and tables. Data and statistics come from global.R.

server <- function(input, output, session) {

  # ---- Overview ----
  output$overview_plot <- renderPlotly({
    p <- ggplot(by_year, aes(x = year, y = pct_late, colour = insurance,
                             text = paste0(insurance, ", ", year, ": ", pct(pct_late)))) +
      aca_line +
      geom_line(aes(group = insurance), linewidth = 1) +
      geom_point(size = 2) +
      scale_colour_manual(values = insurance_colors) +
      scale_x_continuous(breaks = years) +
      labs(x = NULL, y = "% stage III-IV", colour = NULL) +
      theme_app
    ggplotly(p, tooltip = "text") %>% no_legend()
  })

  # ---- Stage at diagnosis by insurance ----
  output$dist_plot <- renderPlotly({
    d <- counts
    if (input$dist_year != "all") d <- filter(d, year == as.numeric(input$dist_year))
    if (input$dist_known) d <- filter(d, stage %in% staged_codes)

    d <- d %>%
      group_by(insurance, stage_label) %>%
      summarise(cases = sum(cases), .groups = "drop") %>%
      group_by(insurance) %>%
      mutate(pct = 100 * cases / sum(cases)) %>%
      ungroup()

    p <- ggplot(d, aes(x = pct, y = insurance, fill = stage_label,
                       text = paste0(insurance, "<br>", stage_label, ": ", pct(pct),
                                     " (", fmt_n(cases), " cases)"))) +
      geom_col(width = 0.7, position = position_stack(reverse = TRUE)) +
      scale_y_discrete(limits = rev(insurance_levels)) +
      scale_fill_manual(values = stage_colors) +
      labs(x = "Percent of cases", y = NULL, fill = NULL) +
      theme_app
    ggplotly(p, tooltip = "text") %>% no_legend()
  })

  # ---- Trends ----
  trend_data <- reactive({
    req(input$trend_ins)
    m <- input$trend_measure
    if (m %in% c("late", "early")) {
      d <- by_year %>% mutate(value = if (m == "late") pct_late else pct_early)
    } else {
      # A single stage: percent of known-stage cases for stages 0-IV,
      # percent of all cases for the other categories
      d <- counts %>%
        group_by(year, insurance) %>%
        summarise(value = 100 * sum(cases[stage == m]) /
                    if (m %in% staged_codes) sum(cases[stage %in% staged_codes]) else sum(cases),
                  .groups = "drop")
    }
    filter(d, insurance %in% input$trend_ins)
  })

  output$trend_title <- renderText({
    label <- names(stage_choices)[stage_choices == input$trend_measure]
    paste("Percent of cases diagnosed at", label, "by insurance type")
  })

  output$trend_plot <- renderPlotly({
    d <- trend_data()
    p <- ggplot(d, aes(x = year, y = value, colour = insurance,
                       text = paste0(insurance, ", ", year, ": ", pct(value)))) +
      aca_line +
      geom_line(aes(group = insurance), linewidth = 1) +
      geom_point(size = 2) +
      scale_colour_manual(values = insurance_colors) +
      scale_x_continuous(breaks = years) +
      labs(x = "Year of diagnosis", y = "Percent", colour = NULL) +
      theme_app
    ggplotly(p, tooltip = "text") %>% no_legend()
  })

  # ---- Before vs. after the ACA ----
  output$aca_plot <- renderPlotly({
    late <- input$aca_measure == "late"
    d <- aca_tab %>%
      mutate(before = if (late) pct_late_before else pct_early_before,
             after  = if (late) pct_late_after  else pct_early_after)
    p <- ggplot(d, aes(y = insurance)) +
      geom_segment(aes(x = before, xend = after, yend = insurance), colour = "grey60") +
      geom_point(aes(x = before, colour = insurance,
                     text = paste0(insurance, ", 2011-2013: ", pct(before))),
                 shape = 21, fill = "white", size = 3, stroke = 1.2) +
      geom_point(aes(x = after, colour = insurance,
                     text = paste0(insurance, ", 2014-2016: ", pct(after))), size = 3) +
      scale_colour_manual(values = insurance_colors, guide = "none") +
      scale_y_discrete(limits = rev(insurance_levels)) +
      labs(x = if (late) "% diagnosed at stage III-IV" else "% diagnosed at stage 0-I", y = NULL) +
      theme_app
    ggplotly(p, tooltip = "text") %>% layout(showlegend = FALSE)
  })

  output$mix_plot <- renderPlotly({
    d <- filter(mix, insurance %in% c("Medicaid", "Uninsured", "Other government", "Unknown"))
    p <- ggplot(d, aes(x = year, y = pct_of_cases, colour = insurance,
                       text = paste0(insurance, ", ", year, ": ", pct(pct_of_cases)))) +
      aca_line +
      geom_line(aes(group = insurance), linewidth = 1) +
      geom_point(size = 2) +
      scale_colour_manual(values = insurance_colors) +
      scale_x_continuous(breaks = years) +
      labs(x = NULL, y = "% of all cancer patients", colour = NULL) +
      theme_app
    ggplotly(p, tooltip = "text") %>% no_legend()
  })

  output$aca_table <- renderDT({
    d <- data.frame(
      Insurance             = aca_tab$insurance,
      `% late 2011-13`      = pct(aca_tab$pct_late_before),
      `% late 2014-16`      = pct(aca_tab$pct_late_after),
      `Change (points)`     = fmt_change(aca_tab$change_late),
      p                     = fmt_p(aca_tab$p_value),
      `Relative to private` = c("(reference)",
                                sprintf("%.2f (%.2f-%.2f)", did_tab$odds_ratio,
                                        did_tab$lower, did_tab$upper)),
      check.names = FALSE)
    datatable(d, rownames = FALSE, options = list(dom = "t", ordering = FALSE))
  })

  # ---- Odds ratios ----
  output$or_plot <- renderPlotly({
    p <- ggplot(or_tab, aes(x = odds_ratio, y = reorder(term, odds_ratio), colour = term,
                            text = sprintf("%s: OR %.2f (95%% CI %.2f-%.2f)",
                                           term, odds_ratio, lower, upper))) +
      geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
      geom_errorbar(aes(xmin = lower, xmax = upper), width = 0.2) +
      geom_point(size = 4) +
      scale_colour_manual(values = insurance_colors, guide = "none") +
      scale_x_continuous(limits = c(0.9, NA)) +
      labs(x = "Odds ratio (1 = same as private insurance)", y = NULL) +
      theme_app
    ggplotly(p, tooltip = "text") %>% layout(showlegend = FALSE)
  })

  output$or_table <- renderDT({
    d <- data.frame(Insurance = or_tab$term,
                    `Odds ratio` = sprintf("%.2f", or_tab$odds_ratio),
                    `95% CI` = sprintf("%.2f-%.2f", or_tab$lower, or_tab$upper),
                    p = fmt_p(or_tab$p_value),
                    check.names = FALSE)
    datatable(d, rownames = FALSE, options = list(dom = "t", ordering = FALSE))
  })

  # ---- Data ----
  output$data_table <- renderDT({
    d <- counts %>%
      select(year, insurance, stage_label, cases) %>%
      arrange(year, insurance, stage_label) %>%
      pivot_wider(names_from = stage_label, values_from = cases)
    datatable(d, rownames = FALSE, filter = "top",
              options = list(pageLength = 12, scrollX = TRUE))
  })

  output$download_data <- downloadHandler(
    filename = "ncdb_stage_by_insurance.csv",
    content = function(file) file.copy("data/ncdb_stage_by_insurance.csv", file)
  )
}
