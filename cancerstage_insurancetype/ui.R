# ui.R
# Layout of the app: one page per question, built with bslib (Bootstrap 5).

ui <- page_navbar(
  title = "Cancer Stage & Health Insurance",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  fillable = FALSE,

  # ---- 1. Overview ----
  nav_panel(
    "Overview",
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box("Cancer cases, 2007-2016", fmt_n(sum(counts$cases)),
                p("NCDB, all cancer sites")),
      value_box("Late stage (III-IV), uninsured", pct(late_of("Uninsured")),
                p("vs.", pct(late_of("Private")), "with private insurance"),
                theme = "danger"),
      value_box("Odds of late stage, uninsured", sprintf("%.1f x", or_of("Uninsured")),
                p("compared with private insurance"), theme = "warning"),
      value_box("Uninsured share of patients",
                paste(pct(mix_of("Uninsured", 2013)), "→", pct(mix_of("Uninsured", 2016))),
                p("2013 to 2016, after the ACA"), theme = "success")
    ),
    layout_columns(
      col_widths = c(5, 7),
      card(
        card_header("Key findings"),
        tags$ul(
          tags$li(strong("Uninsured and Medicaid patients are diagnosed later."),
                  paste0(" Among cases with a known stage, ", pct(late_of("Uninsured")),
                         " of uninsured and ", pct(late_of("Medicaid")),
                         " of Medicaid patients were diagnosed at stage III-IV, compared with ",
                         pct(late_of("Private")), " of privately insured patients.")),
          tags$li(strong("The gap is large and persistent."),
                  paste0(" Adjusted for year, the odds of a late-stage diagnosis were ",
                         sprintf("%.2f", or_of("Uninsured")), " times higher for uninsured and ",
                         sprintf("%.2f", or_of("Medicaid")), " times higher for Medicaid patients.")),
          tags$li(strong("The ACA changed who was insured."),
                  paste0(" From 2013 to 2016 the uninsured share of cancer patients fell from ",
                         pct(mix_of("Uninsured", 2013)), " to ", pct(mix_of("Uninsured", 2016)),
                         " and the Medicaid share rose from ", pct(mix_of("Medicaid", 2013)),
                         " to ", pct(mix_of("Medicaid", 2016)), ".")),
          tags$li(strong("Stage at diagnosis improved only slightly after 2014."),
                  " Medicaid patients improved the most, but the gap with private insurance remained.")
        ),
        p(class = "text-muted small",
          "Use the tabs above to explore each question. Methods and data are described under 'Data & methods'.")
      ),
      card(
        card_header("Percent diagnosed at stage III-IV, by year"),
        legend_chips(insurance_colors),
        plotlyOutput("overview_plot", height = "360px")
      )
    )
  ),

  # ---- 2. Stage at diagnosis ----
  nav_panel(
    "Stage by insurance",
    layout_sidebar(
      sidebar = sidebar(
        selectInput("dist_year", "Year of diagnosis",
                    choices = c("All years (2007-2016)" = "all", years), selected = "all"),
        checkboxInput("dist_known", "Only cases with a known stage (0-IV)", value = TRUE),
        p(class = "small text-muted",
          "Each bar adds up to 100%. Red shades are late stage, blue shades early stage.")
      ),
      card(
        card_header("Stage at diagnosis by type of health insurance"),
        legend_chips(stage_colors),
        plotlyOutput("dist_plot", height = "460px"),
        p(class = "small text-muted",
          sprintf("Chi-square test of insurance type and stage (0-IV), all years: chi-square(%d) = %s, p %s, Cramér's V = %.2f.",
                  chi$df, fmt_n(chi$statistic), fmt_p(chi$p_value), chi$cramers_v))
      )
    )
  ),

  # ---- 3. Trends ----
  nav_panel(
    "Trends 2007-2016",
    layout_sidebar(
      sidebar = sidebar(
        selectInput("trend_measure", "Show", choices = stage_choices, selected = "late"),
        checkboxGroupInput("trend_ins", "Insurance types",
                           choices = insurance_levels, selected = insurance_levels),
        p(class = "small text-muted",
          "Percentages are out of cases with a known stage (0-IV), except for the occult, not applicable and unknown categories, which are out of all cases.")
      ),
      card(
        card_header(textOutput("trend_title", inline = TRUE)),
        legend_chips(insurance_colors),
        plotlyOutput("trend_plot", height = "460px"),
        p(class = "small text-muted",
          "The dashed line marks January 2014, when the ACA's Medicaid expansion and insurance marketplaces began.")
      )
    )
  ),

  # ---- 4. Affordable Care Act ----
  nav_panel(
    "Before vs. after the ACA",
    layout_sidebar(
      sidebar = sidebar(
        radioButtons("aca_measure", "Compare",
                     choices = c("Late stage (III-IV)" = "late", "Early stage (0-I)" = "early")),
        p(class = "small text-muted",
          "2011-2013 (open circles) is compared with 2014-2016 (filled circles).")
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("Stage at diagnosis before and after 2014"),
             plotlyOutput("aca_plot", height = "380px")),
        card(card_header("Share of all cancer patients by insurance type"),
             legend_chips(insurance_colors[c("Medicaid", "Other government", "Uninsured", "Unknown")]),
             plotlyOutput("mix_plot", height = "380px"),
             p(class = "small text-muted",
               paste0("Private insurance and Medicare are not shown; together they cover ",
                      pct(min(big_two)), " to ", pct(max(big_two)), " of patients each year.")))
      ),
      card(
        card_header("Change in late-stage diagnoses (two-proportion test) and change relative to private insurance"),
        DTOutput("aca_table"),
        p(class = "small text-muted",
          "'Relative to private' is the ratio of odds ratios from a logistic regression with an insurance x period interaction: below 1 means the odds of a late-stage diagnosis fell more than for privately insured patients. With millions of cases, tiny changes are statistically significant, so focus on the size of the change.")
      )
    )
  ),

  # ---- 5. Odds ratios ----
  nav_panel(
    "Odds of late diagnosis",
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("Odds of a stage III-IV diagnosis compared with private insurance"),
           plotlyOutput("or_plot", height = "380px")),
      card(card_header("How to read this"),
           p("Logistic regression on the grouped counts: stage III-IV versus stage 0-II, by insurance type, adjusted for year of diagnosis (2007-2016)."),
           p("An odds ratio of 2 means the odds of a late-stage diagnosis are twice those of privately insured patients. Medicare mostly covers people aged 65 and older, and age could not be adjusted for in these aggregated data."),
           DTOutput("or_table"))
    )
  ),

  # ---- 6. Data & methods ----
  nav_panel(
    "Data & methods",
    layout_columns(
      col_widths = c(5, 7),
      card(
        card_header("About the data"),
        p("Source: National Cancer Database (NCDB) Hospital Comparison Benchmark report, all cancer sites combined, by year of diagnosis, primary payer at diagnosis and stage at diagnosis (2007-2016). The data are aggregated counts, not patient records."),
        tags$ul(
          tags$li("Known stage = stage 0, I, II, III or IV."),
          tags$li("Early stage = 0-I; late stage = III-IV."),
          tags$li("Before/after the ACA = 2011-2013 vs. 2014-2016.")
        ),
        p("Limitations: no adjustment for age or cancer type; NCDB covers hospitals accredited by the Commission on Cancer (about 70% of new US cancer cases), not a random sample."),
        downloadButton("download_data", "Download the data (CSV)")
      ),
      card(card_header("Case counts"), DTOutput("data_table"))
    )
  ),

  nav_spacer(),
  nav_item(tags$a("Code on GitHub", target = "_blank",
                  href = "https://github.com/Ashutosh-Singhal/InsuranceType_and_CancerDiagnosis"))
)
