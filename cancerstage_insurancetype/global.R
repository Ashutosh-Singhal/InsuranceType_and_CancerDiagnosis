# global.R
# Loads packages and data, and computes everything the app shows that does not
# depend on user input. Runs once when the app starts.

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)
library(DT)

source("helpers.R")

# ---- Data ----
counts <- read_stage_counts("data/ncdb_stage_by_insurance.csv")
years  <- sort(unique(counts$year))

by_year  <- stage_summary(counts, year, insurance)
by_ins   <- stage_summary(counts, insurance)
mix      <- payer_mix(counts)
big_two  <- mix %>%
  filter(insurance %in% c("Private", "Medicare")) %>%
  group_by(year) %>%
  summarise(pct = sum(pct_of_cases)) %>%
  pull(pct)

# ---- Statistics (same functions as the analysis report) ----
chi      <- stage_chisq(counts)
or_tab   <- odds_ratio_table(fit_late_model(counts))
aca_tab  <- aca_change_table(counts)
did_tab  <- odds_ratio_table(fit_aca_model(counts), pattern = ":period")
did_tab$term <- sub(":period.*", "", did_tab$term)

# Small helpers for the text on the Overview page
pct     <- function(x) paste0(sprintf("%.1f", x), "%")
late_of <- function(ins) by_ins$pct_late[by_ins$insurance == ins]
or_of   <- function(ins) or_tab$odds_ratio[or_tab$term == ins]
mix_of  <- function(ins, yr) mix$pct_of_cases[mix$insurance == ins & mix$year == yr]

# Choices for the Trends page (used by ui.R and server.R)
stage_choices <- c("Late stage (III-IV)" = "late",
                   "Early stage (0-I)"   = "early",
                   setNames(names(stage_labels), stage_labels))

# Coloured labels shown above a chart instead of a plotly legend
# (a plotly legend can cover the lines on narrow screens)
legend_chips <- function(colors) {
  div(class = "d-flex flex-wrap small mb-2", style = "gap: 0.5rem 1rem;",
      lapply(names(colors), function(nm) {
        span(span(style = paste0("display:inline-block; width:12px; height:12px; ",
                                 "border-radius:2px; margin-right:4px; background:",
                                 colors[[nm]], ";")),
             nm)
      }))
}
no_legend <- function(p) layout(p, showlegend = FALSE)

# One plot style for the whole app
theme_app <- theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(),
        legend.position = "bottom")

aca_line <- geom_vline(xintercept = 2013.5, linetype = "dashed", colour = "grey50")
