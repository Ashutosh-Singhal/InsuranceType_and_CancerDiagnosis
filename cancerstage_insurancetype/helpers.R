# helpers.R
# Shared definitions, data preparation and statistics.
# Used by both the Shiny app (global.R) and the analysis report, so the app and
# the report always show the same numbers.

library(dplyr)
library(tidyr)

# ---- Labels and orderings ----
insurance_levels <- c("Private", "Medicare", "Medicaid", "Other government",
                      "Uninsured", "Unknown")

stage_labels <- c(S0   = "Stage 0",
                  SI   = "Stage I",
                  SII  = "Stage II",
                  SIII = "Stage III",
                  SIV  = "Stage IV",
                  OC   = "Occult",
                  NAPP = "Not applicable",
                  UNK  = "Unknown stage")

staged_codes <- c("S0", "SI", "SII", "SIII", "SIV")   # cases with a known stage
early_codes  <- c("S0", "SI")                         # early stage (0-I)
late_codes   <- c("SIII", "SIV")                      # late stage (III-IV)

# Coverage provisions of the Affordable Care Act (Medicaid expansion and the
# insurance marketplaces) took effect on January 1, 2014.
period_levels <- c("Before (2011-2013)", "After (2014-2016)")

insurance_colors <- c("Private"          = "#1f5f99",
                      "Medicare"         = "#7a7a7a",
                      "Medicaid"         = "#2a9d8f",
                      "Other government" = "#9c7ac7",
                      "Uninsured"        = "#d1495b",
                      "Unknown"          = "#e9a03b")

stage_colors <- c("Stage 0"        = "#c6dbef",
                  "Stage I"        = "#6baed6",
                  "Stage II"       = "#2171b5",
                  "Stage III"      = "#fc9272",
                  "Stage IV"       = "#cb181d",
                  "Occult"         = "#d9d9d9",
                  "Not applicable" = "#bdbdbd",
                  "Unknown stage"  = "#969696")

# ---- Reading the data ----
read_stage_counts <- function(path) {
  # na.strings = "" so that the stage code "NAPP" is never read as missing
  d <- read.csv(path, stringsAsFactors = FALSE, na.strings = "")
  d %>%
    mutate(insurance   = factor(insurance, levels = insurance_levels),
           stage_label = factor(stage_labels[stage], levels = stage_labels))
}

add_period <- function(d) {
  d %>%
    mutate(period = case_when(year %in% 2011:2013 ~ period_levels[1],
                              year %in% 2014:2016 ~ period_levels[2]),
           period = factor(period, levels = period_levels))
}

# ---- Summaries ----
# Totals, staged cases, early and late cases for any grouping, e.g.
# stage_summary(counts, year, insurance)
stage_summary <- function(d, ...) {
  d %>%
    group_by(...) %>%
    summarise(total  = sum(cases),
              staged = sum(cases[stage %in% staged_codes]),
              early  = sum(cases[stage %in% early_codes]),
              late   = sum(cases[stage %in% late_codes]),
              .groups = "drop") %>%
    mutate(pct_early = 100 * early / staged,
           pct_late  = 100 * late / staged)
}

# Share of all cancer cases that each insurance type accounts for, by year
payer_mix <- function(d) {
  d %>%
    group_by(year, insurance) %>%
    summarise(cases = sum(cases), .groups = "drop") %>%
    group_by(year) %>%
    mutate(pct_of_cases = 100 * cases / sum(cases)) %>%
    ungroup()
}

# ---- Statistics ----
# Chi-square test of independence between insurance type and stage (0-IV)
stage_chisq <- function(d) {
  tab <- xtabs(cases ~ insurance + stage, data = filter(d, stage %in% staged_codes))
  tab <- tab[, staged_codes]
  test <- suppressWarnings(chisq.test(tab))
  n <- sum(tab)
  cramers_v <- sqrt(unname(test$statistic) / (n * (min(dim(tab)) - 1)))
  list(statistic = unname(test$statistic), df = unname(test$parameter),
       p_value = test$p.value, cramers_v = cramers_v, n = n)
}

# Logistic regression on grouped counts: odds of a late-stage (III-IV)
# diagnosis, among cases with a known stage, for each insurance type compared
# with private insurance, adjusted for year of diagnosis.
fit_late_model <- function(d) {
  s <- stage_summary(d, year, insurance) %>%
    mutate(not_late = staged - late,
           year = factor(year))
  glm(cbind(late, not_late) ~ insurance + year, family = binomial, data = s)
}

# Turn the insurance coefficients of a model into odds ratios with 95% CIs
odds_ratio_table <- function(fit, pattern = "^insurance") {
  est <- coef(fit)
  ci  <- confint.default(fit)   # Wald intervals (very large samples)
  keep <- grep(pattern, names(est))
  data.frame(term     = sub("^insurance", "", names(est)[keep]),
             odds_ratio = exp(est[keep]),
             lower    = exp(ci[keep, 1]),
             upper    = exp(ci[keep, 2]),
             p_value  = summary(fit)$coefficients[keep, 4],
             row.names = NULL)
}

# Before vs after 2014: percent early and late stage for each insurance type,
# with a two-proportion test for the change in percent late stage.
aca_change_table <- function(d) {
  s <- d %>%
    add_period() %>%
    filter(!is.na(period)) %>%
    stage_summary(insurance, period)

  before <- filter(s, period == period_levels[1])
  after  <- filter(s, period == period_levels[2])
  out <- data.frame(insurance       = before$insurance,
                    late_before     = before$late,
                    staged_before   = before$staged,
                    late_after      = after$late,
                    staged_after    = after$staged,
                    pct_late_before = before$pct_late,
                    pct_late_after  = after$pct_late,
                    pct_early_before = before$pct_early,
                    pct_early_after  = after$pct_early)
  out$change_late  <- out$pct_late_after - out$pct_late_before
  out$change_early <- out$pct_early_after - out$pct_early_before
  out$p_value <- mapply(function(l1, n1, l2, n2) prop.test(c(l1, l2), c(n1, n2))$p.value,
                        out$late_before, out$staged_before,
                        out$late_after, out$staged_after)
  out
}

# Difference-in-differences style model: did the odds of late-stage diagnosis
# change more (after 2014) for each insurance type than for private insurance?
# The insurance x period interaction terms answer this question.
fit_aca_model <- function(d) {
  s <- d %>%
    add_period() %>%
    filter(!is.na(period)) %>%
    stage_summary(insurance, period) %>%
    mutate(not_late = staged - late)
  glm(cbind(late, not_late) ~ insurance * period, family = binomial, data = s)
}

# ---- Formatting ----
fmt_p <- function(p) ifelse(p < 0.001, "< .001", sub("^0", "", sprintf("%.3f", p)))
# Signed change in percentage points, without printing "-0.0"
fmt_change <- function(x) sub("^[-+]0\\.0$", "0.0", sprintf("%+.1f", x))
fmt_n <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
