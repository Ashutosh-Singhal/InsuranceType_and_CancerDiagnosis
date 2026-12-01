# prepare_data.R
# Turns the raw NCDB benchmark report (HCBM_Report.xlsx) into one tidy file of
# case counts: one row per year x insurance type x stage.
#
# The raw Excel file is not stored on GitHub. To rebuild the tidy file, put
# HCBM_Report.xlsx in cancerstage_insurancetype/data/ and run this script from
# the project folder:  source("R/prepare_data.R")

library(readxl)
library(dplyr)
library(tidyr)

raw_file  <- "cancerstage_insurancetype/data/HCBM_Report.xlsx"
tidy_file <- "cancerstage_insurancetype/data/ncdb_stage_by_insurance.csv"

raw <- read_excel(raw_file)

# Short, consistent column names (S0 = stage 0, NAPP = stage not applicable)
names(raw) <- c("year", "insurance", "S0", "SI", "SII", "SIII", "SIV",
                "OC", "NAPP", "UNK", "count", "pct")

# The report alternates rows: a row of counts, then a row of proportions with
# an empty insurance cell. Keep only the count rows.
counts_wide <- raw %>%
  filter(!is.na(insurance)) %>%
  # Excel cells contain non-breaking spaces: turn every kind of space into a
  # normal space, then trim the ends
  mutate(insurance = trimws(gsub("\\h+", " ", insurance, perl = TRUE)),
         insurance = recode(insurance,
                            "Private/ Managed"         = "Private",
                            "Medicare"                 = "Medicare",
                            "Medicaid"                 = "Medicaid",
                            "Other Government"         = "Other government",
                            "Not Insured"              = "Uninsured",
                            "Insurance Status Unknown" = "Unknown"),
         count = as.numeric(gsub("[^0-9]", "", count)))

# Check: every insurance label was recognised
known <- c("Private", "Medicare", "Medicaid", "Other government", "Uninsured", "Unknown")
if (!all(counts_wide$insurance %in% known)) {
  stop("Unrecognised insurance label(s): ",
       paste(setdiff(counts_wide$insurance, known), collapse = ", "))
}

# A "." in the report means no cases were reported, so it becomes 0
stage_cols <- c("S0", "SI", "SII", "SIII", "SIV", "OC", "NAPP", "UNK")
for (col in stage_cols) {
  counts_wide[[col]] <- suppressWarnings(as.numeric(counts_wide[[col]]))
  counts_wide[[col]][is.na(counts_wide[[col]])] <- 0
}

# Check: the stage counts must add up to the report's own total for every row
row_totals <- rowSums(counts_wide[, stage_cols])
if (any(row_totals != counts_wide$count)) {
  stop("Stage counts do not add up to the report total in some rows.")
}

# Long (tidy) format: one row per year x insurance x stage
counts <- counts_wide %>%
  select(year, insurance, all_of(stage_cols)) %>%
  pivot_longer(all_of(stage_cols), names_to = "stage", values_to = "cases") %>%
  arrange(year, insurance, stage)

write.csv(counts, tidy_file, row.names = FALSE)
cat("Wrote", nrow(counts), "rows to", tidy_file, "\n")
