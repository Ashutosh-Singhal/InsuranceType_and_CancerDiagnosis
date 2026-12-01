# Health Insurance and Stage at Cancer Diagnosis

Does the type of health insurance a patient has affect how early their cancer is found, and did the Affordable Care Act (ACA) change that? This project analyzes **9.9 million cancer cases** from the National Cancer Database (NCDB), 2007-2016.

**[Explore the interactive Shiny app](https://ashutosh-singhal.shinyapps.io/cancerstage_insurancetype/)** · **[Read the full analysis report](analysis/insurance_stage_report.md)**

![Percent of cases diagnosed at stage III-IV by insurance type, 2007-2016](analysis/insurance_stage_report_files/figure-gfm/fig-trend-1.png)

## Key findings

| | Uninsured | Medicaid | Medicare | Private |
|:--|--:|--:|--:|--:|
| Diagnosed at late stage (III-IV)* | 46.5% | 42.0% | 33.9% | 25.7% |
| Odds of late stage vs. private (95% CI)** | 2.52 (2.50-2.54) | 2.09 (2.08-2.10) | 1.48 (1.48-1.49) | 1 (reference) |

\* Among cases with a known stage (0-IV), 2007-2016 combined. \** Logistic regression adjusted for year of diagnosis.

1. **Uninsured and Medicaid patients are diagnosed later.** Nearly half of uninsured patients were diagnosed at stage III-IV, compared with about a quarter of privately insured patients. The gap appears in every year from 2007 to 2016.
2. **The ACA changed who was insured.** The uninsured share of cancer patients fell from 3.0% in 2013 to 1.9% in 2016, while the Medicaid share rose from 5.4% to 6.2%.
3. **Stage at diagnosis improved only slightly after 2014.** Comparing 2011-2013 with 2014-2016, late-stage diagnoses fell 1.6 percentage points among Medicaid patients and did not change among uninsured patients. Every group improved relative to private insurance, Medicaid most of all, but the gap remained large.

Because the data are aggregated and cover only three years after 2014, these results describe associations, not the causal effect of the ACA. See [Limitations](#limitations).

## Questions

* **Q1.** Does health insurance status or type affect early diagnosis of cancer?
* **Q2.** How did stage at diagnosis change after the ACA's coverage expansion in 2014?

## Motivation

Stage at diagnosis is one of the strongest predictors of cancer survival. For example, the five-year survival rate for lung cancer is about 56% when it is found early but about 5% when it is found late. People without insurance, or with limited coverage, often have less access to primary care and screening, so their cancers may be found later. Insurance is one of the social factors that policy can change, which makes it worth measuring.

## Data

The [NCDB](https://www.facs.org/quality-programs/cancer-programs/national-cancer-database/) Hospital Comparison Benchmark report: counts of cancer cases (all sites combined) by year of diagnosis (2007-2016), primary payer at diagnosis, and stage at diagnosis. NCDB collects data from hospitals accredited by the Commission on Cancer, which see about 70% of new cancer cases in the United States.

* `cancerstage_insurancetype/data/ncdb_stage_by_insurance.csv` holds the tidy counts (one row per year x insurance type x stage) used by the report and the app.
* The raw Excel export is not stored in this repository. `R/prepare_data.R` shows how the tidy file was built from it.

## Methods

* **Known stage** = stage 0, I, II, III or IV (7.9% of cases were occult, not applicable or of unknown stage). **Early stage** = 0-I; **late stage** = III-IV.
* **Chi-square test** of independence between insurance type and stage, with Cramér's V for effect size.
* **Logistic regression** on the grouped counts (late stage vs. stage 0-II) with insurance type and year of diagnosis, reported as odds ratios with 95% confidence intervals.
* **Before vs. after the ACA:** 2011-2013 vs. 2014-2016 (Medicaid expansion and the insurance marketplaces began on January 1, 2014). Two-proportion tests for each insurance type, and a logistic regression with an insurance x period interaction to compare each group's change with the change for private insurance.
* With millions of cases, even tiny differences are statistically significant, so the report focuses on the size of the differences.

## Repository structure

```
├── R/
│   └── prepare_data.R                 # raw NCDB export -> tidy CSV
├── analysis/
│   ├── insurance_stage_report.Rmd     # full analysis (R Markdown)
│   ├── insurance_stage_report.md      # rendered report, readable on GitHub
│   └── insurance_stage_report_files/  # report figures
└── cancerstage_insurancetype/         # Shiny app
    ├── global.R                       # loads data, runs the statistics
    ├── ui.R                           # page layout
    ├── server.R                       # plots and tables
    ├── helpers.R                      # shared definitions and statistics
    └── data/ncdb_stage_by_insurance.csv
```

`helpers.R` is used by both the report and the app, so they always show the same numbers.

## How to reproduce

Requires R (4.1 or later) and the packages `dplyr`, `tidyr`, `ggplot2`, `knitr`, `rmarkdown`, `shiny`, `bslib`, `plotly` and `DT`.

```r
# Render the analysis report
rmarkdown::render("analysis/insurance_stage_report.Rmd")

# Run the Shiny app locally
shiny::runApp("cancerstage_insurancetype")
```

## Limitations

* The data are aggregated across all cancer types and ages, so differences in age and cancer type between insurance groups cannot be adjusted for. This matters most for Medicare, which mainly covers people aged 65 and older.
* After 2014, many patients who would have been uninsured were covered by Medicaid, so each insurance group's membership changed over time. Comparing a group with itself before and after 2014 mixes the effect of coverage with that change in membership.
* Only three years of post-expansion data are available.
* A causal estimate would need patient-level data, state Medicaid-expansion status and age, as in Jemal et al. (2017).

## References

1. Han X, Zhu S, Tian Y, Kohler BA, Jemal A, Ward E. Insurance status and cancer stage at diagnosis prior to the Affordable Care Act in the United States. *Journal of Registry Management*. 2014;41(3):143-151.
2. Jemal A, Lin CC, Davidoff AJ, Han X. Changes in insurance coverage and stage at diagnosis among nonelderly patients with cancer after the Affordable Care Act. *Journal of Clinical Oncology*. 2017;35(35):3906-3915.

## Author

Ashutosh Singhal
