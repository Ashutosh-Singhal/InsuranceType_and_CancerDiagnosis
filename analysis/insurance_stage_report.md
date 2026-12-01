Health Insurance and Stage at Cancer Diagnosis, 2007-2016
================
Ashutosh Singhal

- [Summary](#summary)
- [Data and definitions](#data-and-definitions)
- [Question 1: Does insurance type affect how early cancer is
  diagnosed?](#question-1-does-insurance-type-affect-how-early-cancer-is-diagnosed)
- [Question 2: How did the Affordable Care Act affect early
  diagnosis?](#question-2-how-did-the-affordable-care-act-affect-early-diagnosis)
- [Limitations](#limitations)
- [References](#references)

## Summary

This analysis uses 9,921,162 cancer cases reported to the National
Cancer Database (NCDB) between 2007 and 2016 to ask whether the type of
health insurance a patient has is linked to how early their cancer is
found.

- **Uninsured and Medicaid patients are diagnosed later.** Among cases
  with a known stage, 46.5% of uninsured patients and 42.0% of Medicaid
  patients were diagnosed at a late stage (III-IV), compared with 25.7%
  of privately insured patients. After adjusting for year of diagnosis,
  the odds of a late-stage diagnosis were 2.52 times higher for
  uninsured patients and 2.09 times higher for Medicaid patients than
  for privately insured patients.
- **The Affordable Care Act changed who was insured.** The share of
  cancer patients who were uninsured fell from 3.0% in 2013 to 1.9% in
  2016, while the Medicaid share rose from 5.4% to 6.2%.
- **Stage at diagnosis improved only slightly after 2014, and mostly for
  Medicaid patients.** Comparing 2011-2013 with 2014-2016, the
  percentage of late-stage diagnoses changed by -1.6 percentage points
  for Medicaid patients, 0.0 for uninsured patients and +0.9 for
  privately insured patients. Relative to private insurance, the odds of
  a late-stage diagnosis fell by 11% more for Medicaid patients, but the
  large gap between uninsured or Medicaid patients and privately insured
  patients remained.

## Data and definitions

- **Source:** NCDB Hospital Comparison Benchmark report, all cancer
  sites combined, by year of diagnosis (2007-2016), insurance status and
  stage at diagnosis. The data are aggregated counts, not individual
  patient records.
- **Known stage:** stages 0, I, II, III and IV. Cases that were occult,
  not applicable or of unknown stage (7.9% of all cases) are excluded
  from the stage percentages.
- **Early stage** = stage 0 or I. **Late stage** = stage III or IV.
- **Before and after the ACA:** the Medicaid expansion and the insurance
  marketplaces took effect on January 1, 2014, so 2011-2013 is compared
  with 2014-2016.

## Question 1: Does insurance type affect how early cancer is diagnosed?

<figure>
<img src="insurance_stage_report_files/figure-gfm/fig-stage-dist-1.png"
alt="Figure 1. Stage at diagnosis by insurance type, 2007-2016 combined (cases with a known stage)." />
<figcaption aria-hidden="true">Figure 1. Stage at diagnosis by insurance
type, 2007-2016 combined (cases with a known stage).</figcaption>
</figure>

Stage at diagnosis is clearly not independent of insurance type
(chi-square test, $`\chi^2`$(20) = 147,425, *p* \< .001). With 9,139,339
staged cases almost any difference is statistically significant, so the
size of the differences matters more: Cramér’s *V* = 0.06, a small
overall association, partly because the groups with the largest
differences (uninsured and Medicaid patients) make up only 7.7% of all
cases. Privately insured patients have the largest share of stage 0-I
diagnoses (49.3%), while uninsured patients have the smallest (32.4%)
and the largest share of stage IV.

| Insurance (vs. private) | % late stage | Odds ratio | 95% CI       | p       |
|:------------------------|:-------------|:-----------|:-------------|:--------|
| Medicare                | 33.9%        | 1.48       | 1.48 to 1.49 | \< .001 |
| Medicaid                | 42.0%        | 2.09       | 2.08 to 2.10 | \< .001 |
| Other government        | 30.4%        | 1.26       | 1.25 to 1.27 | \< .001 |
| Uninsured               | 46.5%        | 2.52       | 2.50 to 2.54 | \< .001 |
| Unknown                 | 34.9%        | 1.55       | 1.53 to 1.57 | \< .001 |

Table 1. Odds of a late-stage (III-IV) diagnosis compared with private
insurance (25.7% late stage), adjusted for year of diagnosis.

<figure>
<img src="insurance_stage_report_files/figure-gfm/fig-forest-1.png"
alt="Figure 2. Odds ratios for a late-stage diagnosis compared with private insurance (95% confidence intervals are narrower than the points)." />
<figcaption aria-hidden="true">Figure 2. Odds ratios for a late-stage
diagnosis compared with private insurance (95% confidence intervals are
narrower than the points).</figcaption>
</figure>

The odds ratios come from a logistic regression fitted to the grouped
counts (late stage versus stage 0-II, by insurance type and year).
Uninsured and Medicaid patients have markedly higher odds of a
late-stage diagnosis than privately insured patients. Medicare patients
also have higher odds, but most Medicare patients are 65 or older, and
age could not be adjusted for in these aggregated data.

<figure>
<img src="insurance_stage_report_files/figure-gfm/fig-trend-1.png"
alt="Figure 3. Percent of cases with a known stage that were diagnosed at stage III-IV, by year. The dashed line marks the start of the ACA coverage expansion (2014)." />
<figcaption aria-hidden="true">Figure 3. Percent of cases with a known
stage that were diagnosed at stage III-IV, by year. The dashed line
marks the start of the ACA coverage expansion (2014).</figcaption>
</figure>

The gap is persistent: in every year from 2007 to 2016, uninsured and
Medicaid patients had the highest percentage of late-stage diagnoses and
privately insured patients the lowest.

## Question 2: How did the Affordable Care Act affect early diagnosis?

<figure>
<img src="insurance_stage_report_files/figure-gfm/fig-mix-1.png"
alt="Figure 4. Share of all cancer cases that were uninsured or covered by Medicaid, by year." />
<figcaption aria-hidden="true">Figure 4. Share of all cancer cases that
were uninsured or covered by Medicaid, by year.</figcaption>
</figure>

The coverage expansion is visible in the data: after 2013 the uninsured
share of cancer patients fell sharply and the Medicaid share rose,
consistent with previously uninsured patients gaining Medicaid coverage.

| Insurance | % late, 2011-13 | % late, 2014-16 | Change (points) | p | % early, 2011-13 | % early, 2014-16 |
|:---|:---|:---|:---|:---|:---|:---|
| Private | 25.4% | 26.3% | +0.9 | \< .001 | 51.4% | 51.8% |
| Medicare | 33.8% | 34.2% | +0.4 | \< .001 | 43.9% | 44.2% |
| Medicaid | 41.9% | 40.3% | -1.6 | \< .001 | 37.1% | 40.0% |
| Other government | 30.3% | 30.8% | +0.5 | .050 | 43.5% | 43.8% |
| Uninsured | 46.1% | 46.1% | 0.0 | .903 | 33.6% | 34.1% |
| Unknown | 34.9% | 34.9% | 0.0 | .910 | 41.8% | 43.4% |

Table 2. Late-stage (III-IV) and early-stage (0-I) diagnoses before and
after the ACA coverage expansion (two-proportion test for the change in
% late stage).

<figure>
<img src="insurance_stage_report_files/figure-gfm/fig-dumbbell-1.png"
alt="Figure 5. Percent diagnosed at stage III-IV before (open circle) and after (filled circle) the 2014 coverage expansion." />
<figcaption aria-hidden="true">Figure 5. Percent diagnosed at stage
III-IV before (open circle) and after (filled circle) the 2014 coverage
expansion.</figcaption>
</figure>

| Insurance (vs. private) | Ratio of odds ratios | 95% CI       | p       |
|:------------------------|:---------------------|:-------------|:--------|
| Medicare                | 0.97                 | 0.96 to 0.98 | \< .001 |
| Medicaid                | 0.89                 | 0.88 to 0.91 | \< .001 |
| Other government        | 0.97                 | 0.95 to 1.00 | .025    |
| Uninsured               | 0.95                 | 0.93 to 0.97 | \< .001 |
| Unknown                 | 0.95                 | 0.93 to 0.98 | .001    |

Table 3. Did the odds of a late-stage diagnosis change after 2014 more
than they did for privately insured patients? (Interaction terms from a
logistic regression; a value below 1 means a larger improvement than
private insurance.)

Because the samples are so large, even changes of a fraction of a
percentage point are statistically significant, so Tables 2 and 3 should
be read for the size of the changes. The changes were small. Medicaid
patients showed the clearest improvement: late-stage diagnoses fell from
41.9% to 40.3% and early-stage diagnoses rose from 37.1% to 40.0%. For
uninsured patients the percentage of late-stage diagnoses did not change
(*p* = .903), and for privately insured patients it rose slightly. Table
3 shows that every group improved relative to private insurance (all
ratios below 1), most of all Medicaid (0.89), but the gap in Figure 5 is
still large.

This does **not** mean the ACA had no effect. The groups changed
composition: patients who would have been uninsured before 2014 were
often covered by Medicaid afterwards, so comparing each group with
itself over time mixes the effect of coverage with changes in who is in
the group. A study with individual patient records, state
Medicaid-expansion status and age (as in Jemal et al., 2017) is needed
to estimate the effect of the ACA itself.

## Limitations

- The data are aggregated across all cancer types and ages, so
  differences in cancer type and age between insurance groups
  (especially Medicare, which mostly covers people 65 and older) cannot
  be adjusted for.
- NCDB covers hospitals accredited by the Commission on Cancer, about
  70% of new cancer cases in the United States, not a random sample.
- Only three years after 2014 are available, which may be too soon to
  see changes in stage at diagnosis.

## References

1.  Han X, Zhu S, Tian Y, Kohler BA, Jemal A, Ward E. Insurance status
    and cancer stage at diagnosis prior to the Affordable Care Act in
    the United States. *Journal of Registry Management*.
    2014;41(3):143-151.
2.  Jemal A, Lin CC, Davidoff AJ, Han X. Changes in insurance coverage
    and stage at diagnosis among nonelderly patients with cancer after
    the Affordable Care Act. *Journal of Clinical Oncology*.
    2017;35(35):3906-3915.
