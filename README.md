# scde-career-readiness

ECON Scholars research on associations between school characteristics and career-readiness pathways across South Carolina public high schools.

**Academic-year coverage:** 2022–23 through 2025–26  
**Report-card years:** 2023–2026

## Current project status

- Constructed a four-year master dataset.
- Verified unique school-year records and complete school/year identifiers.
- Standardized matched school-characteristics records to 135-day headcount snapshots.
- Constructed academic achievement and attendance-based disability-composition measures.
- Added historical NCES geographic classifications, documenting carried-forward classifications.
- Estimated six linear regression models with year effects and standard errors clustered by school.
- Added fractional-logit models for the bounded readiness outcomes.
- Completed sensitivity checks excluding graduation cohorts smaller than 30 students.
- Confirmed variable units and compared linear regression with fractional-logit results.
- Added scripts for fractional-logit tables and figures.

Source definitions, suppression codes, and cross-year measurement issues remain subject to the review items below.

## Dataset coverage and structure

The master dataset is:

`data/processed/career_readiness_master.csv`

Each row represents one school in one academic year.

The current dataset contains:

- 1,047 school-year observations
- 277 distinct school IDs
- 49 variables
- No duplicate school-year records
- No missing school or academic-year identifiers

The panel is unbalanced: schools are not necessarily observed in every year.

| Academic year | Report-card year | School-year observations |
| --- | --- | ---: |
| 2022–23 | 2023 | 257 |
| 2023–24 | 2024 | 260 |
| 2024–25 | 2025 | 263 |
| 2025–26 | 2026 | 267 |
| Total | | 1,047 |

This replaces the earlier three-year dataset covering 2021–22 through 2023–24.

## Data construction notes

### Headcount snapshot timing

All nonmissing `headcount_day` values are 135 across the four academic years.

The earlier difference between 135-day and 180-day snapshots is no longer present in the current master dataset.

Eight school-year observations lack matched headcount characteristics.

The following fields preserve source information:

- `headcount_day`
- `headcount_source_file`

### Poverty and demographic composition

Poverty and demographic shares are stored as percentages on a 0–100 scale.

Female, Black, and Hispanic student shares were checked against:

```text
100 × subgroup count / enrollment
```

The constructed shares agree with this calculation up to numerical rounding.

A one-unit increase in these variables represents a one-percentage-point increase, such as moving from 40% to 41%.

### Academic achievement measure

`academic_achievement_points_pct` is calculated as:

```text
100 × achievement points earned / achievement points available
```

It measures the share of available academic achievement indicator points earned.

It does not measure the percentage of students proficient.

Schools labeled "Not Rated" retain missing scores.

Normalizing points does not establish comparability across accountability systems. Indicator definitions, available points, and scoring rules still require review across years.

### Disability composition proxy

`disability_share_attendance_pct` is calculated as:

```text
100 × NTotal_DI / NTotal_ALL
```

Both counts come from the chronic absenteeism reporting population.

This is a proxy for school disability composition rather than a verified disability percentage of total enrollment.

Suppressed counts are retained as missing rather than treated as zero.

### Attendance and disability source-year alignment

In the current master dataset, nonmissing `absenteeism_data_year` and `disability_data_year` values are one academic year earlier than the readiness outcome year.

| Readiness academic year | Recorded absenteeism/disability data year |
| --- | --- |
| 2022–23 | 2021–22 |
| 2023–24 | 2022–23 |
| 2024–25 | 2023–24 |
| 2025–26 | 2024–25 |

Confirm whether this reflects intended lagged measurement or source/report-year labeling before describing these controls as contemporaneous.

The current regressions use the values already merged into the master dataset.

### Geographic classification

School locale classifications use historical NCES EDGE geographic files, linked through school-directory identifiers.

The categories are:

- City
- Rural
- Suburb
- Town

City is the reference category in the regression models.

For 2022–23 through 2024–25, `locale_source_year` matches the academic year.

For 2025–26, the recorded locale source year is 2024–25:

- 264 records have `locale_carried_forward = TRUE`.
- Three records retain missing locale classifications.

The following unmatched geographic records remain:

- Palmetto Unified (`5209001`): missing locale in all four years and no matched NCES identifier in the current master.
- Arts, Innovation, And Media Middle College (Aim High) (`4901011`): missing locale in 2025–26, although an NCES identifier is present.
- Colearn Academy Sc (`4901021`): missing locale in 2025–26, although an NCES identifier is present.

Review geographic mismatches and the consequences of carrying classifications forward before final reporting.

### Variable units

| Variable group | Stored units | Meaning of a one-unit increase |
| --- | --- | --- |
| Six readiness outcomes | Percentages, 0–100 | One percentage point |
| Poverty and demographic shares | Percentages, 0–100 | One percentage point |
| Chronic absenteeism and disability proxy | Percentages, 0–100 | One percentage point |
| Academic achievement measure | Normalized index, 0–100 | One index point |
| Cohort size | Student count | One student |

Fractional-logit estimation divides the six readiness outcomes by 100.

Predictors retain their original units.

The estimates in `effects.csv` have already been converted back to percentage-point outcome units. Do not multiply them by 100 again.

### Missing data

All readiness records are retained in the master dataset.

Missing source values and unmatched records remain missing.

Current missing-value counts are:

| Variable or group | Missing school-year observations |
| --- | ---: |
| Cohort size and each readiness outcome | 14 each |
| Enrollment and constructed headcount characteristics | 8 each |
| Academic achievement measure | 71 |
| Chronic absenteeism | 19 |
| Disability composition proxy | 31 |
| Geographic locale | 6 |

These counts overlap and must not be added together to calculate the number of incomplete observations.

Regression estimation uses complete cases for the selected outcome and all included predictors.

## Regression analysis

### Outcomes

Six outcomes are estimated separately:

1. Overall readiness
2. CTE readiness
3. Work-based learning readiness
4. Assessment readiness
5. ASVAB readiness
6. Employability credential readiness

### Independent variables

Each model includes:

- `poverty_rate`
- `female_share`
- `black_share`
- `hispanic_share`
- `locale_type`
- `academic_achievement_points_pct`
- `chronic_absenteeism_pct`
- `disability_share_attendance_pct`
- `cohort_size`
- Academic-year effects

The models include year effects, not school fixed effects.

Standard errors are clustered by school to account for repeated observations of the same school.

Each school-year receives equal weight. Models are not weighted by cohort size.

Results describe adjusted school-level associations rather than causal effects or individual student relationships.

### Linear regression

`scripts/regressions/09_regressions.R` retains the original linear regression analysis, including:

- Six OLS models
- Year effects
- School-clustered standard errors
- Cohort-size sensitivity checks
- Missing-data diagnostics
- Coefficient tables and figures
- A significance heatmap
- Geographic comparisons

Script 10 also estimates OLS models on the same observations as each fractional-logit model to support comparisons.

OLS does not restrict predicted outcomes to 0–100%.

The current full-sample OLS models produce out-of-range predictions for all six outcomes.

### Fractional logit

`scripts/regressions/10_fractional_logit.R` estimates fractional-logit models using:

```r
glm(
  formula,
  data = model_data,
  family = quasibinomial(link = "logit")
)
```

The readiness outcomes are converted from percentages to proportions between zero and one.

This approach accommodates observed outcomes of exactly zero or one and keeps predicted means within the possible outcome range.

School-clustered covariance estimates are used for coefficient inference and response-scale summaries.

The comparison script uses:

- 95% confidence intervals
- An unadjusted significance threshold of p < 0.05
- Asymptotic normal inference

Raw fractional-logit coefficients are on the link scale and are not directly comparable with OLS coefficients.

For interpretation, use `effects.csv`:

- Numeric predictors: average marginal slopes in readiness percentage points per original predictor unit.
- Locale categories: average adjusted predicted differences in readiness percentage points relative to City.

Average slopes are local summaries, not exact predictions of arbitrary large changes in a predictor.

### Regression samples

All six main models currently use:

- 951 school-year observations
- 258 schools

Complete-case selection excludes 96 of the 1,047 master observations.

The cohort-size sensitivity check excludes graduation cohorts smaller than 30 students.

After complete-case selection, this removes another 26 observations, leaving:

- 925 school-year observations
- 253 schools

OLS and fractional logit use matching observations within each outcome and sample.

### Comparison of linear regression and fractional logit

For the full sample:

- 62 of 66 school-characteristic/outcome summaries have matching estimated directions.
- 64 of 66 agree on statistical significance at the 5% level.
- All four direction changes involve estimates that are not statistically significant in either model.

These counts exclude intercepts and year indicators.

Academic achievement is positively and significantly associated with five of the six readiness outcomes in both model specifications.

Rural schools have higher adjusted CTE, work-based learning, and ASVAB readiness than City schools. These associations remain significant after excluding small cohorts.

Some findings are sensitive to model choice or sample restrictions:

- In fractional logit, the rural–City difference in overall readiness decreases from approximately 4.35 to 2.96 percentage points after excluding small cohorts and is no longer statistically significant.
- Chronic absenteeism and female student share are significantly associated with credential readiness in fractional logit but not OLS.
- In the cohort-restricted sample, poverty's negative association with assessment readiness has p = 0.049 in OLS and p = 0.059 in fractional logit.

Similarity across specifications supports the stability of several findings. It does not establish causation or prove that one model fits better overall.

## Scripts and reproduction

Open the R project and run scripts from the repository root so relative paths resolve correctly.

Use the existing data-import, cleaning, and merge scripts to rebuild the master dataset before running the analysis.

Consult individual script headers for source-file requirements. Raw data availability determines whether the full construction pipeline can be reproduced.

### Analysis packages

The regression and figure scripts use:

```r
install.packages(c(
  "fixest",
  "dplyr",
  "ggplot2",
  "tidyr",
  "sandwich",
  "lmtest",
  "marginaleffects"
))
```

Data-construction scripts may require additional packages, including `readxl`.

### Analysis scripts

| Script | Purpose |
| --- | --- |
| Script 07 | Descriptive trends |
| Script 08 | Geography and poverty descriptive analysis |
| `scripts/regressions/09_regressions.R` | Original OLS analysis and diagnostics |
| `scripts/regressions/10_fractional_logit.R` | Fractional logit, matching-sample OLS comparison, and cohort-size sensitivity |
| `scripts/regressions/11_fractional_logit_tables_figures.R` | Tables and figures using fractional-logit response-scale summaries |

### Run order

With an up-to-date master dataset available:

```r
source("scripts/regressions/09_regressions.R")

source("scripts/regressions/10_fractional_logit.R")

source("scripts/regressions/11_fractional_logit_tables_figures.R")
```

Scripts 09 and 10 each load the master independently.

Script 11 requires the `effects.csv` generated by script 10.

Rerun script 11 after script 10 whenever the results change.

## Output locations

### Original linear regression outputs

Original OLS outputs are saved under:

```text
outputs/regressions/
```

Original OLS figures are saved under:

```text
outputs/regressions/figures/
```

### Fractional-logit outputs

Fractional-logit outputs are saved under:

```text
outputs/regressions/fractional_logit/
```

| File | Contents |
| --- | --- |
| `effects.csv` | Percentage-point average slopes and adjusted geographic contrasts |
| `coefficients.csv` | Raw fractional-logit coefficients and matching-sample OLS coefficients |
| `diagnostics.csv` | Sample sizes, school clusters, exclusions, and prediction ranges |
| `predictions.csv` | Observed outcomes and predictions from both models |
| `outcome_range_check.csv` | Observed outcome ranges and endpoint counts |
| `fitted_models_and_results.rds` | Fitted models, covariance matrices, and result summaries |
| `session_info.txt` | R and package versions used by script 10 |

### Updated tables and figures

Script 11 writes to:

```text
outputs/regressions/fractional_logit/tables_figures/
```

Its outputs include:

- Main-results tables
- Cohort-restricted results tables
- Full-sample versus cohort-restricted comparison tables
- Characteristic-specific tables and figures
- A significance heatmap
- Geographic comparison tables and figures

Use script 11 outputs when presenting fractional-logit results.

Existing script 09 figures continue to represent OLS results.

Do not relabel raw logit coefficients as percentage-point effects.

## Remaining review and limitations

- Investigate missing headcount, outcome, achievement, attendance, disability, and geographic records.
- Document missing-data reasons where available.
- Verify source missing-value and suppression codes throughout the construction pipeline.
- Review academic achievement definitions and scoring comparability across years.
- Confirm the intended alignment of absenteeism/disability source years with readiness years.
- Review the 2025–26 locale carry-forward and unmatched geographic records.
- Update geographic classifications if appropriate source files become available.
- Retain the qualification that the disability variable is an attendance-population proxy.
- Review whether school IDs changed across years before estimating school fixed-effects models or interpreting school histories.
- Assess missing-data selection, model specification, and the implications of testing many associations before drawing final conclusions.
- Distinguish model-sensitive findings from those consistent across models and cohort restrictions.
- Keep the README, written methods, tables, and figures synchronized whenever the dataset or models change.