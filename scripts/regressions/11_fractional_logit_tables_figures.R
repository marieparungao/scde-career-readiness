# ============================================================
# 11: TABLES AND FIGURES FOR FRACTIONAL-LOGIT RESULTS
# Save in scripts/regressions/ and run from the R project root.
# Run 10_fractional_logit.R first to generate effects.csv.
# ============================================================

library(dplyr)
library(tidyr)
library(ggplot2)

input_file <- "outputs/regressions/fractional_logit/effects.csv"
output_dir <- "outputs/regressions/fractional_logit/tables_figures"
if (!file.exists(input_file)) stop("Run 10_fractional_logit.R first: effects.csv is missing.")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
effects <- read.csv(input_file, stringsAsFactors = FALSE)
required <- c("outcome", "sample", "term", "contrast", "estimate", "std.error",
              "conf.low", "conf.high", "p.value", "units")
stopifnot(all(required %in% names(effects)))
stopifnot(all(effects$units == "percentage points"))
stopifnot(setequal(unique(effects$sample), c("full", "cohort30")))
stopifnot(!anyNA(effects[c("estimate", "conf.low", "conf.high", "p.value")]))
stopifnot(!anyDuplicated(effects[c("outcome", "sample", "term", "contrast")]))

outcome_labels <- c(
  overall_readiness = "Overall Readiness", cte_readiness = "CTE",
  wbl_readiness = "Work-Based Learning", assessment_readiness = "Assessment",
  asvab_readiness = "ASVAB", credential_readiness = "Employability Credential"
)
characteristic_labels <- c(
  academic_achievement_points_pct = "Academic Achievement Index",
  poverty_rate = "Poverty Rate", female_share = "Female Student Share",
  black_share = "Black Student Share", hispanic_share = "Hispanic Student Share",
  chronic_absenteeism_pct = "Chronic Absenteeism",
  disability_share_attendance_pct = "Disability Composition (Attendance Proxy)",
  cohort_size = "Graduation Cohort Size",
  rural_city = "Rural vs. City", suburb_city = "Suburb vs. City", town_city = "Town vs. City"
)
sample_labels <- c(full = "Full sample", cohort30 = "Cohorts >= 30")

# Numeric results in effects.csv already use percentage-point outcome units.
# Do NOT multiply estimates or confidence intervals by 100 again.
# Numeric slopes retain the ORIGINAL predictor unit. For example:
# - A 0-100 predictor: one unit is one percentage point of the predictor.
# - A 0-1 share: one unit is the full 0-to-1 range; multiply the reported
#   estimate and interval by 0.01 for a one-percentage-point predictor change.
# - Cohort size: one unit is one student.
# Numeric and geographic estimates are labelled separately below.
effects <- effects |>
  mutate(
    characteristic = case_when(
      term != "locale_type" ~ term,
      contrast == "Rural - City" ~ "rural_city",
      contrast == "Suburb - City" ~ "suburb_city",
      contrast == "Town - City" ~ "town_city",
      TRUE ~ NA_character_
    ),
    outcome_label = unname(outcome_labels[outcome]),
    characteristic_label = unname(characteristic_labels[characteristic]),
    sample_label = factor(unname(sample_labels[sample]), levels = unname(sample_labels)),
    significant_95 = p.value < 0.05,
    star = if_else(significant_95, "*", ""),
    interpretation = if_else(
      term == "locale_type", "Average adjusted predicted difference versus City",
      "Average slope per one original predictor unit"
    )
  )
stopifnot(!anyNA(effects[c("characteristic", "outcome_label", "characteristic_label")]))

table_data <- effects |>
  transmute(
    Outcome = outcome_label, Sample = as.character(sample_label),
    Characteristic = characteristic_label, Interpretation = interpretation,
    Estimate_pp = estimate, Standard_error_pp = std.error,
    CI_95_lower_pp = conf.low, CI_95_upper_pp = conf.high,
    p_value = p.value, Significant_at_5_percent = significant_95,
    Display = sprintf("%+.3f%s [%.3f, %.3f]", estimate, star, conf.low, conf.high)
  )
write.csv(table_data, file.path(output_dir, "all_effects_table.csv"), row.names = FALSE)
write.csv(filter(table_data, Sample == "Full sample"),
          file.path(output_dir, "main_results_table.csv"), row.names = FALSE)
write.csv(filter(table_data, Sample == "Cohorts >= 30"),
          file.path(output_dir, "cohort30_results_table.csv"), row.names = FALSE)

comparison_table <- table_data |>
  select(Outcome, Characteristic, Interpretation, Sample, Display) |>
  pivot_wider(names_from = Sample, values_from = Display)
write.csv(comparison_table, file.path(output_dir, "sample_comparison_table.csv"), row.names = FALSE)

common_caption <- paste(
  "Year effects included; standard errors clustered by school.",
  "Bars show 95% confidence intervals. Associations are not causal effects."
)
figure_theme <- theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", plot.caption = element_text(hjust = 0))

# One table and comparison plot for each of the eleven characteristics.
for (variable in names(characteristic_labels)) {
  plot_data <- effects |>
    filter(characteristic == variable) |>
    mutate(outcome_label = factor(outcome_label, levels = rev(unname(outcome_labels))))
  stopifnot(nrow(plot_data) == 12)
  write.csv(filter(table_data, Characteristic == characteristic_labels[[variable]]),
            file.path(output_dir, paste0(variable, "_table.csv")), row.names = FALSE)
  geographic <- all(plot_data$term == "locale_type")
  axis_label <- if (geographic) {
    "Average adjusted difference from City (percentage points)"
  } else {
    "Average slope (percentage points per original predictor unit)"
  }
  p <- ggplot(plot_data, aes(x = outcome_label, y = estimate, color = sample_label)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
    geom_pointrange(aes(ymin = conf.low, ymax = conf.high),
                    position = position_dodge(width = 0.55), linewidth = 0.45) +
    coord_flip() +
    scale_color_manual(values = c("#234B70", "#C46E35"), name = NULL) +
    labs(title = characteristic_labels[[variable]],
         subtitle = "Fractional logit: full sample and cohort-size sensitivity check",
         x = NULL, y = axis_label, caption = common_caption) + figure_theme
  ggsave(file.path(output_dir, paste0(variable, "_effects.png")),
         p, width = 11, height = 6, dpi = 300)
}

# Significance/sign heatmap: one panel per sample.
heatmap_data <- effects |>
  mutate(
    relationship = case_when(
      significant_95 & estimate > 0 ~ "Positive, p < 0.05",
      significant_95 & estimate < 0 ~ "Negative, p < 0.05",
      TRUE ~ "Not significant at 5%"
    ),
    outcome_label = factor(outcome_label, levels = unname(outcome_labels)),
    characteristic_label = factor(characteristic_label, levels = rev(unname(characteristic_labels)))
  )
p_heatmap <- ggplot(heatmap_data, aes(outcome_label, characteristic_label, fill = relationship)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = star), size = 4) +
  facet_wrap(~ sample_label, ncol = 1) +
  scale_fill_manual(values = c("Positive, p < 0.05" = "#4A7FA5",
                               "Negative, p < 0.05" = "#C96A65",
                               "Not significant at 5%" = "#E8EAED"), name = NULL) +
  labs(title = "Career-Readiness Associations: Fractional Logit",
       x = NULL, y = NULL,
       caption = paste("* Unadjusted p < 0.05; colors show direction and significance, not magnitude.",
                       "\nYear effects included; standard errors clustered by school.")) +
  figure_theme + theme(axis.text.x = element_text(angle = 30, hjust = 1), panel.grid = element_blank())
ggsave(file.path(output_dir, "fractional_logit_heatmap.png"),
       p_heatmap, width = 12, height = 11, dpi = 300)

# Combined geography table and plot. City is the comparison baseline;
# only estimated contrasts are plotted, rather than a fabricated City CI.
geo <- effects |>
  filter(term == "locale_type") |>
  mutate(outcome_label = factor(outcome_label, levels = rev(unname(outcome_labels))))
geo_table <- table_data |>
  filter(Interpretation == "Average adjusted predicted difference versus City") |>
  select(Outcome, Sample, Characteristic, Display) |>
  pivot_wider(names_from = Characteristic, values_from = Display)
write.csv(geo_table, file.path(output_dir, "geography_comparison_table.csv"), row.names = FALSE)
p_geo <- ggplot(geo, aes(outcome_label, estimate, color = characteristic_label)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high),
                  position = position_dodge(width = 0.65), linewidth = 0.45) +
  coord_flip() + facet_wrap(~ sample_label, ncol = 1) +
  scale_color_manual(values = c("Rural vs. City" = "#234B70", "Suburb vs. City" = "#00A6A6",
                                "Town vs. City" = "#D87A5C"), name = NULL) +
  labs(title = "Geographic Differences in Career Readiness",
       subtitle = "Fractional-logit average adjusted predictions, compared with City",
       x = NULL, y = "Difference from City (percentage points)", caption = common_caption) + figure_theme
ggsave(file.path(output_dir, "geography_comparison.png"),
       p_geo, width = 11, height = 10, dpi = 300)

writeLines(c(
  "Fractional-logit tables and figures. Main sample: full; sensitivity: cohorts >=30.",
  "Numeric summaries: average slopes per original predictor unit.",
  "Geographic summaries: average adjusted predicted differences versus City.",
  "Outcome units: percentage points. Do not multiply effects.csv estimates by 100 again.",
  "Predictor share units (0-1 versus 0-100) must be confirmed before reporting changes.",
  "95% CIs and p-values use school-clustered covariance estimates.",
  "Asterisks indicate unadjusted p < 0.05; no multiple-testing adjustment is applied.",
  "A non-significant estimate does not establish no association.",
  "These are adjusted school-level associations, not causal or student-level effects."
), file.path(output_dir, "TABLE_FIGURE_NOTES.txt"))

cat("\nUpdated tables and figures saved to:\n", output_dir, "\n")
print(comparison_table)
