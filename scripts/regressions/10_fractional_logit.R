# ============================================================
# 10: FRACTIONAL LOGIT FOR SIX CAREER-READINESS OUTCOMES
# Run from the project root, after building the master CSV.
# Does not source or overwrite 09_regressions.R or its outputs.
# ============================================================

# Install once if needed:
# install.packages(c("sandwich", "lmtest", "marginaleffects"))
required_packages <- c("sandwich", "lmtest", "marginaleffects")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages)) {
  stop("Install these packages first: ", paste(missing_packages, collapse = ", "))
}

output_dir <- "outputs/regressions/fractional_logit"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

master <- read.csv(
  "data/processed/career_readiness_master.csv",
  colClasses = c(school_id = "character", academic_year = "character")
)
study_years <- c("2022-23", "2023-24", "2024-25", "2025-26")
outcomes <- c(
  "overall_readiness", "cte_readiness", "wbl_readiness",
  "assessment_readiness", "asvab_readiness", "credential_readiness"
)
controls <- c(
  "poverty_rate", "female_share", "black_share", "hispanic_share",
  "locale_type", "academic_achievement_points_pct",
  "chronic_absenteeism_pct", "disability_share_attendance_pct", "cohort_size"
)
required_variables <- c(outcomes, controls, "school_id", "academic_year")
stopifnot(all(required_variables %in% names(master)))
stopifnot(
  setequal(unique(master$academic_year), study_years),
  !anyNA(master[c("school_id", "academic_year")]),
  !anyDuplicated(master[c("school_id", "academic_year")])
)
unknown_locale <- !is.na(master$locale_type) &
  !master$locale_type %in% c("City", "Rural", "Suburb", "Town")
if (any(unknown_locale)) stop("Unexpected locale_type values; review the master data.")
master$locale_type <- factor(
  master$locale_type, levels = c("City", "Rural", "Suburb", "Town")
)
master$academic_year <- factor(master$academic_year, levels = study_years)

# This script expects the SIX READINESS OUTCOMES on a 0-100 scale.
# Explanatory variables retain their original units.
numeric_variables <- c(outcomes, setdiff(controls, "locale_type"))
if (!all(vapply(master[numeric_variables], is.numeric, logical(1)))) {
  stop("Outcomes and numeric controls must be numeric; inspect the input CSV.")
}
for (variable in numeric_variables) {
  x <- master[[variable]]
  if (any(!is.finite(x) & !is.na(x))) {
    stop("Non-finite values in ", variable, "; review the source data.")
  }
}
for (outcome in outcomes) {
  x <- master[[outcome]]
  if (!any(!is.na(x))) stop("No observed values for ", outcome)
  if (any(x < 0 | x > 100, na.rm = TRUE)) {
    stop("Values outside 0-100 in ", outcome, "; review, do not clip them.")
  }
  if (max(x, na.rm = TRUE) <= 1) {
    stop(outcome, " may already be on a 0-1 scale. Confirm units before dividing by 100.")
  }
}

range_check <- do.call(rbind, lapply(outcomes, function(outcome) {
  x <- master[[outcome]]
  data.frame(
    outcome = outcome, observed = sum(!is.na(x)),
    minimum = min(x, na.rm = TRUE), maximum = max(x, na.rm = TRUE),
    zeros = sum(x == 0, na.rm = TRUE), hundreds = sum(x == 100, na.rm = TRUE)
  )
}))
print(range_check)
write.csv(range_check, file.path(output_dir, "outcome_range_check.csv"), row.names = FALSE)

# Cluster-robust coefficient inference, using asymptotic normal tests.
# Fractional-logit coefficients are on the LINK scale, not percentage points.
coefficient_table <- function(model, covariance, outcome, sample, method) {
  test <- lmtest::coeftest(model, vcov. = covariance, df = Inf)
  data.frame(
    outcome = outcome, sample = sample, model = method,
    term = rownames(test), estimate = test[, 1], std_error = test[, 2],
    p_value = test[, 4],
    ci_low = test[, 1] - qnorm(0.975) * test[, 2],
    ci_high = test[, 1] + qnorm(0.975) * test[, 2], row.names = NULL
  )
}

fit_outcome <- function(outcome, sample) {
  needed <- c(outcome, controls, "school_id", "academic_year")
  model_data <- master[complete.cases(master[needed]), , drop = FALSE]
  if (sample == "cohort30") {
    model_data <- model_data[model_data$cohort_size >= 30, , drop = FALSE]
  }
  model_data <- droplevels(model_data)
  if (nrow(model_data) == 0 || length(unique(model_data$school_id)) < 2) {
    stop("Insufficient data or school clusters for ", outcome, " / ", sample)
  }
  if (!setequal(levels(model_data$locale_type), c("City", "Rural", "Suburb", "Town"))) {
    stop("A locale category is missing for ", outcome, " / ", sample)
  }
  if (nlevels(model_data$academic_year) < 2) stop("Insufficient years in model sample.")
  
  # Keep the original percentage and make a separate fractional outcome.
  model_data$readiness_fraction <- model_data[[outcome]] / 100
  rhs <- c(controls, "academic_year")
  fractional_formula <- reformulate(rhs, response = "readiness_fraction")
  linear_formula <- reformulate(rhs, response = outcome)
  
  # Explicit year indicators give the year-effects specification used in 09.
  # Unit weights: each school-year receives equal weight, as in the original.
  fractional_model <- glm(
    fractional_formula, data = model_data,
    family = quasibinomial(link = "logit"),
    na.action = na.fail, control = glm.control(maxit = 100)
  )
  linear_model <- lm(linear_formula, data = model_data, na.action = na.fail)
  if (!isTRUE(fractional_model$converged) || isTRUE(fractional_model$boundary)) {
    stop("Fractional-logit convergence/boundary issue: ", outcome, " / ", sample)
  }
  if (anyNA(coef(fractional_model)) || anyNA(coef(linear_model))) {
    stop("Collinear predictors: ", outcome, " / ", sample, ". Review the formula.")
  }
  
  fractional_vcov <- sandwich::vcovCL(
    fractional_model, cluster = model_data$school_id, type = "HC1"
  )
  linear_vcov <- sandwich::vcovCL(
    linear_model, cluster = model_data$school_id, type = "HC1"
  )
  raw_coefficients <- rbind(
    coefficient_table(fractional_model, fractional_vcov, outcome, sample, "fractional_logit_link_scale"),
    coefficient_table(linear_model, linear_vcov, outcome, sample, "OLS_percentage_points")
  )
  
  # Use response-scale summaries for interpretation.
  # Numeric slopes: percentage points per one ORIGINAL unit of each predictor.
  slopes <- as.data.frame(marginaleffects::avg_slopes(
    fractional_model, variables = setdiff(controls, "locale_type"),
    newdata = model_data, vcov = fractional_vcov,
    type = "response", conf_level = 0.95
  ))
  slopes$summary_type <- "Average slope per original predictor unit"
  # Geography: average predicted difference when setting every school's
  # locale first to the comparison category and then to City, holding its
  # other covariates fixed. These are adjusted associations.
  geography <- as.data.frame(marginaleffects::avg_comparisons(
    fractional_model, variables = list(locale_type = "reference"),
    newdata = model_data, vcov = fractional_vcov,
    type = "response", conf_level = 0.95
  ))
  geography$summary_type <- "Average predicted difference versus City"
  to_percentage_points <- function(x) {
    x$outcome <- outcome
    x$sample <- sample
    for (column in c("estimate", "std.error", "conf.low", "conf.high")) {
      x[[column]] <- 100 * x[[column]]
    }
    x$units <- "percentage points"
    x$significant_95 <- x$p.value < 0.05
    x[c("outcome", "sample", "term", "contrast", "summary_type", "units",
        "estimate", "std.error", "conf.low", "conf.high", "p.value", "significant_95")]
  }
  effects <- rbind(to_percentage_points(slopes), to_percentage_points(geography))
  
  predicted <- model_data[c("school_id", "academic_year")]
  predicted$outcome <- outcome
  predicted$sample <- sample
  predicted$observed_pct <- model_data[[outcome]]
  predicted$fractional_logit_pct <- 100 * predict(fractional_model, type = "response")
  predicted$OLS_pct <- as.numeric(predict(linear_model))
  stopifnot(all(predicted$fractional_logit_pct >= 0 & predicted$fractional_logit_pct <= 100))
  diagnostics <- data.frame(
    outcome = outcome, sample = sample, observations = nrow(model_data),
    school_clusters = length(unique(model_data$school_id)),
    excluded_missing = sum(!complete.cases(master[needed])),
    fractional_logit_min_pct = min(predicted$fractional_logit_pct),
    fractional_logit_max_pct = max(predicted$fractional_logit_pct),
    OLS_min_pct = min(predicted$OLS_pct), OLS_max_pct = max(predicted$OLS_pct),
    OLS_predictions_outside_bounds = sum(predicted$OLS_pct < 0 | predicted$OLS_pct > 100)
  )
  list(
    coefficients = raw_coefficients, effects = effects,
    predictions = predicted, diagnostics = diagnostics,
    fractional_model = fractional_model, linear_model = linear_model,
    fractional_vcov = fractional_vcov, linear_vcov = linear_vcov
  )
}

results <- list()
for (sample in c("full", "cohort30")) {
  for (outcome in outcomes) {
    cat("\nFitting", outcome, "-", sample, "\n")
    results[[paste(outcome, sample, sep = "_")]] <- fit_outcome(outcome, sample)
  }
}
for (component in c("coefficients", "effects", "predictions", "diagnostics")) {
  combined <- do.call(rbind, lapply(results, function(x) x[[component]]))
  rownames(combined) <- NULL
  write.csv(combined, file.path(output_dir, paste0(component, ".csv")), row.names = FALSE)
  if (component == "diagnostics") print(combined)
}
saveRDS(results, file.path(output_dir, "fitted_models_and_results.rds"))
capture.output(sessionInfo(), file = file.path(output_dir, "session_info.txt"))
cat("\nFinished. Read effects.csv for percentage-point summaries.\n")
cat("Outputs:", output_dir, "\n")
