# ============================================================
# 12: AVERAGE READINESS RATES FOR THE POSTER
# ============================================================

# Install once if needed:
# install.packages("ggplot2")

library(ggplot2)

master <- read.csv(
  "data/processed/career_readiness_master.csv",
  colClasses = c(
    school_id = "character",
    academic_year = "character"
  )
)

# Match the variables required by the main regression models
outcomes <- c(
  "overall_readiness",
  "cte_readiness",
  "wbl_readiness",
  "assessment_readiness",
  "asvab_readiness",
  "credential_readiness"
)

controls <- c(
  "poverty_rate", "female_share", "black_share",
  "hispanic_share", "locale_type",
  "academic_achievement_points_pct",
  "chronic_absenteeism_pct",
  "disability_share_attendance_pct",
  "cohort_size"
)

needed <- c(
  outcomes, controls, "school_id", "academic_year"
)

stopifnot(all(needed %in% names(master)))

analysis_data <- master[
  complete.cases(master[needed]),
  ,
  drop = FALSE
]

stopifnot(nrow(analysis_data) > 0)

# Unweighted averages: each school-year receives equal weight
chart_data <- data.frame(
  outcome = c(
    "Overall readiness",
    "CTE",
    "Work-based learning",
    "Assessment",
    "ASVAB",
    "Employability credential"
  ),
  average_pct = vapply(
    analysis_data[outcomes],
    mean,
    numeric(1)
  ),
  row.names = NULL
)

# Keep the intended order from top to bottom
chart_data$outcome <- factor(
  chart_data$outcome,
  levels = rev(chart_data$outcome)
)

n_observations <- nrow(analysis_data)
n_schools <- length(unique(analysis_data$school_id))

readiness_chart <- ggplot(
  chart_data,
  aes(x = average_pct, y = outcome)
) +
  geom_col(
    fill = "#73000A",
    width = 0.65
  ) +
  geom_text(
    aes(label = sprintf("%.1f%%", average_pct)),
    hjust = -0.15,
    size = 5
  ) +
  scale_x_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0))
  ) +
  labs(
    title = "Average Career-Readiness Rates",
    subtitle = sprintf(
      "2022–23 through 2025–26 | %s schools | %s school-year observations",
      n_schools, n_observations
    ),
    x = "Average school-level rate",
    y = NULL,
    caption = paste(
      "Unweighted school-year averages from the complete-case analysis sample.",
      "Pathways are not mutually exclusive and should not be summed.",
      sep = "\n"
    )
  ) +
  theme_minimal(base_size = 16) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 22),
    plot.subtitle = element_text(size = 12),
    axis.text = element_text(color = "black"),
    plot.caption = element_text(hjust = 0, size = 10),
    plot.margin = margin(15, 25, 15, 15)
  )

print(readiness_chart)

# Save the figure and its underlying summary
dir.create(
  "outputs/poster",
  recursive = TRUE,
  showWarnings = FALSE
)

ggsave(
  "outputs/poster/average_readiness_rates.png",
  plot = readiness_chart,
  width = 11,
  height = 6.5,
  units = "in",
  dpi = 300,
  bg = "white"
)

ggsave(
  "outputs/poster/average_readiness_rates.pdf",
  plot = readiness_chart,
  width = 11,
  height = 6.5,
  units = "in",
  bg = "white"
)

write.csv(
  chart_data,
  "outputs/poster/average_readiness_rates.csv",
  row.names = FALSE
)

print(chart_data)