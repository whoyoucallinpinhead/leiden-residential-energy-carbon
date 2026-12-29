
# ============================================================
# LEIDEN HOUSEHOLD ENERGY & CARBON
# PHASE 4E - FINAL INTERPRETATION
# File: scripts/16_final_interpretation.R
# ============================================================

cat("\n=== PHASE 4E CONSOLE START ===\n")

library(sf)
library(dplyr)

# ------------------------------------------------------------
# 1. OUTPUT DIRECTORIES
# ------------------------------------------------------------

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/reports",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------
# 2. LOAD VERIFIED ANALYTICAL DATA
# ------------------------------------------------------------

data_file <- paste0(
  "data/processed/",
  "leiden_2024_carbon_demographics.gpkg"
)

if (!file.exists(data_file)) {
  stop("Processed carbon GeoPackage not found.")
}

leiden <- sf::st_read(
  data_file,
  layer = "leiden_carbon_demographics_2024",
  quiet = TRUE
) |>
  sf::st_drop_geometry()

required <- c(
  "WijkenEnBuurten",
  "average_household_size",
  "partial_co2e_kg_per_dwelling",
  "district_heating_homes_pct"
)

missing_fields <- setdiff(
  required,
  names(leiden)
)

if (length(missing_fields) > 0) {
  stop(
    "Missing fields: ",
    paste(missing_fields, collapse = ", ")
  )
}

# Detect existing housing and solar variable names.
housing_candidates <- c(
  "multifamily_pct",
  "multifamily_share"
)

solar_candidates <- c(
  "solar_homes_pct",
  "solar_share"
)

housing_field <- intersect(
  housing_candidates,
  names(leiden)
)

solar_field <- intersect(
  solar_candidates,
  names(leiden)
)

if (
  length(housing_field) == 0 ||
  length(solar_field) == 0
) {
  stop(
    "Cannot identify housing or solar fields. ",
    "Available columns: ",
    paste(names(leiden), collapse = ", ")
  )
}

housing_field <- housing_field[1]
solar_field <- solar_field[1]

analysis <- leiden |>
  mutate(
    carbon_t = partial_co2e_kg_per_dwelling / 1000,
    household_size = average_household_size,
    multifamily = .data[[housing_field]],
    solar = .data[[solar_field]],
    heating_pct = district_heating_homes_pct
  ) |>
  filter(
    is.finite(carbon_t),
    is.finite(household_size),
    is.finite(multifamily),
    is.finite(solar)
  )

stopifnot(nrow(leiden) == 54)
stopifnot(nrow(analysis) == 53)

cat("Total neighborhoods:", nrow(leiden), "\n")
cat("Complete observations:", nrow(analysis), "\n")

# ------------------------------------------------------------
# 3. HEATING COVERAGE GROUPS
# ------------------------------------------------------------

analysis <- analysis |>
  mutate(
    heating_group = case_when(
      is.na(heating_pct) ~ "Not reported",
      heating_pct < 20 ~ "Below 20%",
      heating_pct < 80 ~ "20-79%",
      TRUE ~ "80%+"
    )
  )

group_order <- c(
  "Not reported",
  "Below 20%",
  "20-79%",
  "80%+"
)

analysis$heating_group <- factor(
  analysis$heating_group,
  levels = group_order
)

group_summary <- analysis |>
  group_by(heating_group, .drop = FALSE) |>
  summarise(
    neighborhoods = n(),
    mean_carbon_t = mean(carbon_t),
    median_carbon_t = median(carbon_t),
    mean_household_size = mean(household_size),
    .groups = "drop"
  )

write.csv(
  group_summary,
  "outputs/tables/phase_4e_heating_groups.csv",
  row.names = FALSE
)

# ------------------------------------------------------------
# 4. REGRESSION SENSITIVITY
# ------------------------------------------------------------

model_formula <- carbon_t ~
  household_size + multifamily + solar

model_samples <- list(
  "All neighborhoods" = analysis,
  "Heating unreported" = analysis |>
    filter(is.na(heating_pct)),
  "Heating reported" = analysis |>
    filter(!is.na(heating_pct)),
  "Reported, below 80%" = analysis |>
    filter(
      !is.na(heating_pct),
      heating_pct < 80
    )
)

fit_model <- function(data, label) {
  
  if (nrow(data) < 10) {
    return(data.frame(
      sample = label,
      n = nrow(data),
      estimate = NA_real_,
      lower = NA_real_,
      upper = NA_real_,
      p_value = NA_real_
    ))
  }
  
  fit <- lm(
    model_formula,
    data = data
  )
  
  coefficient <- summary(fit)$coefficients[
    "household_size",
  ]
  
  interval <- confint(
    fit,
    "household_size",
    level = 0.95
  )
  
  data.frame(
    sample = label,
    n = nrow(data),
    estimate = unname(coefficient["Estimate"]),
    lower = unname(interval[1]),
    upper = unname(interval[2]),
    p_value = unname(coefficient["Pr(>|t|)"])
  )
}

model_results <- do.call(
  rbind,
  Map(
    fit_model,
    model_samples,
    names(model_samples)
  )
)

rownames(model_results) <- NULL

write.csv(
  model_results,
  "outputs/tables/phase_4e_model_sensitivity.csv",
  row.names = FALSE
)

# ------------------------------------------------------------
# 5. VISUAL STYLING
# ------------------------------------------------------------

navy <- "#17324D"
muted <- "#596777"
coral <- "#D65F4A"

group_colors <- c(
  "#D6DDE5",
  "#91CDC6",
  "#238F91",
  "#17324D"
)

# ------------------------------------------------------------
# 6. FINAL TWO-PANEL FIGURE
# ------------------------------------------------------------

draw_final_figure <- function() {
  
  old_par <- par(no.readonly = TRUE)
  
  on.exit({
    layout(1)
    par(old_par)
  }, add = TRUE)
  
  layout(
    matrix(c(1, 2), nrow = 1),
    widths = c(1.15, 1)
  )
  
  # PANEL A: MODEL SENSITIVITY
  par(
    mar = c(6.5, 12, 5, 2),
    xpd = FALSE
  )
  
  y <- rev(seq_len(nrow(model_results)))
  
  x_limits <- range(
    c(
      model_results$lower,
      model_results$upper,
      0
    ),
    na.rm = TRUE
  )
  
  x_limits <- x_limits + c(-0.3, 0.3)
  
  plot(
    NA,
    xlim = x_limits,
    ylim = c(0.5, 4.5),
    xlab = "",
    ylab = "",
    yaxt = "n",
    bty = "l",
    main = "A | Household-size sensitivity",
    cex.main = 1.1,
    font.main = 2,
    col.main = navy
  )
  
  abline(
    v = 0,
    lty = 2,
    lwd = 1.5,
    col = muted
  )
  
  segments(
    model_results$lower,
    y,
    model_results$upper,
    y,
    lwd = 2.5,
    col = navy
  )
  
  points(
    model_results$estimate,
    y,
    pch = 21,
    bg = coral,
    col = "white",
    cex = 1.7
  )
  
  axis(
    2,
    at = y,
    labels = paste0(
      model_results$sample,
      " (n=",
      model_results$n,
      ")"
    ),
    las = 1,
    tick = FALSE,
    cex.axis = 0.85
  )
  
  mtext(
    "Adjusted household-size coefficient",
    side = 1,
    line = 3,
    cex = 0.9,
    col = navy
  )
  
  mtext(
    "t CO2e/dwelling/year per additional person",
    side = 1,
    line = 4.3,
    cex = 0.75,
    col = muted
  )
  
  mtext(
    "Points: estimates | Lines: 95% confidence intervals",
    side = 3,
    line = 0.5,
    cex = 0.75,
    col = muted
  )
  
  # PANEL B: PARTIAL CARBON BY HEATING COVERAGE
  par(
    mar = c(6.5, 4.8, 5, 1.5)
  )
  
  heights <- group_summary$mean_carbon_t
  
  bar_positions <- barplot(
    heights,
    col = group_colors,
    border = NA,
    ylim = c(0, max(heights) * 1.23),
    names.arg = c(
      "Not\nreported",
      "Below\n20%",
      "20-79%",
      "80%+"
    ),
    cex.names = 0.9,
    ylab = "",
    main = "B | Carbon by heating coverage",
    cex.main = 1.1,
    font.main = 2,
    col.main = navy,
    las = 1
  )
  
  text(
    bar_positions,
    heights + max(heights) * 0.07,
    labels = paste0(
      "n=",
      group_summary$neighborhoods
    ),
    cex = 0.85,
    col = muted
  )
  
  mtext(
    "Mean partial t CO2e/dwelling/year",
    side = 2,
    line = 3.1,
    cex = 0.85,
    col = navy
  )
  
  mtext(
    "Unweighted neighborhood means",
    side = 3,
    line = 0.5,
    cex = 0.75,
    col = muted
  )
}

figure_path <- paste0(
  "outputs/figures/",
  "14_phase_4e_final_interpretation.png"
)

png(
  filename = figure_path,
  width = 3600,
  height = 1700,
  res = 220,
  bg = "white"
)

draw_final_figure()

dev.off()

# Display the figure in RStudio's Plots pane.
draw_final_figure()

cat(
  "PLOT SAVED AND DISPLAYED:",
  figure_path,
  "\n"
)

# ------------------------------------------------------------
# 7. FINAL INTERPRETATION REPORT
# ------------------------------------------------------------

report <- c(
  "LEIDEN HOUSEHOLD ENERGY & CARBON",
  "PHASE 4E - FINAL INTERPRETATION",
  "Date: 2026-12-28",
  "",
  "A. RESEARCH QUESTION",
  "How do neighborhood demographics and housing",
  "characteristics relate to partial residential",
  "energy-related carbon estimates across Leiden,",
  "and how does heating infrastructure complicate",
  "their interpretation?",
  "",
  "B. SAMPLE",
  paste("Total CBS neighborhoods:", nrow(leiden)),
  paste("Complete observations:", nrow(analysis)),
  "",
  "C. HEATING COVERAGE GROUPS",
  capture.output(print(group_summary)),
  "",
  "D. ADJUSTED MODEL SENSITIVITY",
  capture.output(print(model_results)),
  "",
  "E. KEY FINDINGS",
  "The full-sample household-size coefficient is",
  "negative after adjusting for housing type and",
  "solar-equipped housing share.",
  "",
  "The coefficient is not stable across the",
  "district-heating reporting subsamples.",
  "",
  "Reported heating coverage is strongly associated",
  "with the partial gas-plus-grid carbon indicator.",
  "",
  "This association is not evidence that district",
  "heating has zero or lower total emissions.",
  "",
  "F. IMPORTANT LIMITATIONS",
  "The carbon indicator excludes delivered",
  "district-heating emissions.",
  "",
  "Unreported heating share is unknown, not zero.",
  "",
  "The carbon measure is per dwelling, whereas",
  "household size is per household.",
  "",
  "Grid electricity delivery is not total",
  "electricity consumption.",
  "",
  "Group means are not weighted by population",
  "or dwelling counts.",
  "",
  "Regression estimates are ecological",
  "associations, not causal effects.",
  "",
  "Small subsamples have wide uncertainty.",
  "",
  "Differences in subgroup significance do not",
  "themselves establish differences in effects.",
  "",
  "G. PORTFOLIO CONCLUSION",
  "Neighborhood carbon comparisons depend on",
  "which energy carriers are measured.",
  "",
  "Demographic relationships must be interpreted",
  "alongside housing and heating infrastructure.",
  "",
  "This study demonstrates reproducible spatial",
  "analysis and transparent measurement limits.",
  "",
  "END OF PHASE 4E REPORT"
)

report_path <- paste0(
  "outputs/reports/",
  "phase_4e_final_interpretation.txt"
)

writeLines(report, report_path)

cat("\n")
cat(paste(report, collapse = "\n"))
cat("\n")

cat("\n=== PHASE 4E COMPLETE ===\n")
cat("=== PHASE 4E CONSOLE END ===\n")
