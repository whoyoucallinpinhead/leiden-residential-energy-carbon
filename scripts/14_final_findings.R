
# ============================================================
# LEIDEN HOUSEHOLD ENERGY & CARBON
# PHASE 4C - FINAL FINDINGS & INTERPRETATION
# File: scripts/14_final_findings.R
#
# Uses the existing Phase 3/4 spatial dataset.
# Does not overwrite earlier scripts or figures.
# ============================================================

cat("\n=== PHASE 4C CONSOLE START ===\n")

# ------------------------------------------------------------
# 1. PACKAGES AND OUTPUT DIRECTORIES
# ------------------------------------------------------------

required_packages <- c("sf", "dplyr")

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace,
          logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  stop(
    "Install these packages before running: ",
    paste(missing_packages, collapse = ", ")
  )
}

library(sf)
library(dplyr)

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/reports",
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------
# 2. LOAD EXISTING VERIFIED DATA
# ------------------------------------------------------------

data_path <- paste0(
  "data/processed/",
  "leiden_2024_carbon_demographics.gpkg"
)

layer_name <- "leiden_carbon_demographics_2024"

if (!file.exists(data_path)) {
  stop("Missing spatial dataset: ", data_path)
}

leiden <- sf::st_read(
  data_path,
  layer = layer_name,
  quiet = TRUE
)

required_columns <- c(
  "WijkenEnBuurten",
  "average_household_size",
  "partial_co2e_kg_per_dwelling",
  "electricity_kwh_dwelling",
  "gas_m3_dwelling",
  "multifamily_pct",
  "solar_homes_pct",
  "district_heating_homes_pct"
)

missing_columns <- setdiff(
  required_columns,
  names(leiden)
)

if (length(missing_columns) > 0) {
  stop(
    "Required columns missing: ",
    paste(missing_columns, collapse = ", ")
  )
}

analysis <- leiden |>
  sf::st_drop_geometry() |>
  dplyr::mutate(
    carbon_t = partial_co2e_kg_per_dwelling / 1000,
    household_size = average_household_size,
    multifamily_share = multifamily_pct,
    solar_share = solar_homes_pct,
    district_heat_share = district_heating_homes_pct
  ) |>
  dplyr::filter(
    is.finite(carbon_t),
    is.finite(household_size),
    is.finite(multifamily_share),
    is.finite(solar_share)
  )

if (nrow(leiden) != 54 || nrow(analysis) != 53) {
  stop(
    "Unexpected sample size. Total: ",
    nrow(leiden),
    "; complete cases: ",
    nrow(analysis)
  )
}

cat("Total neighborhoods:", nrow(leiden), "\n")
cat("Complete observations:", nrow(analysis), "\n")

# ------------------------------------------------------------
# 3. CORRELATION ANALYSIS
# ------------------------------------------------------------

correlation_pair <- function(x, y, description) {
  
  keep <- is.finite(x) & is.finite(y)
  
  if (sum(keep) < 3 ||
      sd(x[keep]) == 0 ||
      sd(y[keep]) == 0) {
    return(
      data.frame(
        relationship = description,
        n = sum(keep),
        pearson_r = NA_real_,
        spearman_rho = NA_real_
      )
    )
  }
  
  data.frame(
    relationship = description,
    n = sum(keep),
    pearson_r = unname(
      cor(x[keep], y[keep], method = "pearson")
    ),
    spearman_rho = unname(
      cor(x[keep], y[keep], method = "spearman")
    )
  )
}

correlations <- dplyr::bind_rows(
  correlation_pair(
    analysis$household_size,
    analysis$carbon_t,
    "Household size vs partial carbon"
  ),
  correlation_pair(
    analysis$multifamily_share,
    analysis$carbon_t,
    "Multifamily housing vs partial carbon"
  ),
  correlation_pair(
    analysis$solar_share,
    analysis$carbon_t,
    "Solar-equipped homes vs partial carbon"
  ),
  correlation_pair(
    analysis$district_heat_share,
    analysis$carbon_t,
    "District heating vs partial carbon"
  )
)

write.csv(
  correlations,
  "outputs/tables/phase_4c_correlations.csv",
  row.names = FALSE
)

# ------------------------------------------------------------
# 4. CARBON REGRESSION MODELS
# ------------------------------------------------------------

model_1 <- lm(
  carbon_t ~ household_size,
  data = analysis
)

model_2 <- lm(
  carbon_t ~ household_size + multifamily_share,
  data = analysis
)

model_3 <- lm(
  carbon_t ~ household_size +
    multifamily_share +
    solar_share,
  data = analysis
)

models <- list(
  "M1: Household size" = model_1,
  "M2: + Housing type" = model_2,
  "M3: + Solar adoption" = model_3
)

model_comparison <- dplyr::bind_rows(
  lapply(names(models), function(name) {
    
    model <- models[[name]]
    info <- summary(model)
    
    data.frame(
      model = name,
      n = nobs(model),
      r_squared = info$r.squared,
      adjusted_r_squared = info$adj.r.squared,
      residual_sd_t = info$sigma,
      AIC = AIC(model)
    )
  })
)

write.csv(
  model_comparison,
  "outputs/tables/phase_4c_model_comparison.csv",
  row.names = FALSE
)

coefficients <- dplyr::bind_rows(
  lapply(names(models), function(name) {
    
    model <- models[[name]]
    tab <- summary(model)$coefficients
    intervals <- confint(model)
    
    data.frame(
      model = name,
      term = rownames(tab),
      estimate = tab[, "Estimate"],
      std_error = tab[, "Std. Error"],
      p_value = tab[, "Pr(>|t|)"],
      conf_low = intervals[, 1],
      conf_high = intervals[, 2],
      row.names = NULL
    )
  })
)

write.csv(
  coefficients,
  "outputs/tables/phase_4c_coefficients.csv",
  row.names = FALSE
)

# ------------------------------------------------------------
# 5. MODEL INFLUENCE SENSITIVITY
# ------------------------------------------------------------

influence <- cooks.distance(model_3)

most_influential_index <- which.max(influence)

most_influential_code <- analysis$WijkenEnBuurten[
  most_influential_index
]

model_3_sensitivity <- lm(
  carbon_t ~ household_size +
    multifamily_share +
    solar_share,
  data = analysis[-most_influential_index, ]
)

sensitivity <- data.frame(
  statistic = c(
    "Most influential neighborhood",
    "Maximum Cook's distance",
    "Full M3 household-size coefficient",
    "M3 coefficient excluding influential area"
  ),
  value = c(
    most_influential_code,
    round(max(influence), 5),
    round(coef(model_3)["household_size"], 5),
    round(
      coef(model_3_sensitivity)["household_size"],
      5
    )
  )
)

write.csv(
  sensitivity,
  "outputs/tables/phase_4c_influence_sensitivity.csv",
  row.names = FALSE
)

# ------------------------------------------------------------
# 6. DESCRIPTIVE CARBON SUMMARY
# ------------------------------------------------------------

carbon_summary <- data.frame(
  indicator = c(
    "Neighborhoods in complete-case sample",
    "Mean partial CO2e (t/dwelling/year)",
    "Median partial CO2e (t/dwelling/year)",
    "Minimum partial CO2e (t/dwelling/year)",
    "Maximum partial CO2e (t/dwelling/year)",
    "District-heating observations",
    "District-heating share >=80%"
  ),
  value = c(
    nrow(analysis),
    mean(analysis$carbon_t),
    median(analysis$carbon_t),
    min(analysis$carbon_t),
    max(analysis$carbon_t),
    sum(is.finite(analysis$district_heat_share)),
    sum(
      analysis$district_heat_share >= 80,
      na.rm = TRUE
    )
  )
)

write.csv(
  carbon_summary,
  "outputs/tables/phase_4c_carbon_summary.csv",
  row.names = FALSE
)

# ------------------------------------------------------------
# 7. PUBLICATION-QUALITY FIGURE
# ------------------------------------------------------------

# Base R graphics avoid the ggplot2/S7 compatibility
# problem encountered in earlier project phases.

navy <- "#17324D"
muted <- "#5B6875"
teal <- "#168B8B"
orange <- "#D85A40"
light_grid <- "#E6EAEE"

draw_findings_figure <- function() {
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par), add = TRUE)
  
  par(
    mfrow = c(1, 2),
    mar = c(5.5, 5.3, 4.5, 1.5),
    oma = c(1.5, 1, 3, 1),
    family = "sans"
  )
  
  # Panel A: carbon and household size
  
  plot(
    analysis$household_size,
    analysis$carbon_t,
    pch = 21,
    bg = teal,
    col = "white",
    cex = 1.35,
    xlab = "Average household size",
    ylab = "Partial CO2e (t/dwelling/year)",
    main = "A | Carbon and household size",
    cex.main = 1.05,
    col.main = navy,
    col.lab = navy
  )
  
  grid(
    col = light_grid,
    lty = "dotted"
  )
  
  points(
    analysis$household_size,
    analysis$carbon_t,
    pch = 21,
    bg = teal,
    col = "white",
    cex = 1.35
  )
  
  abline(
    model_1,
    col = orange,
    lwd = 2.5
  )
  
  legend(
    "topleft",
    legend = paste0(
      "Pearson r = ",
      round(correlations$pearson_r[1], 3),
      " | n = ",
      nrow(analysis)
    ),
    bty = "n",
    cex = 0.85,
    text.col = muted
  )
  
  # Panel B: adjusted model coefficients
  
  selected <- coefficients |>
    dplyr::filter(
      model == "M3: + Solar adoption",
      term != "(Intercept)"
    )
  
  selected$term <- factor(
    selected$term,
    levels = c(
      "solar_share",
      "multifamily_share",
      "household_size"
    )
  )
  
  selected <- selected[
    order(selected$term),
  ]
  
  # Standardize predictors so coefficient magnitudes
  # are comparable across their different units.
  
  standardized_data <- analysis |>
    dplyr::mutate(
      household_size = as.numeric(scale(household_size)),
      multifamily_share = as.numeric(scale(multifamily_share)),
      solar_share = as.numeric(scale(solar_share))
    )
  
  standardized_model <- lm(
    carbon_t ~ household_size +
      multifamily_share +
      solar_share,
    data = standardized_data
  )
  
  standardized_coefs <- coef(standardized_model)[-1]
  standardized_ci <- confint(standardized_model)[-1, , drop = FALSE]
  
  term_order <- c(
    "solar_share",
    "multifamily_share",
    "household_size"
  )
  
  estimates <- standardized_coefs[term_order]
  lower <- standardized_ci[term_order, 1]
  upper <- standardized_ci[term_order, 2]
  
  plot_limits <- range(
    c(lower, upper, 0),
    finite = TRUE
  )
  
  padding <- max(diff(plot_limits) * 0.12, 0.05)
  
  plot(
    NA,
    xlim = plot_limits + c(-padding, padding),
    ylim = c(0.5, 3.5),
    yaxt = "n",
    xlab = "Change in partial CO2e (t/dwelling/year)\nper 1 SD increase in predictor",
    ylab = "",
    main = "B | Adjusted associations",
    cex.main = 1.05,
    col.main = navy,
    col.lab = navy
  )
  
  axis(
    2,
    at = 1:3,
    labels = c(
      "Solar-equipped homes",
      "Multifamily housing",
      "Household size"
    ),
    las = 1,
    tick = FALSE,
    cex.axis = 0.82
  )
  
  abline(
    v = 0,
    col = muted,
    lty = 2,
    lwd = 1.5
  )
  
  segments(
    lower,
    1:3,
    upper,
    1:3,
    col = navy,
    lwd = 2
  )
  
  segments(
    lower,
    1:3 - 0.08,
    lower,
    1:3 + 0.08,
    col = navy,
    lwd = 2
  )
  
  segments(
    upper,
    1:3 - 0.08,
    upper,
    1:3 + 0.08,
    col = navy,
    lwd = 2
  )
  
  points(
    estimates,
    1:3,
    pch = 21,
    bg = orange,
    col = "white",
    cex = 1.8
  )
  
  mtext(
    "95% confidence intervals | Three-predictor model",
    side = 3,
    line = 0.35,
    cex = 0.73,
    col = muted
  )
  
  mtext(
    "Leiden | Neighborhood residential energy and carbon, 2024",
    side = 3,
    outer = TRUE,
    line = 1,
    font = 2,
    cex = 1.3,
    col = navy
  )
  
  mtext(
    "Partial gas + grid-electricity estimates; district heat excluded. Ecological associations, not causal effects.",
    side = 1,
    outer = TRUE,
    line = 0.2,
    cex = 0.75,
    col = muted
  )
}

figure_path <- paste0(
  "outputs/figures/",
  "12_phase_4c_carbon_findings.png"
)

png(
  filename = figure_path,
  width = 3400,
  height = 1550,
  res = 240,
  bg = "white"
)

draw_findings_figure()

dev.off()

# Display the same figure in RStudio's Plots pane.
draw_findings_figure()

cat(
  "PLOT SAVED AND DISPLAYED:",
  figure_path,
  "\n"
)

# ------------------------------------------------------------
# 8. AUTOMATED RESEARCH FINDINGS
# ------------------------------------------------------------

r_household <- correlations$pearson_r[1]

m1_r2 <- summary(model_1)$r.squared
m3_r2 <- summary(model_3)$r.squared

m1_household <- coef(model_1)["household_size"]
m3_household <- coef(model_3)["household_size"]

m3_household_p <- summary(model_3)$coefficients[
  "household_size",
  "Pr(>|t|)"
]

interpret_household <- if (m3_household_p < 0.05) {
  paste0(
    "Household size retains a statistically detectable ",
    "conditional association in the adjusted model."
  )
} else {
  paste0(
    "The adjusted household-size coefficient is not ",
    "statistically distinguishable from zero at the ",
    "conventional 5% threshold."
  )
}

report <- c(
  "LEIDEN HOUSEHOLD ENERGY & CARBON",
  "PHASE 4C - FINAL FINDINGS AND INTERPRETATION",
  "Date: 2026-12-28",
  "",
  "A. RESEARCH FOCUS",
  "How do neighborhood demographics and housing",
  "characteristics relate to partial residential",
  "energy-related carbon estimates across Leiden?",
  "",
  "B. SAMPLE",
  paste("CBS neighborhoods:", nrow(leiden)),
  paste("Complete-case neighborhoods:", nrow(analysis)),
  "",
  "C. DESCRIPTIVE CARBON RESULTS",
  paste0(
    "Mean partial carbon: ",
    round(mean(analysis$carbon_t), 3),
    " t CO2e/dwelling/year"
  ),
  paste0(
    "Median partial carbon: ",
    round(median(analysis$carbon_t), 3),
    " t CO2e/dwelling/year"
  ),
  "",
  "D. HOUSEHOLD SIZE ASSOCIATION",
  paste0(
    "Unadjusted Pearson r: ",
    round(r_household, 4)
  ),
  paste0(
    "Unadjusted R-squared: ",
    round(m1_r2, 4)
  ),
  paste0(
    "Unadjusted household-size coefficient: ",
    round(m1_household, 4),
    " t CO2e/dwelling/year per additional person"
  ),
  "",
  "E. ADJUSTED CARBON MODEL",
  paste0(
    "Adjusted-model R-squared: ",
    round(m3_r2, 4)
  ),
  paste0(
    "Adjusted household-size coefficient: ",
    round(m3_household, 4)
  ),
  paste0(
    "Adjusted household-size p-value: ",
    signif(m3_household_p, 4)
  ),
  interpret_household,
  "",
  "F. MODEL COMPARISON",
  capture.output(
    print(model_comparison, row.names = FALSE)
  ),
  "",
  "G. CORRELATIONS",
  capture.output(
    print(correlations, row.names = FALSE)
  ),
  "",
  "H. ADJUSTED COEFFICIENTS",
  capture.output(
    print(
      coefficients[
        coefficients$model == "M3: + Solar adoption",
      ],
      row.names = FALSE
    )
  ),
  "",
  "I. INFLUENCE SENSITIVITY",
  capture.output(
    print(sensitivity, row.names = FALSE)
  ),
  "",
  "J. INTERPRETATION AND CAUTIONS",
  "The carbon indicator is partial, not total.",
  "Natural gas and grid electricity are included.",
  "Delivered district-heating emissions are excluded.",
  "The 18 reported district-heating observations",
  "do not establish coverage in unreported areas.",
  "A low partial estimate is not necessarily",
  "evidence of a low complete carbon footprint.",
  "Gross electricity delivery is not total use.",
  "Solar adoption may be related to housing type",
  "and other neighborhood characteristics.",
  "Household-size and dwelling denominators differ.",
  "No direct household-level behavior is observed.",
  "Neighborhood observations are ecological.",
  "Statistical associations are not causal.",
  "Spatial dependence and influential areas",
  "must be considered in interpretation.",
  "Carbon estimates are based on selected",
  "emission factors rather than measured emissions.",
  "Results should not be extrapolated to",
  "citywide or individual carbon footprints.",
  "",
  "K. PORTFOLIO POSITIONING",
  "This study demonstrates reproducible",
  "CBS/PDOK data integration, spatial analysis,",
  "carbon-factor calculations, regression",
  "diagnostics, cartographic communication,",
  "and transparent treatment of missing data.",
  "",
  "END OF PHASE 4C REPORT"
)

report_path <- paste0(
  "outputs/reports/",
  "phase_4c_final_findings.txt"
)

writeLines(report, report_path)

cat("\n")
cat(paste(report, collapse = "\n"))
cat("\n")

cat("\n=== PHASE 4C COMPLETE ===\n")
cat("=== PHASE 4C CONSOLE END ===\n")
