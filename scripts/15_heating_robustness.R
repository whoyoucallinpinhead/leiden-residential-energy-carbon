
# ============================================================
# LEIDEN HOUSEHOLD ENERGY & CARBON
# PHASE 4D - DISTRICT-HEATING ROBUSTNESS ANALYSIS
# File: scripts/15_heating_robustness.R
# ============================================================

cat("\n=== PHASE 4D CONSOLE START ===\n")

# ------------------------------------------------------------
# 1. PACKAGES AND DIRECTORIES
# ------------------------------------------------------------

required_packages <- c("sf", "dplyr")

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0) {
  stop(
    "Missing packages: ",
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
# 2. LOAD VERIFIED SPATIAL DATA
# ------------------------------------------------------------

data_path <- paste0(
  "data/processed/",
  "leiden_2024_carbon_demographics.gpkg"
)

layer_name <- "leiden_carbon_demographics_2024"

if (!file.exists(data_path)) {
  stop("Missing GeoPackage: ", data_path)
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
    "Missing required columns: ",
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

stopifnot(
  nrow(leiden) == 54,
  nrow(analysis) == 53
)

# ------------------------------------------------------------
# 3. CLASSIFY HEATING DATA AVAILABILITY
# ------------------------------------------------------------

analysis <- analysis |>
  dplyr::mutate(
    heating_group = dplyr::case_when(
      !is.finite(district_heat_share) ~
        "Not reported",
      district_heat_share < 20 ~
        "Reported: below 20%",
      district_heat_share >= 20 &
        district_heat_share < 80 ~
        "Reported: 20-79%",
      district_heat_share >= 80 ~
        "Reported: 80%+"
    )
  )

heating_group_order <- c(
  "Not reported",
  "Reported: below 20%",
  "Reported: 20-79%",
  "Reported: 80%+"
)

analysis$heating_group <- factor(
  analysis$heating_group,
  levels = heating_group_order
)

coverage <- analysis |>
  dplyr::group_by(heating_group, .drop = FALSE) |>
  dplyr::summarise(
    neighborhoods = dplyr::n(),
    mean_household_size = if (
      all(is.na(household_size))
    ) NA_real_ else mean(household_size, na.rm = TRUE),
    mean_carbon_t = if (
      all(is.na(carbon_t))
    ) NA_real_ else mean(carbon_t, na.rm = TRUE),
    .groups = "drop"
  )

write.csv(
  coverage,
  "outputs/tables/phase_4d_heating_coverage.csv",
  row.names = FALSE
)

# ------------------------------------------------------------
# 4. ROBUSTNESS MODEL FUNCTION
# ------------------------------------------------------------

model_formula <- carbon_t ~
  household_size +
  multifamily_share +
  solar_share

fit_model <- function(data, label) {
  
  if (nrow(data) < 8) {
    return(
      data.frame(
        sample = label,
        n = nrow(data),
        household_coef = NA_real_,
        conf_low = NA_real_,
        conf_high = NA_real_,
        p_value = NA_real_,
        r_squared = NA_real_,
        status = "Too few observations"
      )
    )
  }
  
  model <- tryCatch(
    lm(model_formula, data = data),
    error = function(e) NULL
  )
  
  if (is.null(model) ||
      model$rank < length(coef(model))) {
    return(
      data.frame(
        sample = label,
        n = nrow(data),
        household_coef = NA_real_,
        conf_low = NA_real_,
        conf_high = NA_real_,
        p_value = NA_real_,
        r_squared = NA_real_,
        status = "Model not estimable"
      )
    )
  }
  
  tab <- summary(model)$coefficients
  
  if (!"household_size" %in% rownames(tab)) {
    return(
      data.frame(
        sample = label,
        n = nrow(data),
        household_coef = NA_real_,
        conf_low = NA_real_,
        conf_high = NA_real_,
        p_value = NA_real_,
        r_squared = NA_real_,
        status = "Coefficient unavailable"
      )
    )
  }
  
  ci <- confint(model, "household_size")
  
  data.frame(
    sample = label,
    n = nrow(data),
    household_coef = unname(
      coef(model)["household_size"]
    ),
    conf_low = ci[1],
    conf_high = ci[2],
    p_value = tab[
      "household_size",
      "Pr(>|t|)"
    ],
    r_squared = summary(model)$r.squared,
    status = "Estimated"
  )
}

# ------------------------------------------------------------
# 5. DEFINE COMPARISON SAMPLES
# ------------------------------------------------------------

sample_all <- analysis

sample_unreported <- analysis |>
  dplyr::filter(!is.finite(district_heat_share))

sample_reported <- analysis |>
  dplyr::filter(is.finite(district_heat_share))

sample_below_80 <- analysis |>
  dplyr::filter(
    is.finite(district_heat_share),
    district_heat_share < 80
  )

sample_below_20 <- analysis |>
  dplyr::filter(
    is.finite(district_heat_share),
    district_heat_share < 20
  )

robustness <- dplyr::bind_rows(
  fit_model(
    sample_all,
    "All complete cases"
  ),
  fit_model(
    sample_unreported,
    "Heating share unreported"
  ),
  fit_model(
    sample_reported,
    "Heating share reported"
  ),
  fit_model(
    sample_below_80,
    "Reported below 80%"
  ),
  fit_model(
    sample_below_20,
    "Reported below 20%"
  )
)

write.csv(
  robustness,
  "outputs/tables/phase_4d_robustness_models.csv",
  row.names = FALSE
)

# ------------------------------------------------------------
# 6. COMPARE REPORTED VS UNREPORTED AREAS
# ------------------------------------------------------------

reporting_comparison <- analysis |>
  dplyr::mutate(
    reporting_status = ifelse(
      is.finite(district_heat_share),
      "Reported",
      "Not reported"
    )
  ) |>
  dplyr::group_by(reporting_status) |>
  dplyr::summarise(
    neighborhoods = dplyr::n(),
    mean_household_size = mean(household_size),
    mean_multifamily_pct = mean(multifamily_share),
    mean_solar_pct = mean(solar_share),
    mean_partial_carbon_t = mean(carbon_t),
    .groups = "drop"
  )

write.csv(
  reporting_comparison,
  "outputs/tables/phase_4d_reporting_comparison.csv",
  row.names = FALSE
)

# ------------------------------------------------------------
# 7. PUBLICATION-QUALITY ROBUSTNESS FIGURE
# ------------------------------------------------------------

navy <- "#17324D"
teal <- "#168B8B"
orange <- "#D85A40"
muted <- "#5B6875"
grey <- "#D8DEE4"

draw_robustness_figure <- function() {
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par), add = TRUE)
  
  par(
    mfrow = c(1, 2),
    mar = c(5.5, 5.4, 4.2, 1.5),
    oma = c(2, 1, 3, 1),
    family = "sans"
  )
  
  # PANEL A: household-size coefficients
  
  plotted <- robustness[
    is.finite(robustness$household_coef) &
      is.finite(robustness$conf_low) &
      is.finite(robustness$conf_high),
  ]
  
  if (nrow(plotted) > 0) {
    
    y <- rev(seq_len(nrow(plotted)))
    
    limits <- range(
      c(
        plotted$conf_low,
        plotted$conf_high,
        0
      ),
      finite = TRUE
    )
    
    padding <- max(diff(limits) * 0.12, 0.15)
    
    plot(
      NA,
      xlim = limits + c(-padding, padding),
      ylim = c(0.5, nrow(plotted) + 0.5),
      yaxt = "n",
      xlab = "Household-size coefficient\n(t CO2e/dwelling/year)",
      ylab = "",
      main = "A | Heating sensitivity",
      cex.main = 1.1,
      col.main = navy,
      col.lab = navy
    )
    
    axis(
      2,
      at = y,
      labels = paste0(
        plotted$sample,
        " (n=",
        plotted$n,
        ")"
      ),
      las = 1,
      tick = FALSE,
      cex.axis = 0.65
    )
    
    abline(
      v = 0,
      col = muted,
      lty = 2,
      lwd = 1.5
    )
    
    segments(
      plotted$conf_low,
      y,
      plotted$conf_high,
      y,
      lwd = 2,
      col = navy
    )
    
    points(
      plotted$household_coef,
      y,
      pch = 21,
      bg = orange,
      col = "white",
      cex = 1.7
    )
    
    mtext(
      "95% confidence intervals",
      side = 3,
      line = 0.3,
      cex = 0.72,
      col = muted
    )
    
  } else {
    plot.new()
    title("A | No estimable models")
  }
  
  # PANEL B: heating coverage and partial carbon
  
  group_counts <- table(
    analysis$heating_group
  )
  
  group_means <- tapply(
    analysis$carbon_t,
    analysis$heating_group,
    mean
  )
  
  group_means <- group_means[
    heating_group_order
  ]
  
  group_counts <- group_counts[
    heating_group_order
  ]
  
  colors <- c(
    grey,
    "#8CCDC5",
    teal,
    navy
  )
  
  bar_positions <- barplot(
    height = replace(
      group_means,
      is.na(group_means),
      0
    ),
    col = colors,
    border = NA,
    names.arg = c(
      "Not\nreported",
      "Below\n20%",
      "20-79%",
      "80%+"
    ),
    ylim = c(
      0,
      max(group_means, na.rm = TRUE) * 1.2
    ),
    ylab = "Mean partial CO2e\n(t/dwelling/year)",
    main = "B | Heating and partial carbon",
    cex.main = 1.1,
    col.main = navy,
    col.lab = navy
  )
  
  text(
    bar_positions,
    replace(
      group_means,
      is.na(group_means),
      0
    ) + 0.08,
    labels = paste0(
      "n=",
      as.integer(group_counts)
    ),
    cex = 0.75,
    col = muted
  )
  
  mtext(
    "Means across neighborhoods; not population-weighted",
    side = 3,
    line = 0.3,
    cex = 0.68,
    col = muted
  )
  
  mtext(
    "Leiden | District-heating robustness analysis, 2024",
    side = 3,
    outer = TRUE,
    line = 1,
    font = 2,
    cex = 1.3,
    col = navy
  )
  
  mtext(
    "District-heating emissions excluded. Unreported heating share is unknown, not zero.",
    side = 1,
    outer = TRUE,
    line = 0.4,
    cex = 0.77,
    col = muted
  )
}

figure_path <- paste0(
  "outputs/figures/",
  "13_phase_4d_heating_robustness.png"
)

png(
  figure_path,
  width = 3500,
  height = 1600,
  res = 240,
  bg = "white"
)

draw_robustness_figure()

dev.off()

# Display immediately in RStudio's Plots pane.
draw_robustness_figure()

cat(
  "PLOT SAVED AND DISPLAYED:",
  figure_path,
  "\n"
)

# ------------------------------------------------------------
# 8. WRITE DIAGNOSTIC REPORT
# ------------------------------------------------------------

report <- c(
  "LEIDEN HOUSEHOLD ENERGY & CARBON",
  "PHASE 4D - DISTRICT-HEATING ROBUSTNESS",
  "Date: 2026-12-28",
  "",
  "A. SAMPLE",
  paste("Total neighborhoods:", nrow(leiden)),
  paste("Complete-case neighborhoods:", nrow(analysis)),
  "",
  "B. HEATING COVERAGE",
  capture.output(
    print(coverage, row.names = FALSE)
  ),
  "",
  "C. ROBUSTNESS MODELS",
  capture.output(
    print(robustness, row.names = FALSE)
  ),
  "",
  "D. REPORTED VS UNREPORTED COMPARISON",
  capture.output(
    print(reporting_comparison, row.names = FALSE)
  ),
  "",
  "E. INTERPRETATION",
  "The dependent variable is a partial",
  "gas-plus-grid-electricity carbon estimate.",
  "Delivered district-heating emissions are excluded.",
  "An unreported heating percentage does not",
  "mean a zero district-heating share.",
  "Subsample coefficients are observational.",
  "Small subsamples may be unstable or",
  "insufficient for adjusted regression.",
  "Comparisons across subsamples can reflect",
  "different neighborhood characteristics.",
  "Model coefficients do not establish causality.",
  "Neighborhood averages are not household records.",
  "",
  "F. DECISION RULE",
  "Assess whether the household-size coefficient",
  "remains similar in sign and magnitude across",
  "adequately sized comparison samples.",
  "Do not interpret non-estimable samples as",
  "evidence supporting or refuting the relationship.",
  "If coefficients differ substantially, present",
  "the demographic relationship as conditional",
  "and sensitive to heating-system coverage.",
  "",
  "END OF PHASE 4D REPORT"
)

report_path <- paste0(
  "outputs/reports/",
  "phase_4d_heating_robustness.txt"
)

writeLines(
  report,
  report_path
)

cat("\n")
cat(paste(report, collapse = "\n"))
cat("\n")

cat("\n=== PHASE 4D COMPLETE ===\n")
cat("=== PHASE 4D CONSOLE END ===\n")
