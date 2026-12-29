
# ============================================================
# LEIDEN HOUSEHOLD ENERGY PARADOX
# PHASE 2A - Household size and electricity relationships
# ============================================================

cat("\n=== PHASE 2A CONSOLE START ===\n")

library(dplyr)
library(readr)

dir.create("outputs/figures", recursive = TRUE,
           showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE,
           showWarnings = FALSE)
dir.create("outputs/reports", recursive = TRUE,
           showWarnings = FALSE)

# 1. Read the validated analytical dataset -----------------

data <- readr::read_csv(
  "data/processed/leiden_2024_analytical.csv",
  show_col_types = FALSE
)

stopifnot(
  nrow(data) == 54,
  !anyDuplicated(data$WijkenEnBuurten)
)

# 2. Create analysis sample --------------------------------

analysis <- data |>
  filter(
    valid_core,
    !is.na(single_household_pct),
    !is.na(multifamily_pct),
    !is.na(solar_homes_pct)
  ) |>
  mutate(
    electricity_per_resident_proxy =
      electricity_kwh_dwelling / average_household_size
  )

# IMPORTANT:
# This is a neighborhood-level proxy, NOT observed
# electricity consumption per resident.
# CBS average electricity delivery is per dwelling.
# Average household size is a separate CBS statistic.

if (nrow(analysis) < 20) {
  stop("Too few complete observations for this analysis.")
}

readr::write_csv(
  analysis,
  "data/processed/leiden_2024_analysis_sample.csv"
)

cat("Analysis sample:", nrow(analysis), "neighborhoods\n")

# 3. Correlations ------------------------------------------

correlation_test <- function(x, y, label) {
  
  complete <- complete.cases(x, y)
  x <- x[complete]
  y <- y[complete]
  
  if (length(x) < 4 ||
      sd(x) == 0 ||
      sd(y) == 0) {
    return(data.frame(
      relationship = label,
      n = length(x),
      pearson_r = NA_real_,
      spearman_rho = NA_real_,
      pearson_p = NA_real_
    ))
  }
  
  pearson <- cor.test(x, y, method = "pearson")
  
  data.frame(
    relationship = label,
    n = length(x),
    pearson_r = unname(pearson$estimate),
    spearman_rho = unname(
      cor(x, y, method = "spearman")
    ),
    pearson_p = pearson$p.value
  )
}

correlations <- bind_rows(
  correlation_test(
    analysis$average_household_size,
    analysis$electricity_kwh_dwelling,
    "Household size vs electricity per dwelling"
  ),
  correlation_test(
    analysis$average_household_size,
    analysis$electricity_per_resident_proxy,
    "Household size vs per-resident proxy"
  ),
  correlation_test(
    analysis$single_household_pct,
    analysis$electricity_kwh_dwelling,
    "Single-person share vs electricity per dwelling"
  ),
  correlation_test(
    analysis$single_household_pct,
    analysis$electricity_per_resident_proxy,
    "Single-person share vs per-resident proxy"
  )
)

readr::write_csv(
  correlations,
  "outputs/tables/phase_2a_correlations.csv"
)

# 4. Reusable plotting function ----------------------------

plot_scatter <- function(
    x, y, x_label, y_label, title, filename,
    draw_regression = TRUE
) {
  
  png(
    filename,
    width = 2200,
    height = 1600,
    res = 250
  )
  
  par(
    mar = c(5.5, 5.5, 4.5, 2),
    family = "sans"
  )
  
  plot(
    x, y,
    pch = 21,
    bg = "#398C84",
    col = "white",
    cex = 1.5,
    xlab = x_label,
    ylab = y_label,
    main = title,
    cex.main = 1.2,
    cex.lab = 1.05
  )
  
  grid(col = "#E6E6E6")
  
  points(
    x, y,
    pch = 21,
    bg = "#398C84",
    col = "white",
    cex = 1.5
  )
  
  if (draw_regression) {
    fit <- lm(y ~ x)
    abline(
      fit,
      col = "#D85B42",
      lwd = 2.5
    )
  }
  
  legend(
    "topright",
    legend = paste0(
      "n = ", length(x),
      " | Pearson r = ",
      round(cor(x, y), 3)
    ),
    bty = "n",
    cex = 0.9
  )
  
  dev.off()
  
  cat("FIGURE SAVED:", filename, "\n")
}

# 5. Plot A: Electricity per dwelling ----------------------

plot_scatter(
  analysis$average_household_size,
  analysis$electricity_kwh_dwelling,
  "Average household size (persons)",
  "Annual grid electricity delivery (kWh/dwelling)",
  "Household size and electricity delivery",
  "outputs/figures/01_household_size_vs_electricity.png"
)

# 6. Plot B: Per-resident proxy -----------------------------

plot_scatter(
  analysis$average_household_size,
  analysis$electricity_per_resident_proxy,
  "Average household size (persons)",
  "Electricity per-resident proxy (kWh)",
  "Household size and per-resident electricity proxy",
  "outputs/figures/02_household_size_vs_per_resident_proxy.png"
)

# 7. Plot C: One-person household share --------------------

plot_scatter(
  analysis$single_household_pct,
  analysis$electricity_kwh_dwelling,
  "One-person households (% of households)",
  "Annual grid electricity delivery (kWh/dwelling)",
  "Single-person households and electricity delivery",
  "outputs/figures/03_single_households_vs_electricity.png"
)

# 8. Identify influential neighborhoods --------------------

fit <- lm(
  electricity_kwh_dwelling ~ average_household_size,
  data = analysis
)

analysis$standardized_residual <- rstandard(fit)
analysis$cooks_distance <- cooks.distance(fit)

influential <- analysis |>
  arrange(desc(cooks_distance)) |>
  select(
    WijkenEnBuurten,
    average_household_size,
    electricity_kwh_dwelling,
    standardized_residual,
    cooks_distance
  ) |>
  head(10)

readr::write_csv(
  influential,
  "outputs/tables/phase_2a_influential_neighborhoods.csv"
)

# 9. Sensitivity check: exclude top influence --------------

top_code <- influential$WijkenEnBuurten[1]

sensitivity <- analysis |>
  filter(WijkenEnBuurten != top_code)

r_full <- cor(
  analysis$average_household_size,
  analysis$electricity_kwh_dwelling
)

r_without_top <- cor(
  sensitivity$average_household_size,
  sensitivity$electricity_kwh_dwelling
)

# 10. Generate report ---------------------------------------

report <- c(
  "LEIDEN HOUSEHOLD ENERGY PARADOX",
  "PHASE 2A - EXPLORATORY STATISTICS",
  paste("Date:", Sys.Date()),
  "",
  "A. SAMPLE",
  paste("Total CBS neighborhoods:", nrow(data)),
  paste("Complete-case analysis sample:", nrow(analysis)),
  "",
  "B. CORRELATIONS",
  capture.output(
    print(
      correlations,
      row.names = FALSE,
      digits = 4
    )
  ),
  "",
  "C. ELECTRICITY PER DWELLING MODEL",
  capture.output(summary(fit)),
  "",
  "D. MOST INFLUENTIAL NEIGHBORHOODS",
  capture.output(
    print(influential, n = Inf, width = Inf)
  ),
  "",
  "E. INFLUENCE SENSITIVITY",
  paste("Highest-influence code:", top_code),
  paste("Full-sample Pearson r:", round(r_full, 4)),
  paste(
    "Pearson r without highest-influence area:",
    round(r_without_top, 4)
  ),
  "",
  "F. INTERPRETATION WARNINGS",
  "These are ecological neighborhood-level associations.",
  "Electricity delivery is not total electricity use.",
  "The per-resident proxy is NOT directly measured.",
  "Dividing by household size mechanically links the",
  "proxy outcome to its household-size predictor.",
  "A negative proxy relationship alone cannot establish",
  "a genuine household economies-of-scale effect.",
  "Neighborhoods are not statistically independent",
  "in the same way as randomly sampled households.",
  "P-values are descriptive and should be interpreted",
  "cautiously given spatial dependence.",
  "Models do not establish causation.",
  "",
  "END OF PHASE 2A REPORT"
)

writeLines(
  report,
  "outputs/reports/phase_2a_diagnostics.txt"
)

cat("\n=== PHASE 2A COMPLETE ===\n")
cat("=== PHASE 2A CONSOLE END ===\n")
