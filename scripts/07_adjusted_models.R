
# ============================================================
# LEIDEN HOUSEHOLD ENERGY PARADOX
# PHASE 2B - Adjusted regression models and visualizations
# Script: scripts/07_adjusted_models.R
# ============================================================

cat("\n=== PHASE 2B CONSOLE START ===\n")

# 1. Packages and directories -------------------------------

library(dplyr)
library(readr)

dir.create("outputs/figures", recursive = TRUE,
           showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE,
           showWarnings = FALSE)
dir.create("outputs/reports", recursive = TRUE,
           showWarnings = FALSE)
dir.create("data/processed", recursive = TRUE,
           showWarnings = FALSE)

# 2. Load existing CBS data ---------------------------------

data <- readr::read_csv(
  "data/processed/leiden_2024_analytical.csv",
  show_col_types = FALSE
)

raw_demog <- readr::read_csv(
  "data/raw/cbs/leiden_demographics_2024_long.csv",
  show_col_types = FALSE
)

stopifnot(
  nrow(data) == 54,
  !anyDuplicated(data$WijkenEnBuurten)
)

# 3. Extract neighborhood income ----------------------------

# CBS measure M000224:
# Average income per resident, in thousands of euros.

income <- raw_demog |>
  dplyr::filter(Measure == "M000224") |>
  dplyr::select(
    WijkenEnBuurten,
    income_thousand_eur = Value
  )

if (anyDuplicated(income$WijkenEnBuurten)) {
  stop("Duplicate income observations.")
}

data <- data |>
  dplyr::left_join(
    income,
    by = "WijkenEnBuurten",
    relationship = "one-to-one"
  )

# 4. Define a common analytical sample ----------------------

required <- c(
  "average_household_size",
  "electricity_kwh_dwelling",
  "multifamily_pct",
  "solar_homes_pct"
)

analysis <- data |>
  dplyr::filter(
    dplyr::if_all(
      dplyr::all_of(required),
      ~ is.finite(.x)
    ),
    average_household_size > 0,
    electricity_kwh_dwelling >= 0,
    multifamily_pct >= 0,
    multifamily_pct <= 100,
    solar_homes_pct >= 0,
    solar_homes_pct <= 100
  )

if (nrow(analysis) < 30) {
  stop("Fewer than 30 usable neighborhoods.")
}

readr::write_csv(
  analysis,
  "data/processed/leiden_2024_adjusted_sample.csv"
)

cat("Usable neighborhoods:", nrow(analysis), "\n")

# 5. Fit three main regression models -----------------------

m1 <- lm(
  electricity_kwh_dwelling ~
    average_household_size,
  data = analysis
)

m2 <- lm(
  electricity_kwh_dwelling ~
    average_household_size +
    multifamily_pct,
  data = analysis
)

m3 <- lm(
  electricity_kwh_dwelling ~
    average_household_size +
    multifamily_pct +
    solar_homes_pct,
  data = analysis
)

models <- list(
  "M1: Household size" = m1,
  "M2: + Housing type" = m2,
  "M3: + Solar adoption" = m3
)

# 6. Optional income sensitivity model ----------------------

income_n <- sum(
  is.finite(analysis$income_thousand_eur)
)

income_model <- NULL

income_note <- paste(
  "Not fitted: fewer than 40 neighborhoods",
  "with valid income observations."
)

if (income_n >= 40) {
  
  income_sample <- analysis |>
    dplyr::filter(
      is.finite(income_thousand_eur)
    )
  
  income_model <- lm(
    electricity_kwh_dwelling ~
      average_household_size +
      multifamily_pct +
      solar_homes_pct +
      income_thousand_eur,
    data = income_sample
  )
  
  income_note <- paste(
    "Income model fitted on",
    nrow(income_sample),
    "neighborhoods.",
    "Its sample may differ from M1-M3."
  )
}

cat("Valid income observations:", income_n, "\n")

# 7. Model comparison table ---------------------------------

model_stats <- function(model, label) {
  
  s <- summary(model)
  
  data.frame(
    model = label,
    n = nobs(model),
    r_squared = s$r.squared,
    adjusted_r_squared = s$adj.r.squared,
    residual_sd = s$sigma,
    AIC = AIC(model)
  )
}

comparison <- dplyr::bind_rows(
  lapply(
    names(models),
    function(nm) {
      model_stats(models[[nm]], nm)
    }
  )
)

if (!is.null(income_model)) {
  
  comparison <- dplyr::bind_rows(
    comparison,
    model_stats(
      income_model,
      "M4: + Income (sensitivity)"
    )
  )
}

readr::write_csv(
  comparison,
  "outputs/tables/phase_2b_model_comparison.csv"
)

# 8. Regression coefficient table ---------------------------

extract_coefficients <- function(model, label) {
  
  s <- summary(model)$coefficients
  ci <- confint(model)
  
  data.frame(
    model = label,
    term = rownames(s),
    estimate = s[, 1],
    std_error = s[, 2],
    p_value = s[, 4],
    conf_low = ci[, 1],
    conf_high = ci[, 2],
    row.names = NULL
  )
}

coefficients <- dplyr::bind_rows(
  lapply(
    names(models),
    function(nm) {
      extract_coefficients(models[[nm]], nm)
    }
  )
)

if (!is.null(income_model)) {
  
  coefficients <- dplyr::bind_rows(
    coefficients,
    extract_coefficients(
      income_model,
      "M4: + Income (sensitivity)"
    )
  )
}

readr::write_csv(
  coefficients,
  "outputs/tables/phase_2b_coefficients.csv"
)

# 9. Predictor correlations and VIF -------------------------

predictors <- analysis |>
  dplyr::select(
    average_household_size,
    multifamily_pct,
    solar_homes_pct
  )

cor_matrix <- cor(predictors)

vif_manual <- function(model) {
  
  x <- model.matrix(model)[, -1, drop = FALSE]
  
  if (ncol(x) == 1) {
    return(
      setNames(1, colnames(x))
    )
  }
  
  values <- vapply(
    seq_len(ncol(x)),
    function(j) {
      
      auxiliary <- lm(
        x[, j] ~ x[, -j, drop = FALSE]
      )
      
      r2 <- summary(auxiliary)$r.squared
      
      1 / (1 - r2)
    },
    numeric(1)
  )
  
  names(values) <- colnames(x)
  
  values
}

vif_values <- vif_manual(m3)

vif_table <- data.frame(
  predictor = names(vif_values),
  VIF = as.numeric(vif_values)
)

readr::write_csv(
  vif_table,
  "outputs/tables/phase_2b_vif.csv"
)

# 10. Influence diagnostics ---------------------------------

influence <- analysis |>
  dplyr::mutate(
    fitted = as.numeric(fitted(m3)),
    residual = as.numeric(residuals(m3)),
    standardized_residual = as.numeric(rstandard(m3)),
    cooks_distance = as.numeric(cooks.distance(m3))
  ) |>
  dplyr::arrange(
    dplyr::desc(cooks_distance)
  )

# Corrected: no nonexistent st_drop_dummy() function.

readr::write_csv(
  influence,
  "outputs/tables/phase_2b_influence.csv"
)

# 11. Influence sensitivity ---------------------------------

top_code <- influence$WijkenEnBuurten[1]

sensitivity_data <- analysis |>
  dplyr::filter(
    WijkenEnBuurten != top_code
  )

m3_without_top <- lm(
  electricity_kwh_dwelling ~
    average_household_size +
    multifamily_pct +
    solar_homes_pct,
  data = sensitivity_data
)

# 12. FIGURE 1: Coefficient comparison ----------------------

coef_data <- coefficients |>
  dplyr::filter(
    term == "average_household_size",
    model %in% names(models)
  )

png(
  "outputs/figures/04_adjusted_coefficients.png",
  width = 2200,
  height = 1500,
  res = 250
)

par(
  mar = c(5, 11, 4, 2)
)

ypos <- rev(seq_len(nrow(coef_data)))

plot(
  coef_data$estimate,
  ypos,
  xlim = range(
    c(
      coef_data$conf_low,
      coef_data$conf_high,
      0
    )
  ),
  ylim = c(0.5, nrow(coef_data) + 0.5),
  yaxt = "n",
  pch = 19,
  cex = 1.5,
  col = "#237F79",
  xlab = paste(
    "kWh per dwelling per additional",
    "person in average household size"
  ),
  ylab = "",
  main = "Household-size coefficient across models"
)

axis(
  2,
  at = ypos,
  labels = coef_data$model,
  las = 1
)

abline(
  v = 0,
  lty = 2,
  col = "grey50"
)

segments(
  coef_data$conf_low,
  ypos,
  coef_data$conf_high,
  ypos,
  lwd = 3,
  col = "#237F79"
)

points(
  coef_data$estimate,
  ypos,
  pch = 19,
  cex = 1.5,
  col = "#237F79"
)

dev.off()

cat("FIGURE SAVED: 04_adjusted_coefficients.png\n")

# 13. FIGURE 2: Adjusted relationship -----------------------

# Added-variable plot:
# Residualize household size and electricity delivery
# against multifamily share and solar adoption.

x_resid <- residuals(
  lm(
    average_household_size ~
      multifamily_pct +
      solar_homes_pct,
    data = analysis
  )
)

y_resid <- residuals(
  lm(
    electricity_kwh_dwelling ~
      multifamily_pct +
      solar_homes_pct,
    data = analysis
  )
)

png(
  "outputs/figures/05_adjusted_relationship.png",
  width = 2200,
  height = 1600,
  res = 250
)

par(
  mar = c(5.5, 5.5, 4.5, 2)
)

plot(
  x_resid,
  y_resid,
  pch = 21,
  bg = "#237F79",
  col = "white",
  cex = 1.5,
  xlab = "Adjusted household size (residual persons)",
  ylab = "Adjusted electricity delivery (kWh/dwelling)",
  main = "Household size after housing and solar adjustment"
)

grid(
  col = "grey90"
)

points(
  x_resid,
  y_resid,
  pch = 21,
  bg = "#237F79",
  col = "white",
  cex = 1.5
)

abline(
  lm(y_resid ~ x_resid),
  col = "#D85B42",
  lwd = 3
)

abline(
  h = 0,
  v = 0,
  col = "grey60",
  lty = 3
)

dev.off()

cat("FIGURE SAVED: 05_adjusted_relationship.png\n")

# 14. FIGURE 3: Residual diagnostics ------------------------

png(
  "outputs/figures/06_model_influence.png",
  width = 2200,
  height = 1600,
  res = 250
)

par(
  mar = c(5.5, 5.5, 4.5, 2)
)

plot(
  fitted(m3),
  rstandard(m3),
  pch = 21,
  bg = "#237F79",
  col = "white",
  cex = 1.5,
  xlab = "Predicted electricity delivery (kWh/dwelling)",
  ylab = "Standardized residual",
  main = "Adjusted model: residual diagnostics"
)

abline(
  h = 0,
  lty = 2,
  col = "grey50"
)

abline(
  h = c(-2, 2),
  lty = 3,
  col = "#D85B42"
)

top_idx <- which.max(
  cooks.distance(m3)
)

text(
  fitted(m3)[top_idx],
  rstandard(m3)[top_idx],
  labels = analysis$WijkenEnBuurten[top_idx],
  pos = 4,
  cex = 0.75
)

dev.off()

cat("FIGURE SAVED: 06_model_influence.png\n")

# 15. FIGURE 4: Predictor correlation heatmap ---------------

labels <- c(
  "Household size",
  "Multifamily %",
  "Solar homes %"
)

png(
  "outputs/figures/07_predictor_correlations.png",
  width = 1800,
  height = 1600,
  res = 250
)

par(
  mar = c(8, 9, 4, 2)
)

image(
  x = 1:3,
  y = 1:3,
  z = cor_matrix,
  col = colorRampPalette(
    c("#B45F56", "white", "#237F79")
  )(101),
  zlim = c(-1, 1),
  xaxt = "n",
  yaxt = "n",
  xlab = "",
  ylab = "",
  main = "Correlations among model predictors"
)

axis(
  1,
  at = 1:3,
  labels = labels,
  las = 2
)

axis(
  2,
  at = 1:3,
  labels = labels,
  las = 1
)

for (i in 1:3) {
  for (j in 1:3) {
    text(
      i,
      j,
      labels = sprintf(
        "%.2f",
        cor_matrix[i, j]
      ),
      cex = 1.2
    )
  }
}

dev.off()

cat("FIGURE SAVED: 07_predictor_correlations.png\n")

# 16. Save diagnostic report --------------------------------

report <- c(
  "LEIDEN HOUSEHOLD ENERGY PARADOX",
  "PHASE 2B - ADJUSTED REGRESSION ANALYSIS",
  paste("Date:", Sys.Date()),
  "",
  "A. SAMPLE",
  paste("Neighborhoods:", nrow(analysis)),
  paste("Valid income observations:", income_n),
  "",
  "B. MODEL COMPARISON",
  capture.output(
    print(
      comparison,
      row.names = FALSE,
      digits = 4
    )
  ),
  "",
  "C. MODEL COEFFICIENTS",
  capture.output(
    print(
      coefficients,
      row.names = FALSE,
      digits = 4
    )
  ),
  "",
  "D. VIF DIAGNOSTICS",
  capture.output(
    print(vif_values)
  ),
  "",
  "E. INFLUENCE SENSITIVITY",
  paste(
    "Most influential neighborhood:",
    top_code
  ),
  paste(
    "Full M3 household-size coefficient:",
    round(
      coef(m3)["average_household_size"],
      3
    )
  ),
  paste(
    "Without highest-influence neighborhood:",
    round(
      coef(m3_without_top)["average_household_size"],
      3
    )
  ),
  "",
  "F. INCOME MODEL",
  income_note,
  "",
  "G. INTERPRETATION LIMITS",
  "Observational neighborhood-level associations only.",
  "Outcome: grid electricity delivered per dwelling.",
  "Solar generation may affect electricity delivery.",
  "Income model may use a different sample.",
  "Model coefficients do not establish causation.",
  "Spatial autocorrelation has not yet been tested.",
  "Per-resident energy savings are not established.",
  "",
  "END OF PHASE 2B REPORT"
)

writeLines(
  report,
  "outputs/reports/phase_2b_diagnostics.txt"
)

# 17. Completion --------------------------------------------

cat("\n=== PHASE 2B COMPLETE ===\n")
cat("=== PHASE 2B CONSOLE END ===\n")
