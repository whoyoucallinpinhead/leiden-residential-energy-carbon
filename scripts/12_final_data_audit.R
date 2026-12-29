
# ============================================================
# LEIDEN HOUSEHOLD ENERGY & CARBON
# PHASE 4A - FINAL DATA AND METHODOLOGY AUDIT
# File: scripts/12_final_data_audit.R
# ============================================================

cat("\n=== PHASE 4A CONSOLE START ===\n")

# 1. Packages and folders -----------------------------------

required_packages <- c("sf", "dplyr", "readr")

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
    "Install these packages first: ",
    paste(missing_packages, collapse = ", ")
  )
}

dir.create(
  "outputs/reports",
  recursive = TRUE,
  showWarnings = FALSE
)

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

# 2. Load the existing project data -------------------------

spatial_file <- paste0(
  "data/processed/",
  "leiden_2024_carbon_demographics.gpkg"
)

carbon_file <- paste0(
  "data/processed/",
  "leiden_2024_partial_carbon.csv"
)

if (!file.exists(spatial_file)) {
  stop("Missing spatial file: ", spatial_file)
}

if (!file.exists(carbon_file)) {
  stop("Missing carbon file: ", carbon_file)
}

spatial <- sf::st_read(
  spatial_file,
  layer = "leiden_carbon_demographics_2024",
  quiet = TRUE
)

carbon <- readr::read_csv(
  carbon_file,
  show_col_types = FALSE
)

data <- sf::st_drop_geometry(spatial)

# 3. Confirm required variables -----------------------------

required_fields <- c(
  "WijkenEnBuurten",
  "population",
  "households",
  "housing_stock",
  "average_household_size",
  "gas_m3_dwelling",
  "electricity_kwh_dwelling",
  "district_heating_homes_pct",
  "partial_co2e_kg_per_dwelling",
  "gas_co2e_kg_per_dwelling",
  "grid_co2e_kg_per_dwelling"
)

missing_fields <- setdiff(
  required_fields,
  names(data)
)

if (length(missing_fields) > 0) {
  stop(
    "Missing required columns: ",
    paste(missing_fields, collapse = ", "),
    "\nSend me this error before changing the script."
  )
}

if (nrow(data) != 54) {
  stop("Expected 54 neighborhoods.")
}

if (anyDuplicated(data$WijkenEnBuurten)) {
  stop("Duplicate neighborhood codes detected.")
}

# 4. Carbon arithmetic validation ---------------------------

# Factors used in Phase 3A.
gas_factor <- 2.134
electricity_factor <- 0.328

data$expected_gas_kg <-
  data$gas_m3_dwelling * gas_factor

data$expected_grid_kg <-
  data$electricity_kwh_dwelling *
  electricity_factor

data$expected_partial_kg <-
  data$expected_gas_kg +
  data$expected_grid_kg

data$gas_difference_kg <-
  data$gas_co2e_kg_per_dwelling -
  data$expected_gas_kg

data$grid_difference_kg <-
  data$grid_co2e_kg_per_dwelling -
  data$expected_grid_kg

data$partial_difference_kg <-
  data$partial_co2e_kg_per_dwelling -
  data$expected_partial_kg

safe_max_abs <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  max(abs(x))
}

gas_error <- safe_max_abs(data$gas_difference_kg)
grid_error <- safe_max_abs(data$grid_difference_kg)
partial_error <- safe_max_abs(
  data$partial_difference_kg
)

# A tolerance accommodates rounding in source values.
arithmetic_tolerance <- 10

arithmetic_pass <- all(
  is.finite(c(
    gas_error,
    grid_error,
    partial_error
  ))
) &&
  max(
    gas_error,
    grid_error,
    partial_error
  ) <= arithmetic_tolerance

# 5. Population, households and dwellings -------------------

data$households_per_dwelling <-
  ifelse(
    data$housing_stock > 0,
    data$households / data$housing_stock,
    NA_real_
  )

data$persons_per_household_derived <-
  ifelse(
    data$households > 0,
    data$population / data$households,
    NA_real_
  )

data$household_size_difference <-
  data$persons_per_household_derived -
  data$average_household_size

denominator_summary <- data |>
  dplyr::summarise(
    neighborhoods = dplyr::n(),
    valid_population = sum(is.finite(population)),
    valid_households = sum(is.finite(households)),
    valid_housing_stock = sum(
      is.finite(housing_stock)
    ),
    households_above_population = sum(
      households > population,
      na.rm = TRUE
    ),
    households_above_housing_stock = sum(
      households > housing_stock,
      na.rm = TRUE
    ),
    median_households_per_dwelling = median(
      households_per_dwelling,
      na.rm = TRUE
    ),
    median_absolute_household_size_gap = median(
      abs(household_size_difference),
      na.rm = TRUE
    )
  )

# 6. Compare district-heating measures ----------------------

# CBS datasets contain differently defined heating
# indicators. We test their agreement only if both
# variables are present in the spatial dataset.

has_energy_heat <- (
  "district_heating_energy_pct" %in% names(data)
)

if (has_energy_heat) {
  
  heat_comparison <- data |>
    dplyr::filter(
      is.finite(district_heating_homes_pct),
      is.finite(district_heating_energy_pct)
    ) |>
    dplyr::mutate(
      heating_difference_pp =
        district_heating_homes_pct -
        district_heating_energy_pct
    ) |>
    dplyr::select(
      WijkenEnBuurten,
      district_heating_homes_pct,
      district_heating_energy_pct,
      heating_difference_pp
    )
  
} else {
  
  heat_comparison <- data.frame(
    WijkenEnBuurten = character(),
    district_heating_homes_pct = numeric(),
    district_heating_energy_pct = numeric(),
    heating_difference_pp = numeric()
  )
  
}

readr::write_csv(
  heat_comparison,
  "outputs/tables/phase_4a_heating_comparison.csv"
)

heat_max_difference <- safe_max_abs(
  heat_comparison$heating_difference_pp
)

# 7. Identify neighborhoods requiring caution --------------

data$heat_high_flag <-
  !is.na(data$district_heating_homes_pct) &
  data$district_heating_homes_pct >= 80

data$heat_unknown_flag <-
  is.na(data$district_heating_homes_pct)

data$carbon_missing_flag <-
  !is.finite(
    data$partial_co2e_kg_per_dwelling
  )

data$zero_gas_flag <-
  is.finite(data$gas_m3_dwelling) &
  data$gas_m3_dwelling == 0

caution_table <- data |>
  dplyr::filter(
    heat_high_flag |
      carbon_missing_flag |
      zero_gas_flag
  ) |>
  dplyr::select(
    WijkenEnBuurten,
    population,
    households,
    housing_stock,
    district_heating_homes_pct,
    partial_co2e_kg_per_dwelling,
    heat_high_flag,
    heat_unknown_flag,
    carbon_missing_flag,
    zero_gas_flag
  )

readr::write_csv(
  caution_table,
  "outputs/tables/phase_4a_caution_neighborhoods.csv"
)

# 8. Produce a diagnostic plot -------------------------------

# Unlike earlier scripts, this draws to the active
# RStudio graphics device AND saves a PNG.

plot_data <- data |>
  dplyr::filter(
    is.finite(district_heating_homes_pct),
    is.finite(partial_co2e_kg_per_dwelling)
  )

draw_audit_plot <- function() {
  
  plot(
    plot_data$district_heating_homes_pct,
    plot_data$partial_co2e_kg_per_dwelling / 1000,
    pch = 21,
    bg = "#26858A",
    col = "white",
    cex = 1.7,
    xlab = "Homes with district heating (%)",
    ylab = "Partial CO2e (t / dwelling / year)",
    main = "Leiden | The District-Heating Accounting Gap",
    sub = paste0(
      "2024 | n = ", nrow(plot_data),
      " | Delivered district heat excluded"
    )
  )
  
  grid(col = "grey90")
  
  points(
    plot_data$district_heating_homes_pct,
    plot_data$partial_co2e_kg_per_dwelling / 1000,
    pch = 21,
    bg = "#26858A",
    col = "white",
    cex = 1.7
  )
  
  if (nrow(plot_data) >= 3) {
    
    model <- stats::lm(
      I(partial_co2e_kg_per_dwelling / 1000) ~
        district_heating_homes_pct,
      data = plot_data
    )
    
    abline(
      model,
      col = "#D45A42",
      lwd = 2.5
    )
    
  }
  
}

# Save the full-resolution image.
png(
  "outputs/figures/10_phase_4a_carbon_audit.png",
  width = 2400,
  height = 1700,
  res = 250,
  bg = "white"
)

draw_audit_plot()
dev.off()

# Display immediately in RStudio's Plots pane.
draw_audit_plot()

cat(
  "PLOT SAVED AND DISPLAYED:",
  "outputs/figures/10_phase_4a_carbon_audit.png\n"
)

# 9. Create final audit report -------------------------------

report <- c(
  "LEIDEN HOUSEHOLD ENERGY & CARBON",
  "PHASE 4A - FINAL DATA AUDIT",
  paste("Date:", Sys.Date()),
  "",
  "A. DATA COVERAGE",
  paste("Neighborhoods:", nrow(data)),
  paste(
    "Valid partial carbon observations:",
    sum(
      is.finite(
        data$partial_co2e_kg_per_dwelling
      )
    )
  ),
  paste(
    "Reported district heating:",
    sum(
      is.finite(
        data$district_heating_homes_pct
      )
    )
  ),
  paste(
    "District heating >=80%:",
    sum(data$heat_high_flag)
  ),
  paste(
    "Zero-gas neighborhoods:",
    sum(data$zero_gas_flag)
  ),
  "",
  "B. CARBON ARITHMETIC",
  paste("Gas factor:", gas_factor),
  paste("Electricity factor:", electricity_factor),
  paste("Maximum gas error (kg):", gas_error),
  paste("Maximum grid error (kg):", grid_error),
  paste("Maximum partial error (kg):", partial_error),
  paste(
    "Arithmetic check:",
    ifelse(arithmetic_pass, "PASS", "REVIEW")
  ),
  "",
  "C. DENOMINATOR CHECK",
  capture.output(print(denominator_summary)),
  "",
  "D. DISTRICT-HEATING COMPARISON",
  paste(
    "Both CBS heating variables available:",
    has_energy_heat
  ),
  paste(
    "Comparable neighborhoods:",
    nrow(heat_comparison)
  ),
  paste(
    "Maximum difference (percentage points):",
    heat_max_difference
  ),
  "",
  "E. INTERPRETATION",
  "Gas and grid-electricity estimates are partial.",
  "District heating emissions are excluded.",
  "Missing heating coverage does not mean zero.",
  "Neighborhood averages are not household records.",
  "Households and dwellings are distinct denominators.",
  "Differences in definitions may affect comparisons.",
  "Correlation does not establish causation.",
  "",
  "F. AUDIT STATUS",
  if (arithmetic_pass) {
    "Carbon arithmetic is within the audit tolerance."
  } else {
    "Carbon arithmetic requires further review."
  },
  "CBS variable definitions require interpretation.",
  "No complete residential carbon footprint is claimed.",
  "",
  "END OF PHASE 4A REPORT"
)

report_path <- paste0(
  "outputs/reports/",
  "phase_4a_final_audit.txt"
)

writeLines(report, report_path)

cat("\n")
cat(paste(report, collapse = "\n"))
cat("\n\n=== PHASE 4A CONSOLE END ===\n")
