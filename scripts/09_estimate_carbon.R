
# ============================================================
# LEIDEN HOUSEHOLD ENERGY, CARBON & URBAN FORM
# PHASE 3A - Partial residential emissions estimates
# Reference year: 2024
# ============================================================

cat("\n=== PHASE 3A CONSOLE START ===\n")

library(dplyr)
library(readr)

dir.create("data/processed", recursive = TRUE,
           showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE,
           showWarnings = FALSE)
dir.create("outputs/reports", recursive = TRUE,
           showWarnings = FALSE)
dir.create("docs", recursive = TRUE,
           showWarnings = FALSE)

# 1. Load our previously validated CBS data -----------------

data <- readr::read_csv(
  "data/processed/leiden_2024_analytical.csv",
  show_col_types = FALSE
)

stopifnot(
  nrow(data) == 54,
  !anyDuplicated(data$WijkenEnBuurten)
)

required <- c(
  "gas_m3_dwelling",
  "electricity_kwh_dwelling",
  "net_electricity_kwh_dwelling",
  "district_heating_homes_pct",
  "average_household_size",
  "multifamily_pct",
  "solar_homes_pct",
  "population"
)

if (!all(required %in% names(data))) {
  stop(
    "Missing required variables: ",
    paste(setdiff(required, names(data)),
          collapse = ", ")
  )
}

# 2. Verified 2024 Dutch emissions factors ------------------
#
# WTW = combustion/generation plus upstream supply chain.
#
# Gas: kg CO2e per standard cubic meter (Nm3).
# Electricity: kg CO2e per kWh.
#
# This assumes CBS reported gas m3 is compatible
# with the standard gas-volume emissions factor.
#
# Sources: co2emissiefactoren.nl, 2024 entries.

gas_factor <- 2.134
electricity_factor <- 0.328

gas_factor_url <- paste0(
  "https://co2emissiefactoren.nl/factoren/2024/",
  "27/135/brandstoffen-energieopwekking-",
  "gasvormige-brandstoffen-aardgas-g-gas/"
)

electricity_factor_url <- paste0(
  "https://co2emissiefactoren.nl/factoren/2024/",
  "11/52/elektriciteit-stroom-onbekend-",
  "gridmix/?unit=kwh"
)

factors <- tibble::tibble(
  energy_source = c(
    "Natural gas (G-gas)",
    "Dutch grid electricity"
  ),
  reference_year = c(2024, 2024),
  kg_co2e_per_unit = c(
    gas_factor,
    electricity_factor
  ),
  unit = c("Nm3", "kWh"),
  boundary = c("WTW", "WTW"),
  source_url = c(
    gas_factor_url,
    electricity_factor_url
  )
)

readr::write_csv(
  factors,
  "docs/2024_emissions_factors.csv"
)

# 3. Validate energy measurements ---------------------------

for (variable in c(
  "gas_m3_dwelling",
  "electricity_kwh_dwelling",
  "net_electricity_kwh_dwelling"
)) {
  if (any(
    data[[variable]] < 0,
    na.rm = TRUE
  )) {
    stop("Negative energy observation: ", variable)
  }
}

# 4. Estimate partial CO2e per dwelling ---------------------
#
# These are standardized proxy estimates using the
# national factors above.
#
# NOT measured complete carbon footprints.
#
# Do not infer that zero gas = zero heating emissions.

carbon <- data |>
  dplyr::mutate(
    gas_co2e_kg_per_dwelling =
      gas_m3_dwelling * gas_factor,
    
    grid_co2e_kg_per_dwelling =
      electricity_kwh_dwelling * electricity_factor,
    
    net_grid_co2e_scenario_kg_per_dwelling =
      net_electricity_kwh_dwelling *
      electricity_factor,
    
    partial_co2e_kg_per_dwelling =
      gas_co2e_kg_per_dwelling +
      grid_co2e_kg_per_dwelling,
    
    partial_net_scenario_kg_per_dwelling =
      gas_co2e_kg_per_dwelling +
      net_grid_co2e_scenario_kg_per_dwelling,
    
    grid_scenario_difference_kg_per_dwelling =
      grid_co2e_kg_per_dwelling -
      net_grid_co2e_scenario_kg_per_dwelling,
    
    valid_carbon_proxy =
      is.finite(gas_m3_dwelling) &
      is.finite(electricity_kwh_dwelling),
    
    district_heating_reported =
      !is.na(district_heating_homes_pct),
    
    district_heating_material =
      !is.na(district_heating_homes_pct) &
      district_heating_homes_pct >= 10,
    
    zero_gas_flag =
      !is.na(gas_m3_dwelling) &
      gas_m3_dwelling == 0
  )

# Do not calculate per-capita CO2e as a primary outcome.
# CBS energy figures are per dwelling, and the household
# and dwelling denominators require further validation.

# 5. Coverage and quality checks ----------------------------

n_valid <- sum(carbon$valid_carbon_proxy)
n_heating_reported <- sum(
  carbon$district_heating_reported
)
n_heating_material <- sum(
  carbon$district_heating_material
)
n_zero_gas <- sum(carbon$zero_gas_flag)

if (n_valid != 53) {
  stop(
    "Expected 53 complete gas/electricity records, got ",
    n_valid
  )
}

if (any(
  carbon$partial_co2e_kg_per_dwelling < 0,
  na.rm = TRUE
)) {
  stop("Invalid negative carbon estimate.")
}

# 6. Save reproducible processed output ---------------------

readr::write_csv(
  carbon,
  "data/processed/leiden_2024_partial_carbon.csv"
)

# 7. Create neighborhood summary ----------------------------

summary_table <- carbon |>
  dplyr::select(
    WijkenEnBuurten,
    population,
    average_household_size,
    multifamily_pct,
    solar_homes_pct,
    gas_m3_dwelling,
    electricity_kwh_dwelling,
    net_electricity_kwh_dwelling,
    gas_co2e_kg_per_dwelling,
    grid_co2e_kg_per_dwelling,
    partial_co2e_kg_per_dwelling,
    partial_net_scenario_kg_per_dwelling,
    grid_scenario_difference_kg_per_dwelling,
    district_heating_homes_pct,
    district_heating_reported,
    district_heating_material,
    zero_gas_flag,
    valid_carbon_proxy
  ) |>
  dplyr::arrange(
    dplyr::desc(partial_co2e_kg_per_dwelling)
  )

readr::write_csv(
  summary_table,
  "outputs/tables/phase_3a_carbon_neighborhoods.csv"
)

# 8. Summary statistics -------------------------------------

valid <- carbon |>
  dplyr::filter(valid_carbon_proxy)

stats <- tibble::tibble(
  indicator = c(
    "Gas-related CO2e",
    "Grid-electricity-related CO2e",
    "Combined partial CO2e",
    "Net-grid sensitivity scenario"
  ),
  n = rep(nrow(valid), 4),
  mean_kg_per_dwelling = c(
    mean(valid$gas_co2e_kg_per_dwelling),
    mean(valid$grid_co2e_kg_per_dwelling),
    mean(valid$partial_co2e_kg_per_dwelling),
    mean(valid$partial_net_scenario_kg_per_dwelling)
  ),
  median_kg_per_dwelling = c(
    median(valid$gas_co2e_kg_per_dwelling),
    median(valid$grid_co2e_kg_per_dwelling),
    median(valid$partial_co2e_kg_per_dwelling),
    median(valid$partial_net_scenario_kg_per_dwelling)
  ),
  min_kg_per_dwelling = c(
    min(valid$gas_co2e_kg_per_dwelling),
    min(valid$grid_co2e_kg_per_dwelling),
    min(valid$partial_co2e_kg_per_dwelling),
    min(valid$partial_net_scenario_kg_per_dwelling)
  ),
  max_kg_per_dwelling = c(
    max(valid$gas_co2e_kg_per_dwelling),
    max(valid$grid_co2e_kg_per_dwelling),
    max(valid$partial_co2e_kg_per_dwelling),
    max(valid$partial_net_scenario_kg_per_dwelling)
  )
)

readr::write_csv(
  stats,
  "outputs/tables/phase_3a_carbon_summary.csv"
)

# 9. Record methodology and limitations ---------------------

methods <- c(
  "LEIDEN - PARTIAL RESIDENTIAL CARBON METHOD",
  "Reference year: 2024",
  "",
  "METHOD",
  "Gas proxy = CBS mean gas m3 per dwelling x 2.134.",
  "Grid proxy = CBS mean electricity kWh per dwelling x 0.328.",
  "Combined proxy = sum of those two components.",
  "Factors use 2024 Dutch WTW accounting.",
  "",
  "IMPORTANT LIMITATIONS",
  "This is not a measured complete household carbon footprint.",
  "Gas averages may include district-heated dwellings.",
  "Emissions from delivered district heating are omitted.",
  "Gross grid electricity delivery is not total electricity use.",
  "On-site solar generation and self-use are not fully observed.",
  "Net-grid calculation is only a sensitivity scenario.",
  "Gas and electricity may use different underlying",
  "dwelling populations within a neighborhood.",
  "The combined indicator adds published averages,",
  "not matched dwelling-level emissions.",
  "National-average emissions factors cannot describe",
  "individual electricity contracts or hourly grid intensity.",
  "No per-capita or neighborhood-total CO2e is claimed.",
  "These are neighborhood-level proxy estimates.",
  "",
  "SOURCES",
  gas_factor_url,
  electricity_factor_url,
  "CBS 85984NED and CBS 86159NED",
  "",
  "END OF METHOD"
)

writeLines(
  methods,
  "docs/partial_carbon_methodology.txt"
)

# 10. Generate concise diagnostic report --------------------

report <- c(
  "LEIDEN HOUSEHOLD ENERGY & CARBON",
  "PHASE 3A - PARTIAL CARBON ESTIMATION AUDIT",
  paste("Date:", Sys.Date()),
  "",
  "A. FACTORS",
  paste("Gas WTW factor:", gas_factor, "kg CO2e/Nm3"),
  paste(
    "Electricity WTW factor:",
    electricity_factor,
    "kg CO2e/kWh"
  ),
  "",
  "B. COVERAGE",
  paste("Total CBS neighborhoods:", nrow(carbon)),
  paste("Valid partial carbon proxy:", n_valid),
  paste(
    "Reported district-heating percentages:",
    n_heating_reported
  ),
  paste(
    "District heating >=10% (among reported):",
    n_heating_material
  ),
  paste("Zero-gas observations:", n_zero_gas),
  "",
  "C. DESCRIPTIVE STATISTICS",
  capture.output(
    print(stats, n = Inf, width = Inf)
  ),
  "",
  "D. FIVE HIGHEST PARTIAL PROXIES",
  capture.output(
    print(
      summary_table |>
        dplyr::filter(valid_carbon_proxy) |>
        dplyr::select(
          WijkenEnBuurten,
          partial_co2e_kg_per_dwelling,
          district_heating_homes_pct
        ) |>
        head(5),
      n = Inf,
      width = Inf
    )
  ),
  "",
  "E. FIVE LOWEST PARTIAL PROXIES",
  capture.output(
    print(
      summary_table |>
        dplyr::filter(valid_carbon_proxy) |>
        dplyr::arrange(partial_co2e_kg_per_dwelling) |>
        dplyr::select(
          WijkenEnBuurten,
          partial_co2e_kg_per_dwelling,
          district_heating_homes_pct,
          zero_gas_flag
        ) |>
        head(5),
      n = Inf,
      width = Inf
    )
  ),
  "",
  "F. DATA WARNINGS",
  "Partial gas-plus-grid proxy, not total carbon.",
  "District-heat emissions are not included.",
  "Gross/net electricity scenarios are not measured",
  "solar generation or avoided carbon emissions.",
  "Neighborhood averages are unweighted in summary stats.",
  "Per-capita and city-total figures not calculated.",
  "",
  "END OF PHASE 3A REPORT"
)

writeLines(
  report,
  "outputs/reports/phase_3a_diagnostics.txt"
)

cat("\n=== PHASE 3A COMPLETE ===\n")
cat("=== PHASE 3A CONSOLE END ===\n")
