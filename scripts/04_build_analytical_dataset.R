
# ============================================================
# LEIDEN HOUSEHOLD ENERGY PARADOX
# PHASE 1E - Build and validate analytical dataset
# ============================================================

library(dplyr)
library(readr)
library(tidyr)

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

# 1. Load original CBS observations -------------------------

demog <- read_csv(
  "data/raw/cbs/leiden_demographics_2024_long.csv",
  show_col_types = FALSE
)

energy <- read_csv(
  "data/raw/cbs/leiden_energy_2024_long.csv",
  show_col_types = FALSE
)

# 2. Define verified CBS measures ---------------------------

demog_vars <- c(
  population = "T001036",
  households = "1050010_2",
  single_households = "1050015",
  households_without_children = "1016040",
  households_with_children = "1016030",
  average_household_size = "M000114",
  housing_stock = "M000297",
  multifamily_pct = "ZW10340",
  recent_construction_pct = "M008210",
  district_heating_homes_pct = "M000369",
  solar_homes_pct = "M008297",
  unoccupied_homes_pct = "M008208"
)

energy_vars <- c(
  gas_m3_dwelling = "M000219",
  electricity_kwh_dwelling = "M000221",
  net_electricity_kwh_dwelling = "M007944",
  district_heating_energy_pct = "M002874"
)

# 3. Function to reshape CBS observations -------------------

make_wide <- function(data, variables) {
  
  selected <- data |>
    filter(Measure %in% unname(variables)) |>
    select(WijkenEnBuurten, Measure, Value)
  
  duplicates <- selected |>
    count(WijkenEnBuurten, Measure) |>
    filter(n > 1)
  
  if (nrow(duplicates) > 0) {
    stop(
      "Duplicate neighborhood-measure combinations. ",
      "Do not aggregate without investigation."
    )
  }
  
  wide <- selected |>
    mutate(
      variable = names(variables)[
        match(Measure, variables)
      ]
    ) |>
    select(WijkenEnBuurten, variable, Value) |>
    pivot_wider(
      names_from = variable,
      values_from = Value
    )
  
  wide
}

demog_wide <- make_wide(demog, demog_vars)
energy_wide <- make_wide(energy, energy_vars)

# 4. Join by official CBS neighborhood code -----------------

dataset <- demog_wide |>
  full_join(
    energy_wide,
    by = "WijkenEnBuurten",
    relationship = "one-to-one"
  )

if (nrow(dataset) != 54) {
  stop(
    "Unexpected neighborhood count: ",
    nrow(dataset),
    ". Investigate before proceeding."
  )
}

# 5. Calculate household composition ------------------------

dataset <- dataset |>
  mutate(
    single_household_pct = if_else(
      !is.na(households) & households > 0,
      100 * single_households / households,
      NA_real_
    ),
    children_household_pct = if_else(
      !is.na(households) & households > 0,
      100 * households_with_children / households,
      NA_real_
    )
  )

# These are derived from CBS household counts.
# They are NOT energy consumption measures.

# 6. Identify usable sample -------------------------------

dataset <- dataset |>
  mutate(
    valid_core = (
      !is.na(average_household_size) &
        average_household_size > 0 &
        !is.na(households) &
        households > 0 &
        !is.na(population) &
        population > 0 &
        !is.na(electricity_kwh_dwelling) &
        electricity_kwh_dwelling >= 0
    )
  )

# 7. Check demographic consistency --------------------------

dataset <- dataset |>
  mutate(
    household_count_exceeds_population =
      !is.na(households) &
      !is.na(population) &
      households > population,
    
    composition_exceeds_total =
      !is.na(single_households) &
      !is.na(households) &
      single_households > households,
    
    household_size_check =
      if_else(
        !is.na(households) &
          households > 0,
        population / households,
        NA_real_
      )
  )

# population / households is a diagnostic only.
# It need not equal the official average household size,
# because population and household definitions may differ.

# 8. Save processed data ------------------------------------

write_csv(
  dataset,
  "data/processed/leiden_2024_analytical.csv"
)

# 9. Audit coverage of selected variables -------------------

coverage <- tibble(
  variable = names(dataset),
  valid_values = vapply(
    dataset,
    function(x) sum(!is.na(x)),
    integer(1)
  )
)

write_csv(
  coverage,
  "outputs/tables/analytical_variable_coverage.csv"
)

# 10. Write concise diagnostic report -----------------------

report <- c(
  "LEIDEN HOUSEHOLD ENERGY PARADOX",
  "PHASE 1E - ANALYTICAL DATASET AUDIT",
  paste("Date:", Sys.Date()),
  "",
  "A. NEIGHBORHOOD SAMPLE",
  paste("Total neighborhoods:", nrow(dataset)),
  paste("Valid core observations:",
        sum(dataset$valid_core)),
  paste("Missing core observations:",
        sum(!dataset$valid_core)),
  "",
  "B. VARIABLE COVERAGE",
  capture.output(
    print(coverage, n = Inf, width = Inf)
  ),
  "",
  "C. DEMOGRAPHIC CONSISTENCY",
  paste(
    "Household count exceeds population:",
    sum(
      dataset$household_count_exceeds_population,
      na.rm = TRUE
    )
  ),
  paste(
    "Single households exceed total:",
    sum(
      dataset$composition_exceeds_total,
      na.rm = TRUE
    )
  ),
  "",
  "D. AREAS EXCLUDED FROM CORE SAMPLE",
  capture.output(
    print(
      dataset |>
        filter(!valid_core) |>
        select(
          WijkenEnBuurten,
          population,
          households,
          average_household_size,
          electricity_kwh_dwelling
        ),
      n = Inf,
      width = Inf
    )
  ),
  "",
  "E. ZERO GAS CONSUMPTION AREAS",
  capture.output(
    print(
      dataset |>
        filter(
          !is.na(gas_m3_dwelling),
          gas_m3_dwelling == 0
        ) |>
        select(
          WijkenEnBuurten,
          gas_m3_dwelling,
          district_heating_homes_pct
        ),
      n = Inf,
      width = Inf
    )
  ),
  "",
  "F. INTERPRETATION LIMITS",
  "No per-capita energy measure calculated yet.",
  "Energy variables are averages per dwelling.",
  "District heating requires separate assessment.",
  "Electricity delivery is not total electricity use.",
  "Demographic and dwelling denominators need validation.",
  "Spatial geometry has not yet been joined.",
  "",
  "END OF PHASE 1E REPORT"
)

writeLines(
  report,
  "outputs/reports/phase_1e_diagnostics.txt"
)

cat("\n====================================\n")
cat("PHASE 1E COMPLETE\n")
cat("====================================\n")
cat("Report saved:\n")
cat("outputs/reports/phase_1e_diagnostics.txt\n")
