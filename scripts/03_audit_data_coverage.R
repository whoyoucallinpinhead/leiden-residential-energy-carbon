
# ============================================================
# LEIDEN HOUSEHOLD ENERGY PARADOX
# PHASE 1D - Data coverage and variable audit
# ============================================================

library(dplyr)
library(readr)

# 1. Load verified CBS downloads ----------------------------

path <- "data/raw/cbs/"

demog <- read_csv(
  paste0(path, "leiden_demographics_2024_long.csv"),
  show_col_types = FALSE
)

energy <- read_csv(
  paste0(path, "leiden_energy_2024_long.csv"),
  show_col_types = FALSE
)

demog_codes <- read_csv(
  paste0(path, "demographics_MeasureCodes_2024.csv"),
  show_col_types = FALSE
)

energy_codes <- read_csv(
  paste0(path, "energy_MeasureCodes_2024.csv"),
  show_col_types = FALSE
)

regions <- read_csv(
  "outputs/tables/leiden_neighborhood_codes.csv",
  show_col_types = FALSE
)

# 2. Identify relevant demographic measures ----------------

search_terms <- paste(
  c(
    "huishoud", "persoon",
    "woning", "bewon",
    "bouwjaar", "eengezins",
    "meergezins", "inwoner"
  ),
  collapse = "|"
)

demog_variables <- demog_codes |>
  filter(
    grepl(
      search_terms,
      Title,
      ignore.case = TRUE
    )
  ) |>
  select(
    any_of(c(
      "Identifier", "Title",
      "Unit", "Description"
    ))
  )

write_csv(
  demog_variables,
  "outputs/tables/relevant_demographic_variables.csv"
)

# 3. Audit each energy measure ------------------------------

energy_measure_ids <- c(
  "M000219",
  "M000221",
  "M007944",
  "M002874"
)

energy_audit <- energy |>
  filter(Measure %in% energy_measure_ids) |>
  left_join(
    energy_codes |>
      select(
        Measure = Identifier,
        Title,
        Unit
      ),
    by = "Measure"
  ) |>
  group_by(Measure, Title, Unit) |>
  summarise(
    records = n(),
    neighborhoods = n_distinct(WijkenEnBuurten),
    valid_neighborhoods = n_distinct(
      WijkenEnBuurten[!is.na(Value)]
    ),
    missing_records = sum(is.na(Value)),
    minimum = if (all(is.na(Value))) {
      NA_real_
    } else {
      min(Value, na.rm = TRUE)
    },
    median = if (all(is.na(Value))) {
      NA_real_
    } else {
      median(Value, na.rm = TRUE)
    },
    maximum = if (all(is.na(Value))) {
      NA_real_
    } else {
      max(Value, na.rm = TRUE)
    },
    .groups = "drop"
  )

write_csv(
  energy_audit,
  "outputs/tables/energy_coverage_by_measure.csv"
)

# 4. Geographic consistency --------------------------------

demog_regions <- unique(demog$WijkenEnBuurten)
energy_regions <- unique(energy$WijkenEnBuurten)

shared_regions <- intersect(
  demog_regions,
  energy_regions
)

demog_only <- setdiff(
  demog_regions,
  energy_regions
)

energy_only <- setdiff(
  energy_regions,
  demog_regions
)

# 5. Missing-value audit for demographics -------------------

demog_audit <- demog |>
  group_by(Measure) |>
  summarise(
    records = n(),
    valid_numeric = sum(!is.na(Value)),
    valid_text = sum(
      !is.na(StringValue) &
        nzchar(StringValue)
    ),
    .groups = "drop"
  ) |>
  left_join(
    demog_codes |>
      select(
        Measure = Identifier,
        Title,
        Unit
      ),
    by = "Measure"
  ) |>
  arrange(Title)

write_csv(
  demog_audit,
  "outputs/tables/demographic_coverage_by_measure.csv"
)

# 6. Record provenance --------------------------------------

provenance <- data.frame(
  dataset = c(
    "Demographics",
    "Residential energy"
  ),
  CBS_ID = c(
    "85984NED",
    "86159NED"
  ),
  reference_year = c(2024, 2024),
  extraction_audit_date = rep(
    as.character(Sys.Date()), 2
  ),
  source = c(
    "CBS OData v1",
    "CBS OData v1"
  ),
  stringsAsFactors = FALSE
)

write_csv(
  provenance,
  "docs/data_provenance.csv"
)

# 7. Update existing limitations register -------------------

limitations_file <- "docs/limitations_register.csv"

if (file.exists(limitations_file)) {
  limitations <- read.csv(
    limitations_file,
    stringsAsFactors = FALSE
  )
  
  if (all(c("ID", "Issue", "Status",
            "Required_Action") %in% names(limitations))) {
    
    new_issues <- data.frame(
      ID = c("L11", "L12", "L13"),
      Issue = c(
        "CBS provisional energy estimates",
        "Different statistical observation types",
        "Neighborhood coverage versus usable data"
      ),
      Status = rep("OPEN", 3),
      Required_Action = c(
        "Disclose provisional status and revision risk",
        "Separate numeric measures from text observations",
        "Report nonmissing sample size per variable"
      )
    )
    
    new_issues <- new_issues |>
      filter(!ID %in% limitations$ID)
    
    limitations <- bind_rows(
      limitations,
      new_issues
    )
    
    write.csv(
      limitations,
      limitations_file,
      row.names = FALSE
    )
  }
}

# 8. Generate concise diagnostic report ---------------------

report <- c(
  "LEIDEN HOUSEHOLD ENERGY PARADOX",
  "PHASE 1D - DATA COVERAGE AUDIT",
  paste("Audit date:", Sys.Date()),
  "",
  "A. GEOGRAPHIC COVERAGE",
  paste("Demographic regions:",
        length(demog_regions)),
  paste("Energy regions:",
        length(energy_regions)),
  paste("Shared regions:",
        length(shared_regions)),
  paste("Demographic-only regions:",
        length(demog_only)),
  paste("Energy-only regions:",
        length(energy_only)),
  "",
  "B. ENERGY COVERAGE",
  capture.output(
    print(energy_audit, n = Inf, width = Inf)
  ),
  "",
  "C. RELEVANT DEMOGRAPHIC VARIABLES",
  capture.output(
    print(
      demog_variables |>
        select(-any_of("Description")),
      n = Inf,
      width = Inf
    )
  ),
  "",
  "D. AVAILABLE DEMOGRAPHIC MEASURE COUNT",
  paste("Total measures:", nrow(demog_audit)),
  paste("Candidate measures:",
        nrow(demog_variables)),
  "",
  "E. STILL REQUIRES VALIDATION",
  "Household versus dwelling denominator",
  "Population coverage and exclusions",
  "Suppression and zero values",
  "District heating sensitivity",
  "Solar electricity interpretation",
  "Spatial geometry and joins",
  "",
  "END OF PHASE 1D REPORT"
)

writeLines(
  report,
  "outputs/reports/phase_1d_diagnostics.txt"
)

cat("\n====================================\n")
cat("PHASE 1D COMPLETE\n")
cat("====================================\n")
cat("Report: outputs/reports/phase_1d_diagnostics.txt\n")
