
# ============================================================
# LEIDEN HOUSEHOLD ENERGY & CARBON
# PHASE 5A - PORTFOLIO EXPORT
# File: scripts/17_portfolio_export.R
# ============================================================

cat("\n=== PHASE 5A CONSOLE START ===\n")

# ------------------------------------------------------------
# 1. VERIFY PROJECT ROOT
# ------------------------------------------------------------

required_files <- c(
  "scripts/01_acquire_and_audit.R",
  "scripts/16_final_interpretation.R",
  "data/processed/leiden_2024_carbon_demographics.gpkg"
)

missing_required <- required_files[
  !file.exists(required_files)
]

if (length(missing_required) > 0) {
  stop(
    "Open the Leiden RStudio project first. ",
    "Missing: ",
    paste(missing_required, collapse = ", ")
  )
}

# ------------------------------------------------------------
# 2. CREATE PORTFOLIO FOLDERS
# ------------------------------------------------------------

portfolio <- "portfolio"

folders <- c(
  portfolio,
  file.path(portfolio, "maps"),
  file.path(portfolio, "figures"),
  file.path(portfolio, "documentation")
)

for (folder in folders) {
  dir.create(
    folder,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

# ------------------------------------------------------------
# 3. SELECT CURATED VISUALS
# ------------------------------------------------------------

# Existing published outputs, not new calculations.
# Missing optional files are logged, not fabricated.

visuals <- data.frame(
  source = c(
    "outputs/figures/11_leiden_three_panel_atlas.png",
    "outputs/maps/07_leiden_final_carbon_demographics.png",
    "outputs/maps/06_leiden_partial_carbon_heat_warning_2024.png",
    "outputs/maps/03_leiden_partial_co2e_2024.png",
    "outputs/maps/04_leiden_district_heating_2024.png",
    "outputs/figures/14_phase_4e_final_interpretation.png"
  ),
  destination = c(
    "figures/01_three_panel_atlas.png",
    "maps/02_carbon_demographics.png",
    "maps/03_heating_coverage_warning.png",
    "maps/04_partial_carbon.png",
    "maps/05_district_heating.png",
    "figures/06_model_sensitivity.png"
  ),
  stringsAsFactors = FALSE
)

# Resolve optional map names using exact existing
# basenames only; never substitute a different map.

find_exact_basename <- function(filename) {
  matches <- list.files(
    "outputs",
    pattern = "\\.png$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
  
  matches <- matches[
    basename(matches) == filename
  ]
  
  if (length(matches) == 1) {
    return(matches)
  }
  
  NA_character_
}

for (i in seq_len(nrow(visuals))) {
  
  source_path <- visuals$source[i]
  
  if (!file.exists(source_path)) {
    candidate <- find_exact_basename(
      basename(source_path)
    )
    
    if (!is.na(candidate)) {
      visuals$source[i] <- candidate
    }
  }
}

visuals$found <- file.exists(visuals$source)
visuals$copied <- FALSE

for (i in seq_len(nrow(visuals))) {
  
  if (!visuals$found[i]) {
    next
  }
  
  destination <- file.path(
    portfolio,
    visuals$destination[i]
  )
  
  # Do not overwrite a pre-existing curated file.
  if (file.exists(destination)) {
    same <- identical(
      unname(tools::md5sum(visuals$source[i])),
      unname(tools::md5sum(destination))
    )
    
    if (same) {
      visuals$copied[i] <- TRUE
    } else {
      warning(
        "Different destination already exists: ",
        destination,
        ". Left unchanged."
      )
    }
    
    next
  }
  
  visuals$copied[i] <- isTRUE(
    file.copy(
      visuals$source[i],
      destination,
      overwrite = FALSE
    )
  )
}

write.csv(
  visuals,
  file.path(
    portfolio,
    "documentation",
    "visual_inventory.csv"
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# 4. SCRIPT INVENTORY
# ------------------------------------------------------------

scripts <- list.files(
  "scripts",
  pattern = "\\.[Rr]$",
  full.names = TRUE
)

scripts <- sort(scripts)

script_inventory <- data.frame(
  script = basename(scripts),
  size_kb = round(
    file.info(scripts)$size / 1024,
    1
  ),
  stringsAsFactors = FALSE
)

write.csv(
  script_inventory,
  file.path(
    portfolio,
    "documentation",
    "script_inventory.csv"
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# 5. SOURCE DATA INVENTORY
# ------------------------------------------------------------

data_files <- list.files(
  "data",
  recursive = TRUE,
  full.names = TRUE
)

data_files <- data_files[
  !dir.exists(data_files)
]

data_inventory <- data.frame(
  file = data_files,
  size_mb = round(
    file.info(data_files)$size / 1024^2,
    3
  ),
  stringsAsFactors = FALSE
)

write.csv(
  data_inventory,
  file.path(
    portfolio,
    "documentation",
    "data_inventory.csv"
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# 6. COPY EXISTING METHODOLOGY REGISTERS
# ------------------------------------------------------------

documents <- c(
  "docs/limitations_register.csv",
  "docs/acknowledgements.csv",
  "outputs/reports/phase_4e_final_interpretation.txt"
)

for (document in documents) {
  
  if (!file.exists(document)) {
    next
  }
  
  destination <- file.path(
    portfolio,
    "documentation",
    basename(document)
  )
  
  if (!file.exists(destination)) {
    file.copy(
      document,
      destination,
      overwrite = FALSE
    )
  }
}

# ------------------------------------------------------------
# 7. GENERATE DRAFT README
# ------------------------------------------------------------

readme <- c(
  "# Leiden Household Energy & Carbon",
  "",
  "## Residential energy, demographics and",
  "## the limits of neighborhood carbon estimates",
  "",
  "**Location:** Leiden, Netherlands  ",
  "**Reference year:** 2024  ",
  "**Geographic scale:** CBS neighborhoods (buurten)  ",
  "**Methods:** R, spatial analysis, regression, cartography",
  "",
  "## Research question",
  "",
  "How do neighborhood demographics and housing",
  "characteristics relate to partial residential",
  "energy-related carbon estimates across Leiden,",
  "and how does heating infrastructure complicate",
  "their interpretation?",
  "",
  "## Overview",
  "",
  "This independent GIS and R project combines",
  "Dutch neighborhood demographic statistics,",
  "residential energy indicators and spatial",
  "boundaries to investigate patterns of",
  "estimated residential energy-related emissions.",
  "",
  "The carbon indicator includes estimated",
  "natural-gas-related and grid-electricity-related",
  "CO2-equivalent emissions per dwelling.",
  "Delivered district-heating emissions are excluded.",
  "",
  "The indicator is therefore a partial estimate,",
  "not a complete residential carbon footprint.",
  "",
  "## Key findings",
  "",
  "- 54 CBS neighborhoods were identified;",
  "  53 had complete analytical observations.",
  "- Mean partial emissions were approximately",
  "  2.12 t CO2e per dwelling annually,",
  "  calculated as an unweighted neighborhood mean.",
  "- The full adjusted model showed a negative",
  "  association between average household size",
  "  and partial emissions per dwelling.",
  "- That association was not consistently",
  "  reproduced in district-heating subsamples.",
  "- Neighborhoods with greater reported",
  "  district-heating coverage had lower",
  "  gas-plus-grid-electricity estimates.",
  "",
  "The last finding must not be interpreted",
  "as evidence of lower complete emissions:",
  "district-heating emissions are omitted.",
  "",
  "## Selected visualizations",
  ""
)

visual_descriptions <- c(
  "Three-panel comparison of carbon, demographics and heating",
  "Bivariate neighborhood carbon and household-size map",
  "Partial carbon with district-heating coverage warning",
  "Partial carbon choropleth",
  "District-heating coverage choropleth",
  "Regression sensitivity and heating-group comparison"
)

for (i in seq_len(nrow(visuals))) {
  
  if (!visuals$copied[i]) {
    next
  }
  
  relative <- visuals$destination[i]
  
  readme <- c(
    readme,
    paste0(
      "### ",
      visual_descriptions[i]
    ),
    "",
    paste0(
      "![",
      visual_descriptions[i],
      "](",
      relative,
      ")"
    ),
    ""
  )
}

readme <- c(
  readme,
  "## Data sources",
  "",
  "- Statistics Netherlands (CBS),",
  "  *Kerncijfers wijken en buurten 2024*,",
  "  dataset 85984NED.",
  "- Statistics Netherlands (CBS),",
  "  *Energy consumption of private homes;",
  "  housing type, districts and neighbourhoods, 2024*,",
  "  dataset 86159NED (provisional figures).",
  "- PDOK/CBS, 2024 neighborhood boundaries.",
  "",
  "CBS data portal:",
  "https://dataportal.cbs.nl/",
  "",
  "PDOK:",
  "https://www.pdok.nl/",
  "",
  "## Methods",
  "",
  "Neighborhood-level indicators were joined",
  "to 2024 CBS spatial boundaries.",
  "Energy quantities were converted into partial",
  "CO2e estimates using selected well-to-wheel",
  "emission factors.",
  "",
  "The analysis includes descriptive statistics,",
  "bivariate mapping, adjusted linear regression,",
  "spatial diagnostics and sensitivity analysis.",
  "",
  "The full R workflow is retained in the",
  "project's numbered scripts.",
  "",
  "## Limitations",
  "",
  "- District-heating emissions are excluded.",
  "- Unreported heating shares are unknown,",
  "  not necessarily zero.",
  "- Electricity delivered by the grid is not",
  "  identical to total electricity consumption.",
  "- Emission factors are estimates, not direct",
  "  measurements of neighborhood emissions.",
  "- Household size is measured per household;",
  "  carbon is estimated per dwelling.",
  "- Neighborhood averages are ecological",
  "  observations and cannot establish",
  "  individual behavior or causal effects.",
  "- Small heating-coverage subsamples produce",
  "  uncertain regression estimates.",
  "- Findings should not be extrapolated",
  "  to complete citywide carbon footprints.",
  "",
  "## Reproducibility status",
  "",
  "The numbered R scripts and data inventory",
  "document the workflow.",
  "",
  "**A clean-session end-to-end reproduction",
  "has not yet been independently verified.**",
  "The project should not be described as",
  "fully reproducible until that check is completed.",
  "",
  "## Acknowledgments",
  "",
  "Data and spatial boundaries are credited",
  "to CBS, PDOK and relevant source providers.",
  "",
  "## Project status",
  "",
  "Analysis complete; final publication",
  "and reproducibility checks pending."
)

readme_path <- file.path(
  portfolio,
  "README.md"
)

# Preserve any manually edited README.
if (!file.exists(readme_path)) {
  
  writeLines(
    readme,
    readme_path,
    useBytes = TRUE
  )
  
  cat("README CREATED:", readme_path, "\n")
  
} else {
  
  cat(
    "README ALREADY EXISTS; NOT OVERWRITTEN:",
    readme_path,
    "\n"
  )
}

# ------------------------------------------------------------
# 8. EXPORT SESSION INFORMATION
# ------------------------------------------------------------

capture.output(
  sessionInfo(),
  file = file.path(
    portfolio,
    "documentation",
    "session_info.txt"
  )
)

# ------------------------------------------------------------
# 9. FINAL EXPORT AUDIT
# ------------------------------------------------------------

cat("\n--- VISUAL EXPORT INVENTORY ---\n")
print(
  visuals[
    ,
    c("source", "destination", "found", "copied")
  ],
  row.names = FALSE
)

cat("\n--- SCRIPT INVENTORY ---\n")
print(script_inventory, row.names = FALSE)

cat("\n--- SUMMARY ---\n")
cat("Scripts inventoried:", nrow(script_inventory), "\n")
cat("Data files inventoried:", nrow(data_inventory), "\n")
cat("Selected visuals:", nrow(visuals), "\n")
cat("Visuals available:", sum(visuals$found), "\n")
cat("Visuals exported:", sum(visuals$copied), "\n")
cat("Portfolio folder:", portfolio, "\n")

if (any(!visuals$found)) {
  cat("\nOPTIONAL VISUALS NOT FOUND:\n")
  print(
    visuals$source[!visuals$found],
    quote = FALSE
  )
}

cat("\nNo analysis scripts were modified.\n")
cat("No source data were deleted.\n")
cat("No GitHub upload has been performed.\n")

cat("\n=== PHASE 5A COMPLETE ===\n")
cat("=== PHASE 5A CONSOLE END ===\n")
