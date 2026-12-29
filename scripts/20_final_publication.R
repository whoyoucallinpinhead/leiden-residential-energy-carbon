
# ============================================================
# LEIDEN RESIDENTIAL ENERGY & CARBON
# PHASE 6B - FINAL GITHUB PUBLICATION PACKAGE
#
# File: scripts/20_final_publication.R
#
# Creates:
# leiden-carbon-github/
#
# Does not alter existing research files.
# Does not download data or generate plots.
# Does not upload anything to GitHub.
# ============================================================

cat("\n=== PHASE 6B CONSOLE START ===\n")

# ------------------------------------------------------------
# 1. CONFIGURATION
# ------------------------------------------------------------

repo <- "leiden-carbon-github"

project_title <- paste(
  "Leiden Residential Energy & Carbon:",
  "Demographics, Housing and Heating Infrastructure (2024)"
)

research_question <- paste(
  "How do neighborhood demographics and housing",
  "characteristics relate to partial residential",
  "energy-related carbon estimates across Leiden,",
  "and how does heating infrastructure complicate",
  "their interpretation?"
)

# Do not overwrite an earlier publication package.
if (file.exists(repo) || dir.exists(repo)) {
  stop(
    "Publication folder already exists: ", repo,
    "\nMove or rename it manually if you want ",
    "to create a fresh package. No files were changed."
  )
}

required <- c(
  "scripts/02_download_leiden_data.R",
  "scripts/04_build_analytical_dataset.R",
  "scripts/09_estimate_carbon.R",
  "scripts/15_heating_robustness.R",
  "scripts/16_final_interpretation.R",
  "scripts/17_portfolio_export.R",
  "scripts/18_reproducibility_audit.R",
  "scripts/19_final_research_figures.R",
  "scripts/20_final_publication.R",
  "data/processed/leiden_2024_analytical.csv",
  "data/processed/leiden_2024_partial_carbon.csv",
  "data/processed/leiden_2024_carbon_demographics.gpkg",
  "docs/2024_emissions_factors.csv",
  "docs/partial_carbon_methodology.txt",
  "outputs/figures/11_leiden_three_panel_atlas.png",
  "outputs/figures/14_phase_4e_final_interpretation.png",
  "outputs/figures/17_housing_heating_carbon.png",
  "outputs/maps/06_leiden_partial_carbon_heat_warning_2024.png",
  "outputs/maps/07_leiden_final_carbon_demographics.png",
  "data/raw/cbs/leiden_demographics_2024_long.csv",
  "data/raw/cbs/leiden_energy_2024_long.csv"
)

missing <- required[!file.exists(required)]

if (length(missing)) {
  stop(
    "Required source files missing:\n",
    paste(missing, collapse = "\n")
  )
}

# ------------------------------------------------------------
# 2. CHECK INPUTS BEFORE CREATING ANYTHING
# ------------------------------------------------------------

source_roots <- c(
  "scripts",
  "data",
  "docs",
  "outputs"
)

all_source_files <- unlist(
  lapply(
    source_roots,
    function(root) {
      if (!dir.exists(root)) {
        return(character())
      }
      
      list.files(
        root,
        all.files = TRUE,
        no.. = TRUE,
        recursive = TRUE,
        full.names = TRUE,
        include.dirs = FALSE
      )
    }
  ),
  use.names = FALSE
)

all_source_files <- sort(unique(all_source_files))
all_source_files <- all_source_files[
  !dir.exists(all_source_files)
]

# Exclude temporary, backup and system files.
exclude_pattern <- paste(
  c(
    "(^|/)\\.DS_Store$",
    "(^|/)\\.Rhistory$",
    "(^|/)\\.RData$",
    "(^|/)\\.Rproj\\.user(/|$)",
    "(^|/)__MACOSX(/|$)",
    "(^|/)\\.git(/|$)",
    "\\.tmp$",
    "\\.bak$",
    "~$"
  ),
  collapse = "|"
)

all_source_files <- all_source_files[
  !grepl(
    exclude_pattern,
    all_source_files,
    ignore.case = TRUE,
    perl = TRUE
  )
]

# Exclude the exploratory resident-proxy figure
# and administrative audit chart from the package.
#
# Script 19 remains available as research code,
# but its experimental output is not featured.

excluded_outputs <- c(
  "outputs/figures/15_phase_5b_audit.png",
  "outputs/figures/16_household_carbon_paradox.png"
)

all_source_files <- setdiff(
  all_source_files,
  excluded_outputs
)

# Avoid unintentionally copying credential-like files.
sensitive_pattern <- paste(
  c(
    "(^|/)\\.env($|\\.)",
    "\\.pem$",
    "\\.key$",
    "credentials",
    "password",
    "secret",
    "id_rsa",
    "id_ed25519"
  ),
  collapse = "|"
)

sensitive <- all_source_files[
  grepl(
    sensitive_pattern,
    all_source_files,
    ignore.case = TRUE,
    perl = TRUE
  )
]

if (length(sensitive)) {
  stop(
    "Potentially sensitive files detected.\n",
    paste(sensitive, collapse = "\n"),
    "\nReview these before publication."
  )
}

sizes <- file.info(all_source_files)$size

if (any(is.na(sizes))) {
  stop("Could not determine all source file sizes.")
}

large <- all_source_files[
  sizes > 95 * 1024^2
]

if (length(large)) {
  stop(
    "Files larger than 95 MB require review:\n",
    paste(large, collapse = "\n")
  )
}

# ------------------------------------------------------------
# 3. CREATE STAGING DIRECTORY
# ------------------------------------------------------------

dir.create(repo)

folders <- c(
  "scripts",
  "data",
  "docs",
  "outputs",
  "figures",
  "publication"
)

for (folder in folders) {
  dir.create(
    file.path(repo, folder),
    recursive = TRUE,
    showWarnings = FALSE
  )
}

# ------------------------------------------------------------
# 4. COPY RESEARCH SNAPSHOT
# ------------------------------------------------------------

# Copy files individually, preserving their original
# relative paths. This allows scripts using
# data/... and outputs/... to find the same paths.
#
# Existing source files remain untouched.

copied <- logical(length(all_source_files))

for (i in seq_along(all_source_files)) {
  
  source <- all_source_files[i]
  destination <- file.path(repo, source)
  
  dir.create(
    dirname(destination),
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  copied[i] <- isTRUE(
    file.copy(
      source,
      destination,
      overwrite = FALSE,
      copy.mode = TRUE
    )
  )
}

if (!all(copied)) {
  stop(
    "Some source files could not be copied:\n",
    paste(
      all_source_files[!copied],
      collapse = "\n"
    ),
    "\nThe incomplete staging folder must be reviewed."
  )
}

# ------------------------------------------------------------
# 5. CURATE FEATURED FIGURES
# ------------------------------------------------------------

featured <- data.frame(
  source = c(
    "outputs/figures/11_leiden_three_panel_atlas.png",
    "outputs/maps/07_leiden_final_carbon_demographics.png",
    "outputs/maps/06_leiden_partial_carbon_heat_warning_2024.png",
    "outputs/figures/14_phase_4e_final_interpretation.png",
    "outputs/figures/17_housing_heating_carbon.png"
  ),
  destination = c(
    "01_leiden_spatial_atlas.png",
    "02_carbon_demographics.png",
    "03_heating_coverage_warning.png",
    "04_model_sensitivity.png",
    "05_housing_heating_carbon.png"
  ),
  description = c(
    "Three-panel neighborhood atlas",
    "Bivariate carbon and household-size map",
    "Partial-carbon map with heating warning",
    "Regression sensitivity and heating groups",
    "Housing composition, heating and carbon"
  ),
  stringsAsFactors = FALSE
)

for (i in seq_len(nrow(featured))) {
  
  destination <- file.path(
    repo,
    "figures",
    featured$destination[i]
  )
  
  success <- file.copy(
    featured$source[i],
    destination,
    overwrite = FALSE
  )
  
  if (!isTRUE(success)) {
    stop(
      "Could not copy featured figure: ",
      featured$source[i]
    )
  }
}

write.csv(
  featured,
  file.path(
    repo,
    "publication",
    "featured_figure_manifest.csv"
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# 6. FINAL README
# ------------------------------------------------------------

readme <- c(
  paste0("# ", project_title),
  "",
  "**Independent GIS and R research project**",
  "",
  "**Location:** Leiden, Netherlands  ",
  "**Reference year:** 2024  ",
  "**Spatial unit:** CBS buurten (neighborhoods)  ",
  "**Methods:** GIS, R, regression, spatial diagnostics,",
  "emissions-factor estimation and sensitivity analysis",
  "",
  "## Research question",
  "",
  research_question,
  "",
  "## Overview",
  "",
  "This project examines neighborhood variation in",
  "residential energy-related carbon estimates",
  "using official Dutch demographic, housing,",
  "energy and geographic data.",
  "",
  "The project combines Statistics Netherlands",
  "(CBS) neighborhood indicators with official",
  "2024 neighborhood boundaries from PDOK/CBS.",
  "",
  "Its central contribution is demonstrating",
  "how housing characteristics and incomplete",
  "heating-energy coverage complicate the",
  "interpretation of neighborhood carbon patterns.",
  "",
  "## Featured research figures",
  ""
)

for (i in seq_len(nrow(featured))) {
  
  readme <- c(
    readme,
    paste0(
      "### ",
      i,
      ". ",
      featured$description[i]
    ),
    "",
    paste0(
      "![",
      featured$description[i],
      "](figures/",
      featured$destination[i],
      ")"
    ),
    ""
  )
}

readme <- c(
  readme,
  "## Key findings",
  "",
  "- The analysis covers 54 Leiden neighborhoods,",
  "  with 53 complete observations.",
  "- The unweighted neighborhood mean of the",
  "  partial carbon indicator is approximately",
  "  2.12 t CO2e per dwelling per year.",
  "- The unadjusted household-size association",
  "  is weak (Pearson r = 0.154).",
  "- The adjusted household-size coefficient",
  "  changes substantially across district-heating",
  "  reporting subsets and is not consistently",
  "  distinguishable from zero in those subsets.",
  "- Multifamily housing share has a moderate",
  "  negative unadjusted association with",
  "  partial carbon (Pearson r = -0.446).",
  "- Higher reported district-heating coverage",
  "  coincides with lower measured gas-plus-grid",
  "  electricity carbon.",
  "",
  "**Crucially, lower partial carbon does not",
  "necessarily mean lower complete emissions.**",
  "Emissions from delivered district heating",
  "are excluded from the indicator.",
  "",
  "## Carbon indicator",
  "",
  "The indicator is calculated as:",
  "",
  "`Partial kg CO2e/dwelling = 2.134 x gas m3/dwelling",
  "+ 0.328 x gross grid electricity kWh/dwelling`",
  "",
  "These are standardized estimates using",
  "selected Dutch 2024 emission factors.",
  "The indicator is not a measured complete",
  "residential carbon footprint.",
  "",
  "## Data sources",
  "",
  "- CBS 85984NED: neighborhood demographic",
  "  and housing indicators (2024).",
  "- CBS 86159NED: residential energy delivery",
  "  by neighborhood and housing type (2024;",
  "  provisional data).",
  "- PDOK/CBS: official 2024 buurt boundaries.",
  "- CO2emissiefactoren.nl: 2024 gas and",
  "  grid-electricity emission factors.",
  "",
  "## Limitations",
  "",
  "- District-heating emissions are omitted.",
  "- Unreported heating shares are unknown,",
  "  not necessarily zero.",
  "- Gas and electricity averages may describe",
  "  different underlying dwelling populations.",
  "- Grid delivery does not capture all on-site",
  "  electricity generation and self-consumption.",
  "- National emission factors are approximations.",
  "- Neighborhood associations are ecological",
  "  and cannot establish individual behavior",
  "  or causal effects.",
  "- Subgroup regression samples are small.",
  "- The project does not establish a household",
  "  carbon paradox or calculate complete",
  "  per-resident carbon footprints.",
  "",
  "## Documentation",
  "",
  "- [Methodology](METHODOLOGY.md)",
  "- [Reproducibility](REPRODUCIBILITY.md)",
  "- [Publication notes](publication/README.md)",
  "",
  "## Reproducibility",
  "",
  "The repository includes a saved research",
  "snapshot and the numbered R scripts.",
  "",
  "The saved-data workflow has not yet passed",
  "an independent clean-session reproduction.",
  "Live CBS downloads may differ because",
  "provisional data can be revised.",
  "",
  "## Research status",
  "",
  "Analysis completed in December 2026.",
  "Publication and independent reproduction",
  "checks remain pending.",
  "",
  "## Attribution",
  "",
  "Official statistical and geographic data",
  "are attributed to CBS and PDOK.",
  "See the source documentation for details."
)

writeLines(
  readme,
  file.path(repo, "README.md"),
  useBytes = TRUE
)

# ------------------------------------------------------------
# 7. METHODOLOGY DOCUMENT
# ------------------------------------------------------------

methodology <- c(
  "# Methodology",
  "",
  "## Study area and year",
  "",
  "Leiden municipality, Netherlands,",
  "using 2024 CBS neighborhoods (buurten).",
  "",
  "## Data integration",
  "",
  "CBS datasets 85984NED and 86159NED",
  "were joined using official neighborhood codes.",
  "",
  "Energy observations were selected using",
  "housing category T001100.",
  "",
  "The selected housing category and measure",
  "definitions should be checked against",
  "the archived CBS metadata.",
  "",
  "Neighborhood geometries originate from",
  "the official PDOK/CBS 2024 boundaries.",
  "",
  "## Carbon estimation",
  "",
  "Natural gas: 2.134 kg CO2e/Nm3.",
  "",
  "Grid electricity: 0.328 kg CO2e/kWh.",
  "",
  "The factors were recorded from the 2024",
  "Dutch emission-factor reference entries.",
  "",
  "Partial emissions per dwelling are estimated",
  "by multiplying each published energy-delivery",
  "average by its corresponding factor,",
  "then adding the two resulting components.",
  "",
  "The gas factor assumes compatibility",
  "between CBS reported gas volume and",
  "the standard cubic meter factor.",
  "",
  "The electricity factor represents the",
  "selected production-plus-upstream",
  "emissions accounting boundary.",
  "",
  "## Statistical analysis",
  "",
  "The analysis includes descriptive",
  "statistics, Pearson correlations,",
  "ordinary least-squares regression,",
  "spatial diagnostics and heating-coverage",
  "sensitivity comparisons.",
  "",
  "The adjusted carbon model uses",
  "average household size, multifamily",
  "housing percentage and solar-homes",
  "percentage as predictors.",
  "",
  "All neighborhood summary means discussed",
  "in the principal results are unweighted",
  "unless otherwise stated.",
  "",
  "## District heating",
  "",
  "Emissions from delivered district heating",
  "are not included in the dependent variable.",
  "",
  "An unreported heating share is treated",
  "as missing, not as zero.",
  "",
  "Reported heating shares are grouped into",
  "below 20%, 20-79%, and 80% or above.",
  "",
  "Subsample regression coefficients",
  "are descriptive sensitivity analyses.",
  "They are not formal tests of interactions",
  "or evidence of causal differences.",
  "",
  "## Demographic denominators",
  "",
  "Population, household counts, housing",
  "stock and the dwelling universe underlying",
  "CBS energy averages are distinct concepts.",
  "",
  "The primary outcome is per dwelling.",
  "No complete per-capita emissions",
  "are claimed.",
  "",
  "The experimental resident-normalized",
  "figure from script 19 is not included",
  "in the featured research visuals.",
  "",
  "## Interpretation",
  "",
  "Observed relationships are ecological.",
  "They cannot establish individual-level",
  "behavior, household economies of scale",
  "or causal impacts of heating systems.",
  "",
  "The strongest conclusion concerns",
  "measurement coverage: apparent spatial",
  "carbon differences depend partly on",
  "which energy carriers are represented.",
  "",
  "## Factor provenance",
  "",
  "See docs/2024_emissions_factors.csv",
  "and docs/partial_carbon_methodology.txt.",
  "",
  "Gas reference:",
  "https://co2emissiefactoren.nl/factoren/2024/27/135/brandstoffen-energieopwekking-gasvormige-brandstoffen-aardgas-g-gas/",
  "",
  "Electricity reference:",
  "https://co2emissiefactoren.nl/factoren/2024/11/52/elektriciteit-stroom-onbekend-gridmix/?unit=kwh"
)

writeLines(
  methodology,
  file.path(repo, "METHODOLOGY.md"),
  useBytes = TRUE
)

# ------------------------------------------------------------
# 8. REPRODUCIBILITY DOCUMENT
# ------------------------------------------------------------

reproducibility <- c(
  "# Reproducibility",
  "",
  "## Important distinction",
  "",
  "Two workflows must be distinguished:",
  "",
  "1. Reproducing results using the saved",
  "   2024 research snapshot.",
  "2. Refreshing data from the live CBS API.",
  "",
  "These are not necessarily identical.",
  "CBS provisional observations may change.",
  "",
  "## Software",
  "",
  "R 4.1 or newer is required for",
  "the native pipe operator used in the scripts.",
  "",
  "The original analysis was developed",
  "using R on macOS.",
  "",
  "## Packages",
  "",
  "The acquisition and analysis scripts",
  "use packages including:",
  "",
  "- httr2",
  "- jsonlite",
  "- dplyr",
  "- readr",
  "- tibble",
  "- tidyr",
  "- sf",
  "",
  "Other dependencies may be present",
  "in individual scripts. Review each",
  "script before executing the full workflow.",
  "",
  "## Working directory",
  "",
  "Run scripts from the repository root",
  "so relative data/ and outputs/ paths resolve.",
  "",
  "## Acquisition",
  "",
  "Script 01 is a historical exploration",
  "of the CBS API and also contains",
  "an earlier copy of the acquisition workflow.",
  "",
  "Script 02 is the canonical CBS",
  "observation acquisition script.",
  "",
  "Do not run both scripts sequentially",
  "as independent download steps.",
  "",
  "Script 02 may overwrite saved raw CBS",
  "observations with revised live values.",
  "",
  "For snapshot-based reproduction,",
  "do not rerun scripts 01 or 02.",
  "",
  "## Analysis",
  "",
  "Scripts 03-16 contain the original",
  "data auditing, spatial integration,",
  "energy analysis, carbon estimation,",
  "modeling and final research figures.",
  "",
  "Scripts 17-20 document portfolio",
  "preparation and supplementary analysis.",
  "",
  "Script 19 includes an experimental",
  "resident-normalized proxy that is",
  "not treated as a primary finding.",
  "",
  "## Current validation status",
  "",
  "All 18 scripts present during the",
  "Phase 5B audit passed R syntax checks.",
  "",
  "This does not establish full",
  "clean-session reproducibility.",
  "",
  "The saved-data workflow has not",
  "yet been independently rerun.",
  "",
  "A separate controlled reproduction",
  "test is required before making",
  "a stronger reproducibility claim."
)

writeLines(
  reproducibility,
  file.path(repo, "REPRODUCIBILITY.md"),
  useBytes = TRUE
)

# ------------------------------------------------------------
# 9. PUBLICATION NOTES
# ------------------------------------------------------------

notes <- c(
  "# Publication notes",
  "",
  "This directory is a staged publication",
  "snapshot, not a verified GitHub release.",
  "",
  "## Featured figures",
  "",
  "See featured_figure_manifest.csv.",
  "",
  "## Deliberately excluded from showcase",
  "",
  "- Experimental resident proxy figure.",
  "- Administrative Phase 5B audit chart.",
  "",
  "## Source scripts",
  "",
  "Original numbered scripts are preserved.",
  "",
  "Script 01 and script 02 contain",
  "overlapping CBS acquisition code.",
  "",
  "Script 02 is the canonical",
  "CBS acquisition workflow.",
  "",
  "## Checks before publication",
  "",
  "- Verify metadata for T001100.",
  "- Confirm all factor units and boundaries.",
  "- Test saved-data reproduction.",
  "- Review data redistribution conditions.",
  "- Inspect README and figure captions.",
  "- Review the repository for secrets",
  "  and unintended personal files.",
  "",
  "## Important",
  "",
  "No GitHub upload has been performed."
)

writeLines(
  notes,
  file.path(repo, "publication", "README.md"),
  useBytes = TRUE
)

# ------------------------------------------------------------
# 10. GITIGNORE
# ------------------------------------------------------------

gitignore <- c(
  ".DS_Store",
  ".Rhistory",
  ".RData",
  ".Ruserdata",
  ".Rproj.user/",
  ".Renviron",
  ".env",
  ".env.*",
  "*.Rproj.user",
  "*.tmp",
  "*.bak",
  "*~",
  "__MACOSX/",
  ".vscode/",
  ".idea/",
  "*.log"
)

writeLines(
  gitignore,
  file.path(repo, ".gitignore")
)

# ------------------------------------------------------------
# 11. RECORD SOFTWARE SESSION
# ------------------------------------------------------------

capture.output(
  sessionInfo(),
  file = file.path(
    repo,
    "publication",
    "original_session_info.txt"
  )
)

# ------------------------------------------------------------
# 12. PUBLICATION MANIFEST
# ------------------------------------------------------------

publication_files <- list.files(
  repo,
  recursive = TRUE,
  full.names = TRUE,
  all.files = TRUE,
  no.. = TRUE,
  include.dirs = FALSE
)

publication_files <- publication_files[
  !dir.exists(publication_files)
]

publication_files <- sort(publication_files)

relative_paths <- substring(
  publication_files,
  nchar(repo) + 2
)

manifest <- data.frame(
  file = relative_paths,
  size_mb = round(
    file.info(publication_files)$size / 1024^2,
    4
  ),
  md5 = unname(
    tools::md5sum(publication_files)
  ),
  stringsAsFactors = FALSE
)

write.csv(
  manifest,
  file.path(
    repo,
    "publication",
    "file_manifest.csv"
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# 13. FINAL VALIDATION
# ------------------------------------------------------------

required_publication <- c(
  "README.md",
  "METHODOLOGY.md",
  "REPRODUCIBILITY.md",
  ".gitignore",
  "scripts/02_download_leiden_data.R",
  "scripts/09_estimate_carbon.R",
  "data/processed/leiden_2024_analytical.csv",
  "data/processed/leiden_2024_partial_carbon.csv",
  "data/processed/leiden_2024_carbon_demographics.gpkg",
  paste0(
    "figures/",
    featured$destination
  )
)

check <- file.exists(
  file.path(
    repo,
    required_publication
  )
)

if (!all(check)) {
  stop(
    "Publication validation failed:\n",
    paste(
      required_publication[!check],
      collapse = "\n"
    )
  )
}

# Check copied source files against originals.
source_hashes <- tools::md5sum(
  all_source_files
)

copied_hashes <- tools::md5sum(
  file.path(repo, all_source_files)
)

hashes_match <- identical(
  unname(source_hashes),
  unname(copied_hashes)
)

if (!hashes_match) {
  stop(
    "Copied source files failed checksum validation."
  )
}

# ------------------------------------------------------------
# 14. CONSOLE SUMMARY
# ------------------------------------------------------------

cat("\n--- PUBLICATION PACKAGE ---\n")
cat("Directory:", repo, "\n")
cat("Original files copied:", length(all_source_files), "\n")
cat("Original file checksums match:", hashes_match, "\n")
cat("Featured figures:", nrow(featured), "\n")
cat("Publication files inventoried:", nrow(manifest), "\n")
cat(
  "Total package size (MB):",
  round(
    sum(
      file.info(
        list.files(
          repo,
          recursive = TRUE,
          full.names = TRUE,
          all.files = TRUE,
          no.. = TRUE,
          include.dirs = FALSE
        )
      )$size,
      na.rm = TRUE
    ) / 1024^2,
    2
  ),
  "\n"
)

cat("\n--- FEATURED FIGURES ---\n")
print(
  featured[
    ,
    c("destination", "description")
  ],
  row.names = FALSE
)

cat("\n--- VALIDATION ---\n")
cat(
  "Required publication files:",
  sum(check),
  "/",
  length(check),
  "\n"
)

cat("Original project modified: NO\n")
cat("New analytical plots: NONE\n")
cat("CBS API accessed: NO\n")
cat("GitHub upload performed: NO\n")
cat("Clean-session reproduction verified: NO\n")

cat("\n=== PHASE 6B COMPLETE ===\n")
cat("=== PHASE 6B CONSOLE END ===\n")
