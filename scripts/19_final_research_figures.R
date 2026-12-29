
# ============================================================
# LEIDEN HOUSEHOLD ENERGY & CARBON
# PHASE 5C - FINAL RESEARCH FIGURES
#
# File: scripts/19_final_research_figures.R
#
# Outputs:
# 16_household_carbon_paradox.png
# 17_housing_heating_carbon.png
# phase_5c_final_research_figures.txt
#
# No existing analysis files are modified.
# ============================================================

cat("\n=== PHASE 5C CONSOLE START ===\n")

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
    "Install missing packages: ",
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
  "outputs/reports",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------
# 2. LOAD VERIFIED SPATIAL DATA
# ------------------------------------------------------------

gpkg <- paste0(
  "data/processed/",
  "leiden_2024_carbon_demographics.gpkg"
)

layer <- "leiden_carbon_demographics_2024"

if (!file.exists(gpkg)) {
  stop("Missing GeoPackage: ", gpkg)
}

leiden <- sf::st_read(
  gpkg,
  layer = layer,
  quiet = TRUE
) |>
  sf::st_drop_geometry()

# ------------------------------------------------------------
# 3. IDENTIFY REQUIRED VARIABLES
# ------------------------------------------------------------

find_field <- function(candidates, label) {
  
  matches <- intersect(
    candidates,
    names(leiden)
  )
  
  if (length(matches) == 0) {
    stop(
      "Cannot find ", label, ".\n",
      "Expected one of: ",
      paste(candidates, collapse = ", "),
      "\nAvailable fields: ",
      paste(names(leiden), collapse = ", ")
    )
  }
  
  matches[1]
}

fields <- list(
  code = find_field(
    c("WijkenEnBuurten"),
    "neighborhood code"
  ),
  household_size = find_field(
    c("average_household_size"),
    "household size"
  ),
  carbon = find_field(
    c("partial_co2e_kg_per_dwelling"),
    "partial carbon"
  ),
  population = find_field(
    c("population"),
    "population"
  ),
  households = find_field(
    c("households"),
    "household count"
  ),
  dwellings = find_field(
    c("housing_stock"),
    "housing stock"
  ),
  multifamily = find_field(
    c("multifamily_pct", "multifamily_share"),
    "multifamily housing share"
  ),
  heating = find_field(
    c(
      "district_heating_homes_pct",
      "district_heating_energy_pct"
    ),
    "district-heating share"
  )
)

# ------------------------------------------------------------
# 4. BUILD ANALYTICAL DATASET
# ------------------------------------------------------------

analysis <- leiden |>
  transmute(
    code = .data[[fields$code]],
    household_size = as.numeric(
      .data[[fields$household_size]]
    ),
    carbon_t = as.numeric(
      .data[[fields$carbon]]
    ) / 1000,
    population = as.numeric(
      .data[[fields$population]]
    ),
    households = as.numeric(
      .data[[fields$households]]
    ),
    dwellings = as.numeric(
      .data[[fields$dwellings]]
    ),
    multifamily = as.numeric(
      .data[[fields$multifamily]]
    ),
    heating_pct = as.numeric(
      .data[[fields$heating]]
    )
  ) |>
  filter(
    is.finite(carbon_t),
    is.finite(household_size),
    is.finite(multifamily)
  )

stopifnot(nrow(leiden) == 54)
stopifnot(nrow(analysis) == 53)

# ------------------------------------------------------------
# 5. VALIDATE DEMOGRAPHIC DENOMINATORS
# ------------------------------------------------------------

analysis <- analysis |>
  mutate(
    valid_population = is.finite(population) &
      population > 0,
    
    valid_dwellings = is.finite(dwellings) &
      dwellings > 0,
    
    valid_households = is.finite(households) &
      households > 0,
    
    valid_proxy = valid_population &
      valid_dwellings &
      is.finite(carbon_t),
    
    # EXPERIMENTAL NORMALIZATION ONLY.
    #
    # This multiplies the reported neighborhood
    # average partial carbon per dwelling by
    # the CBS housing-stock count, then divides
    # by the CBS population count.
    #
    # The energy-table dwelling universe may
    # differ from the housing-stock universe.
    # Therefore this is NOT observed per-capita
    # emissions and NOT an official CBS statistic.
    
    carbon_resident_proxy = if_else(
      valid_proxy,
      carbon_t * dwellings / population,
      NA_real_
    ),
    
    households_per_dwelling = if_else(
      valid_households & valid_dwellings,
      households / dwellings,
      NA_real_
    ),
    
    heating_group = case_when(
      is.na(heating_pct) ~ "Heating share not reported",
      heating_pct < 20 ~ "Reported: below 20%",
      heating_pct < 80 ~ "Reported: 20-79%",
      TRUE ~ "Reported: 80%+"
    )
  )

proxy_n <- sum(
  is.finite(analysis$carbon_resident_proxy)
)

if (proxy_n < 20) {
  stop(
    "Too few valid proxy observations: ",
    proxy_n
  )
}

# ------------------------------------------------------------
# 6. PUBLICATION PALETTE
# ------------------------------------------------------------

navy <- "#17324D"
teal <- "#238F91"
coral <- "#D65F4A"
muted <- "#64748B"
light <- "#E6ECF0"

heating_colors <- c(
  "Heating share not reported" = "#AAB4C2",
  "Reported: below 20%" = "#70B8B5",
  "Reported: 20-79%" = "#238F91",
  "Reported: 80%+" = "#17324D"
)

# ------------------------------------------------------------
# 7. COMMON PLOT FUNCTIONS
# ------------------------------------------------------------

plot_points <- function(
    x, y, color,
    xlab, ylab, heading,
    ylim = NULL) {
  
  plot(
    x,
    y,
    pch = 21,
    bg = grDevices::adjustcolor(
      color,
      alpha.f = 0.65
    ),
    col = "white",
    cex = 1.35,
    xlab = xlab,
    ylab = ylab,
    main = heading,
    col.main = navy,
    cex.main = 1.05,
    bty = "l",
    las = 1,
    ylim = ylim
  )
  
  grid(
    col = light,
    lty = 1
  )
  
  points(
    x,
    y,
    pch = 21,
    bg = grDevices::adjustcolor(
      color,
      alpha.f = 0.65
    ),
    col = "white",
    cex = 1.35
  )
}

add_lm <- function(x, y, color) {
  
  ok <- is.finite(x) & is.finite(y)
  
  if (sum(ok) < 5) {
    return(invisible(NULL))
  }
  
  fit <- lm(y[ok] ~ x[ok])
  
  abline(
    fit,
    col = color,
    lwd = 2.6
  )
  
  invisible(fit)
}

correlation <- function(x, y) {
  
  ok <- is.finite(x) & is.finite(y)
  
  if (sum(ok) < 4) {
    return(NA_real_)
  }
  
  cor(
    x[ok],
    y[ok],
    method = "pearson"
  )
}

# ------------------------------------------------------------
# 8. FIGURE 1 - HOUSEHOLD CARBON PARADOX
# ------------------------------------------------------------

draw_paradox <- function() {
  
  old <- par(no.readonly = TRUE)
  on.exit(par(old), add = TRUE)
  
  par(
    mfrow = c(1, 2),
    mar = c(6.5, 5.5, 4, 1.5),
    oma = c(3, 0, 2.5, 0)
  )
  
  # A. PARTIAL CARBON PER DWELLING
  
  plot_points(
    x = analysis$household_size,
    y = analysis$carbon_t,
    color = teal,
    xlab = "Average household size",
    ylab = "Partial t CO2e per dwelling/year",
    heading = "A | Dwelling-based carbon"
  )
  
  add_lm(
    analysis$household_size,
    analysis$carbon_t,
    navy
  )
  
  r_dwelling <- correlation(
    analysis$household_size,
    analysis$carbon_t
  )
  
  legend(
    "topleft",
    legend = paste0(
      "Pearson r = ",
      sprintf("%.3f", r_dwelling)
    ),
    bty = "n",
    cex = 0.85,
    text.col = navy
  )
  
  # B. EXPERIMENTAL RESIDENT PROXY
  
  proxy_data <- analysis |>
    filter(
      is.finite(carbon_resident_proxy)
    )
  
  plot_points(
    x = proxy_data$household_size,
    y = proxy_data$carbon_resident_proxy,
    color = coral,
    xlab = "Average household size",
    ylab = "Experimental t CO2e/resident proxy",
    heading = "B | Resident-normalized proxy"
  )
  
  add_lm(
    proxy_data$household_size,
    proxy_data$carbon_resident_proxy,
    coral
  )
  
  r_proxy <- correlation(
    proxy_data$household_size,
    proxy_data$carbon_resident_proxy
  )
  
  legend(
    "topright",
    legend = paste0(
      "Pearson r = ",
      sprintf("%.3f", r_proxy)
    ),
    bty = "n",
    cex = 0.85,
    text.col = navy
  )
  
  mtext(
    "LEIDEN | HOUSEHOLD SIZE AND PARTIAL CARBON",
    outer = TRUE,
    side = 3,
    line = 0.5,
    cex = 1.25,
    font = 2,
    col = navy
  )
  
  mtext(
    paste(
      "CBS 2024 |",
      nrow(analysis),
      "neighborhoods |",
      "Resident proxy = dwelling mean x housing stock / population"
    ),
    outer = TRUE,
    side = 1,
    line = 1.1,
    cex = 0.75,
    col = muted
  )
  
  mtext(
    paste(
      "Proxy is not measured per-capita emissions;",
      "district-heating emissions excluded."
    ),
    outer = TRUE,
    side = 1,
    line = 2.2,
    cex = 0.75,
    col = muted
  )
}

paradox_path <- paste0(
  "outputs/figures/",
  "16_household_carbon_paradox.png"
)

png(
  paradox_path,
  width = 3500,
  height = 1750,
  res = 230,
  bg = "white"
)

draw_paradox()
dev.off()

cat(
  "FIGURE 1 SAVED:",
  paradox_path,
  "\n"
)

# ------------------------------------------------------------
# 9. FIGURE 2 - HOUSING, HEATING AND CARBON
# ------------------------------------------------------------

draw_housing <- function() {
  
  old <- par(no.readonly = TRUE)
  on.exit(par(old), add = TRUE)
  
  par(
    mar = c(6.5, 6, 4.5, 2),
    oma = c(3, 1, 3, 1)
  )
  
  point_colors <- heating_colors[
    analysis$heating_group
  ]
  
  plot(
    analysis$multifamily,
    analysis$carbon_t,
    type = "n",
    xlab = "Multifamily housing share (%)",
    ylab = "Partial t CO2e per dwelling/year",
    main = "Housing composition and partial residential carbon",
    col.main = navy,
    cex.main = 1.15,
    bty = "l",
    las = 1
  )
  
  grid(
    col = light,
    lty = 1
  )
  
  points(
    analysis$multifamily,
    analysis$carbon_t,
    pch = 21,
    bg = grDevices::adjustcolor(
      point_colors,
      alpha.f = 0.8
    ),
    col = "white",
    cex = 1.65
  )
  
  add_lm(
    analysis$multifamily,
    analysis$carbon_t,
    coral
  )
  
  legend(
    "topright",
    legend = names(heating_colors),
    pt.bg = unname(heating_colors),
    pch = 21,
    pt.cex = 1.4,
    col = "white",
    bty = "n",
    cex = 0.8,
    title = "District-heating coverage"
  )
  
  mtext(
    "LEIDEN | HOUSING TYPE, HEATING AND CARBON",
    outer = TRUE,
    side = 3,
    line = 0.8,
    font = 2,
    cex = 1.2,
    col = navy
  )
  
  mtext(
    paste(
      "Each point represents one neighborhood.",
      "Line = unadjusted linear association."
    ),
    outer = TRUE,
    side = 1,
    line = 1.1,
    cex = 0.8,
    col = muted
  )
  
  mtext(
    paste(
      "District-heating emissions excluded;",
      "unreported heating share is unknown, not zero."
    ),
    outer = TRUE,
    side = 1,
    line = 2.2,
    cex = 0.8,
    col = muted
  )
}

housing_path <- paste0(
  "outputs/figures/",
  "17_housing_heating_carbon.png"
)

png(
  housing_path,
  width = 3000,
  height = 2000,
  res = 230,
  bg = "white"
)

draw_housing()
dev.off()

# Show the last figure in RStudio's Plots pane.
draw_housing()

cat(
  "FIGURE 2 SAVED AND DISPLAYED:",
  housing_path,
  "\n"
)

# ------------------------------------------------------------
# 10. STATISTICAL SUMMARY
# ------------------------------------------------------------

r_dwelling <- correlation(
  analysis$household_size,
  analysis$carbon_t
)

r_proxy <- correlation(
  analysis$household_size,
  analysis$carbon_resident_proxy
)

r_housing <- correlation(
  analysis$multifamily,
  analysis$carbon_t
)

denominator_summary <- data.frame(
  neighborhoods = nrow(analysis),
  valid_proxy = proxy_n,
  households_above_dwellings = sum(
    analysis$households > analysis$dwellings,
    na.rm = TRUE
  ),
  median_households_per_dwelling = median(
    analysis$households_per_dwelling,
    na.rm = TRUE
  )
)

write.csv(
  denominator_summary,
  "outputs/tables/phase_5c_denominator_summary.csv",
  row.names = FALSE
)

# ------------------------------------------------------------
# 11. FINAL REPORT
# ------------------------------------------------------------

report <- c(
  "LEIDEN HOUSEHOLD ENERGY & CARBON",
  "PHASE 5C - FINAL RESEARCH FIGURES",
  paste("Date:", Sys.Date()),
  "",
  "A. SAMPLE",
  paste("Neighborhoods:", nrow(analysis)),
  paste("Valid resident proxies:", proxy_n),
  "",
  "B. CORRELATIONS",
  sprintf(
    "Household size vs partial carbon/dwelling: %.4f",
    r_dwelling
  ),
  sprintf(
    "Household size vs resident proxy: %.4f",
    r_proxy
  ),
  sprintf(
    "Multifamily share vs partial carbon: %.4f",
    r_housing
  ),
  "",
  "C. DENOMINATOR AUDIT",
  capture.output(print(denominator_summary)),
  "",
  "D. INTERPRETATION",
  "The dwelling-based measure is a reported",
  "energy-derived partial carbon estimate.",
  "",
  "The resident proxy is calculated by multiplying",
  "average partial carbon per dwelling by CBS",
  "housing stock and dividing by CBS population.",
  "",
  "The proxy is NOT measured per-capita emissions.",
  "The numerator and denominator may represent",
  "different underlying statistical universes.",
  "",
  "A negative correlation with household size",
  "may arise mechanically from normalization.",
  "It cannot independently establish household",
  "economies of scale or causal effects.",
  "",
  "The multifamily relationship is observational.",
  "Heating infrastructure and housing type",
  "may be associated with one another.",
  "",
  "District-heating emissions are excluded.",
  "Unreported heating percentages are unknown.",
  "",
  "E. PUBLICATION DECISION",
  "Review both figures and denominator validity",
  "before including them in the final portfolio.",
  "",
  "END OF PHASE 5C REPORT"
)

report_path <- paste0(
  "outputs/reports/",
  "phase_5c_final_research_figures.txt"
)

writeLines(
  report,
  report_path
)

cat("\n")
cat(paste(report, collapse = "\n"))
cat("\n")

cat("\n=== PHASE 5C COMPLETE ===\n")
cat("=== PHASE 5C CONSOLE END ===\n")
