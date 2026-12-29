
# ============================================================
# LEIDEN HOUSEHOLD ENERGY & CARBON
# PHASE 2C - Bivariate Mapping and Spatial Diagnostics
#
# Script: scripts/08_spatial_diagnostics.R
# Data year: 2024
# Sources: CBS and PDOK
# ============================================================

cat("\n=== PHASE 2C CONSOLE START ===\n")

# ------------------------------------------------------------
# 1. PACKAGES
# ------------------------------------------------------------

packages <- c(
  "sf",
  "spdep",
  "dplyr",
  "readr"
)

missing_packages <- setdiff(
  packages,
  rownames(installed.packages())
)

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

invisible(lapply(
  packages,
  library,
  character.only = TRUE
))

# ------------------------------------------------------------
# 2. DIRECTORIES
# ------------------------------------------------------------

dir.create(
  "outputs/maps",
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

dir.create(
  "outputs/reports",
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------
# 3. READ VERIFIED SPATIAL DATA
# ------------------------------------------------------------

gpkg_path <- "data/processed/leiden_2024_spatial.gpkg"

if (!file.exists(gpkg_path)) {
  stop("Missing spatial GeoPackage. Run Phase 1F first.")
}

leiden <- sf::st_read(
  gpkg_path,
  layer = "leiden_buurten_2024",
  quiet = TRUE
)

if (nrow(leiden) != 54) {
  stop("Expected exactly 54 Leiden neighborhood polygons.")
}

if (anyDuplicated(leiden$WijkenEnBuurten)) {
  stop("Duplicate CBS neighborhood codes found.")
}

leiden <- sf::st_transform(
  leiden,
  crs = 28992
)

if (any(!sf::st_is_valid(leiden))) {
  leiden <- sf::st_make_valid(leiden)
}

cat("Loaded neighborhoods:", nrow(leiden), "\n")

# ------------------------------------------------------------
# 4. DEFINE ANALYSIS SAMPLE
# ------------------------------------------------------------

required_variables <- c(
  "average_household_size",
  "electricity_kwh_dwelling",
  "net_electricity_kwh_dwelling",
  "multifamily_pct",
  "solar_homes_pct"
)

missing_columns <- setdiff(
  required_variables,
  names(leiden)
)

if (length(missing_columns) > 0) {
  stop(
    "Missing columns: ",
    paste(missing_columns, collapse = ", ")
  )
}

analysis <- leiden |>
  dplyr::filter(
    valid_core,
    dplyr::if_all(
      dplyr::all_of(required_variables),
      ~ is.finite(.x)
    ),
    average_household_size > 0,
    electricity_kwh_dwelling >= 0,
    net_electricity_kwh_dwelling >= 0,
    multifamily_pct >= 0,
    multifamily_pct <= 100,
    solar_homes_pct >= 0,
    solar_homes_pct <= 100
  )

if (nrow(analysis) < 30) {
  stop("Fewer than 30 usable neighborhoods.")
}

cat(
  "Complete analysis sample:",
  nrow(analysis),
  "neighborhoods\n"
)

# ------------------------------------------------------------
# 5. REFIT THE PHASE 2B ADJUSTED MODEL
# ------------------------------------------------------------

m3 <- lm(
  electricity_kwh_dwelling ~
    average_household_size +
    multifamily_pct +
    solar_homes_pct,
  data = sf::st_drop_geometry(analysis)
)

analysis$residual_kwh <- as.numeric(
  residuals(m3)
)

analysis$predicted_kwh <- as.numeric(
  fitted(m3)
)

cat(
  "Adjusted model R-squared:",
  round(summary(m3)$r.squared, 4),
  "\n"
)

# ------------------------------------------------------------
# 6. SPATIAL NEIGHBOR STRUCTURE
# ------------------------------------------------------------

# Queen contiguity:
# Neighborhoods are adjacent when their polygons touch.

neighbors <- spdep::poly2nb(
  analysis,
  queen = TRUE
)

neighbor_count <- spdep::card(neighbors)

isolated_count <- sum(
  neighbor_count == 0
)

cat(
  "Isolated neighborhoods:",
  isolated_count,
  "\n"
)

# Zero-policy keeps isolated areas in the sample rather than
# silently dropping them. Spatial weight assumptions must
# be disclosed in the final report.

if (sum(neighbor_count > 0) < 2) {
  stop("Too few connected neighborhoods for Moran's I.")
}

spatial_weights <- spdep::nb2listw(
  neighbors,
  style = "W",
  zero.policy = TRUE
)

# ------------------------------------------------------------
# 7. MORAN'S I: PERMUTATION TESTS
# ------------------------------------------------------------

set.seed(20261228)

moran_electricity <- spdep::moran.mc(
  analysis$electricity_kwh_dwelling,
  spatial_weights,
  nsim = 999,
  alternative = "two.sided",
  zero.policy = TRUE
)

moran_residuals <- spdep::moran.mc(
  analysis$residual_kwh,
  spatial_weights,
  nsim = 999,
  alternative = "two.sided",
  zero.policy = TRUE
)

cat("Moran's I tests completed.\n")

# ------------------------------------------------------------
# 8. BIVARIATE CLASSIFICATION
# ------------------------------------------------------------

# Three equal-count groups along each axis.
# Each neighborhood receives a 3 x 3 combination.
#
# Important:
# Ties may be divided between classes by ntile().
# These are relative rankings, not numerical intervals.

analysis$household_class <- dplyr::ntile(
  analysis$average_household_size,
  3
)

analysis$electricity_class <- dplyr::ntile(
  analysis$electricity_kwh_dwelling,
  3
)

analysis$bivariate_class <- paste0(
  analysis$household_class,
  "-",
  analysis$electricity_class
)

# Rows = electricity low to high.
# Columns = household size low to high.

bivariate_palette <- matrix(
  c(
    "#e8e8e8", "#ace4e4", "#5ac8c8",
    "#dfb0d6", "#a5add3", "#5698b9",
    "#be64ac", "#8c62aa", "#3b4994"
  ),
  nrow = 3,
  ncol = 3,
  byrow = TRUE
)

palette_lookup <- c()

for (e in 1:3) {
  for (h in 1:3) {
    palette_lookup[
      paste0(h, "-", e)
    ] <- bivariate_palette[e, h]
  }
}

# ------------------------------------------------------------
# 9. JOIN RESULTS BACK TO ALL 54 NEIGHBORHOODS
# ------------------------------------------------------------

analysis_columns <- sf::st_drop_geometry(
  analysis
) |>
  dplyr::select(
    WijkenEnBuurten,
    household_class,
    electricity_class,
    bivariate_class,
    residual_kwh,
    predicted_kwh
  )

map_data <- leiden |>
  dplyr::left_join(
    analysis_columns,
    by = "WijkenEnBuurten",
    relationship = "one-to-one"
  )

map_data$bivariate_color <- unname(
  palette_lookup[map_data$bivariate_class]
)

map_data$bivariate_color[
  is.na(map_data$bivariate_color)
] <- "#d5d5d5"

# ------------------------------------------------------------
# 10. FIGURE 1 - BIVARIATE LEIDEN MAP
# ------------------------------------------------------------

bivariate_path <- paste0(
  "outputs/maps/",
  "leiden_bivariate_energy_2024.png"
)

png(
  filename = bivariate_path,
  width = 2800,
  height = 1900,
  res = 250,
  bg = "white"
)

layout(
  matrix(c(1, 2), nrow = 1),
  widths = c(4, 1.6)
)

# Main map

par(
  mar = c(1, 1, 4, 1)
)

plot(
  sf::st_geometry(map_data),
  col = map_data$bivariate_color,
  border = "white",
  lwd = 0.65,
  axes = FALSE,
  main = "Leiden: Household Size and Electricity Delivery"
)

mtext(
  "CBS neighborhoods, 2024 | 53 usable observations",
  side = 3,
  line = 0.4,
  cex = 0.85
)

# Bivariate legend panel

par(
  mar = c(2, 1, 4, 1)
)

plot.new()

plot.window(
  xlim = c(-0.6, 4.3),
  ylim = c(-0.9, 5.2)
)

text(
  1.5, 4.8,
  "Bivariate legend",
  font = 2,
  cex = 1
)

for (e in 1:3) {
  for (h in 1:3) {
    rect(
      xleft = h - 1,
      ybottom = e - 1,
      xright = h,
      ytop = e,
      col = bivariate_palette[e, h],
      border = "white"
    )
  }
}

text(
  1.5, -0.4,
  "Household size",
  cex = 0.8
)

text(
  0, -0.7,
  "Low",
  cex = 0.65
)

text(
  3, -0.7,
  "High",
  cex = 0.65
)

text(
  3.55, 1.5,
  "Electricity",
  srt = 90,
  cex = 0.8
)

text(
  -0.3, 0.5,
  "Low",
  srt = 90,
  cex = 0.65
)

text(
  -0.3, 2.5,
  "High",
  srt = 90,
  cex = 0.65
)

text(
  0, 3.5,
  "Grey = missing data",
  adj = 0,
  cex = 0.75
)

text(
  0, 3.9,
  "Three equal-count classes",
  adj = 0,
  cex = 0.75
)

text(
  0, 4.2,
  "for each variable",
  adj = 0,
  cex = 0.75
)

dev.off()

cat("FIGURE SAVED: ", bivariate_path, "\n", sep = "")

# ------------------------------------------------------------
# 11. FIGURE 2 - GROSS VS NET ELECTRICITY
# ------------------------------------------------------------

analysis$delivery_gap_kwh <-
  analysis$electricity_kwh_dwelling -
  analysis$net_electricity_kwh_dwelling

# The delivery gap is NOT total solar electricity generation.
# It is a difference between CBS delivery measures.
# It can reflect grid export/netting and data definitions.

solar_palette <- colorRampPalette(
  c("#e3f2fd", "#1976a3", "#08306b")
)(100)

solar_range <- range(
  analysis$solar_homes_pct,
  na.rm = TRUE
)

if (diff(solar_range) == 0) {
  
  solar_index <- rep(
    50L,
    nrow(analysis)
  )
  
} else {
  
  solar_index <- 1L + floor(
    99 * (
      analysis$solar_homes_pct -
        solar_range[1]
    ) / diff(solar_range)
  )
  
}

solar_index <- pmax(
  1L,
  pmin(100L, solar_index)
)

gross_net_path <- paste0(
  "outputs/figures/",
  "08_gross_vs_net_electricity.png"
)

png(
  filename = gross_net_path,
  width = 2400,
  height = 1750,
  res = 250,
  bg = "white"
)

par(
  mar = c(5.5, 5.5, 4.5, 2)
)

plot(
  analysis$electricity_kwh_dwelling,
  analysis$net_electricity_kwh_dwelling,
  pch = 21,
  bg = solar_palette[solar_index],
  col = "white",
  cex = 1.8,
  xlab = "Average electricity delivery (kWh/dwelling)",
  ylab = "Average net delivery (kWh/dwelling)",
  main = "Gross vs Net Residential Electricity Delivery"
)

grid(
  col = "grey90"
)

points(
  analysis$electricity_kwh_dwelling,
  analysis$net_electricity_kwh_dwelling,
  pch = 21,
  bg = solar_palette[solar_index],
  col = "white",
  cex = 1.8
)

abline(
  a = 0,
  b = 1,
  lty = 2,
  col = "grey45",
  lwd = 2
)

legend(
  "topleft",
  legend = c(
    "Lower solar-equipped housing share",
    "Higher solar-equipped housing share",
    "Equal gross and net delivery"
  ),
  pch = c(21, 21, NA),
  pt.bg = c(
    solar_palette[1],
    solar_palette[100],
    NA
  ),
  lty = c(NA, NA, 2),
  col = c("white", "white", "grey45"),
  bty = "n",
  cex = 0.8
)

dev.off()

cat("FIGURE SAVED: ", gross_net_path, "\n", sep = "")

# ------------------------------------------------------------
# 12. FIGURE 3 - REGRESSION RESIDUAL MAP
# ------------------------------------------------------------

max_abs <- max(
  abs(analysis$residual_kwh),
  na.rm = TRUE
)

if (max_abs <= 0) {
  stop("Residuals have no variation.")
}

residual_breaks <- seq(
  -max_abs - 0.001,
  max_abs + 0.001,
  length.out = 6
)

residual_palette <- c(
  "#b2182b",
  "#ef8a62",
  "#f7f7f7",
  "#67a9cf",
  "#2166ac"
)

map_data$residual_class <- cut(
  map_data$residual_kwh,
  breaks = residual_breaks,
  labels = FALSE,
  include.lowest = TRUE
)

residual_colors <- residual_palette[
  map_data$residual_class
]

residual_colors[
  is.na(residual_colors)
] <- "#d5d5d5"

residual_map_path <- paste0(
  "outputs/maps/",
  "leiden_model_residuals_2024.png"
)

png(
  filename = residual_map_path,
  width = 2600,
  height = 1900,
  res = 250,
  bg = "white"
)

par(
  mar = c(2, 2, 4, 2)
)

plot(
  sf::st_geometry(map_data),
  col = residual_colors,
  border = "white",
  lwd = 0.7,
  axes = FALSE,
  main = "Leiden: Where Does the Adjusted Model Miss?"
)

legend(
  "bottomleft",
  legend = c(
    "Much lower than predicted",
    "Moderately lower",
    "Near prediction",
    "Moderately higher",
    "Much higher",
    "Unavailable"
  ),
  fill = c(
    residual_palette,
    "#d5d5d5"
  ),
  bty = "n",
  cex = 0.8
)

dev.off()

cat("FIGURE SAVED: ", residual_map_path, "\n", sep = "")

# ------------------------------------------------------------
# 13. EXPORT NEIGHBORHOOD DIAGNOSTICS
# ------------------------------------------------------------

diagnostics <- sf::st_drop_geometry(
  analysis
) |>
  dplyr::select(
    WijkenEnBuurten,
    average_household_size,
    electricity_kwh_dwelling,
    net_electricity_kwh_dwelling,
    multifamily_pct,
    solar_homes_pct,
    delivery_gap_kwh,
    predicted_kwh,
    residual_kwh,
    household_class,
    electricity_class,
    bivariate_class
  )

readr::write_csv(
  diagnostics,
  "outputs/tables/phase_2c_neighborhood_diagnostics.csv"
)

# ------------------------------------------------------------
# 14. SAVE SPATIAL RESULTS AS GEOPACKAGE
# ------------------------------------------------------------

spatial_output <- paste0(
  "data/processed/",
  "leiden_2024_spatial_diagnostics.gpkg"
)

if (file.exists(spatial_output)) {
  file.remove(spatial_output)
}

sf::st_write(
  map_data,
  spatial_output,
  layer = "leiden_energy_diagnostics_2024",
  quiet = TRUE
)

cat("Spatial diagnostics GeoPackage saved.\n")

# ------------------------------------------------------------
# 15. WRITE DIAGNOSTIC REPORT
# ------------------------------------------------------------

report <- c(
  "LEIDEN HOUSEHOLD ENERGY & CARBON",
  "PHASE 2C - SPATIAL DIAGNOSTICS",
  paste("Date:", Sys.Date()),
  "",
  "A. SAMPLE AND GEOMETRY",
  paste("Total neighborhoods:", nrow(leiden)),
  paste("Complete observations:", nrow(analysis)),
  paste("Isolated neighborhoods:", isolated_count),
  paste(
    "Invalid geometries:",
    sum(!sf::st_is_valid(analysis))
  ),
  "",
  "B. MORAN'S I - ELECTRICITY DELIVERY",
  capture.output(
    print(moran_electricity)
  ),
  "",
  "C. MORAN'S I - ADJUSTED MODEL RESIDUALS",
  capture.output(
    print(moran_residuals)
  ),
  "",
  "D. GROSS VS NET ELECTRICITY",
  paste(
    "Mean delivery gap (kWh/dwelling):",
    round(
      mean(analysis$delivery_gap_kwh),
      2
    )
  ),
  paste(
    "Median delivery gap (kWh/dwelling):",
    round(
      median(analysis$delivery_gap_kwh),
      2
    )
  ),
  paste(
    "Correlation between solar share and delivery gap:",
    round(
      cor(
        analysis$solar_homes_pct,
        analysis$delivery_gap_kwh
      ),
      4
    )
  ),
  "",
  "E. ADJUSTED MODEL",
  paste(
    "Model R-squared:",
    round(
      summary(m3)$r.squared,
      4
    )
  ),
  paste(
    "Household-size coefficient:",
    round(
      coef(m3)["average_household_size"],
      3
    )
  ),
  "",
  "F. METHODOLOGICAL LIMITATIONS",
  "Neighborhood-level associations only.",
  "Queen-contiguity spatial weights used.",
  "Isolated polygons receive zero spatial lag.",
  "Moran tests use 999 random permutations.",
  "Bivariate categories use equal-count groups.",
  "Ties may be divided between categories.",
  "Electricity delivery is not total electricity use.",
  "Gross-minus-net is not measured solar generation.",
  "Spatial clustering does not establish causation.",
  "Carbon emissions have not yet been estimated.",
  "",
  "END OF PHASE 2C REPORT"
)

writeLines(
  report,
  "outputs/reports/phase_2c_diagnostics.txt"
)

# ------------------------------------------------------------
# 16. FINISH
# ------------------------------------------------------------

cat("\n=== PHASE 2C COMPLETE ===\n")
cat("=== PHASE 2C CONSOLE END ===\n")
