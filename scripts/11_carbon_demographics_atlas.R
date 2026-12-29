
# ============================================================
# LEIDEN HOUSEHOLD ENERGY, CARBON & URBAN FORM
# PHASE 3C - Carbon, demographics and heating infrastructure
# Script: scripts/11_carbon_demographics_atlas.R
# ============================================================

cat("\n=== PHASE 3C CONSOLE START ===\n")

# 1. Libraries and directories ------------------------------

library(sf)
library(dplyr)
library(readr)

dir.create("outputs/maps", recursive = TRUE,
           showWarnings = FALSE)
dir.create("outputs/figures", recursive = TRUE,
           showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE,
           showWarnings = FALSE)
dir.create("outputs/reports", recursive = TRUE,
           showWarnings = FALSE)
dir.create("docs", recursive = TRUE,
           showWarnings = FALSE)

# 2. Load the existing CBS/PDOK outputs ---------------------

geometry <- sf::st_read(
  "data/processed/leiden_2024_spatial.gpkg",
  layer = "leiden_buurten_2024",
  quiet = TRUE
)

carbon <- readr::read_csv(
  "data/processed/leiden_2024_partial_carbon.csv",
  show_col_types = FALSE
)

if (nrow(geometry) != 54 || nrow(carbon) != 54) {
  stop("Expected 54 geographic and 54 carbon records.")
}

if (anyDuplicated(geometry$WijkenEnBuurten) ||
    anyDuplicated(carbon$WijkenEnBuurten)) {
  stop("Duplicate CBS neighborhood codes.")
}

new_carbon_fields <- carbon |>
  dplyr::select(
    WijkenEnBuurten,
    partial_co2e_kg_per_dwelling,
    gas_co2e_kg_per_dwelling,
    grid_co2e_kg_per_dwelling,
    valid_carbon_proxy
  )

leiden <- geometry |>
  dplyr::left_join(
    new_carbon_fields,
    by = "WijkenEnBuurten",
    relationship = "one-to-one"
  ) |>
  sf::st_transform(28992)

if (any(!sf::st_is_valid(leiden))) {
  leiden <- sf::st_make_valid(leiden)
}

leiden$partial_tonnes <-
  leiden$partial_co2e_kg_per_dwelling / 1000

leiden$heat_80plus <-
  !is.na(leiden$district_heating_homes_pct) &
  leiden$district_heating_homes_pct >= 80

# 3. Define complete analysis sample -----------------------

analysis <- leiden |>
  dplyr::filter(
    valid_carbon_proxy,
    is.finite(partial_tonnes),
    is.finite(average_household_size),
    average_household_size > 0
  )

if (nrow(analysis) != 53) {
  stop("Expected 53 valid analytical neighborhoods.")
}

cat("Complete neighborhoods:", nrow(analysis), "\n")
cat(
  "District-heating percentages reported:",
  sum(!is.na(leiden$district_heating_homes_pct)),
  "\n"
)

# 4. Tie-preserving three-class classification --------------

# Quantile thresholds; all observations with identical
# values stay together in the same class.

make_terciles <- function(values) {
  
  q <- as.numeric(
    stats::quantile(
      values,
      probs = c(1 / 3, 2 / 3),
      na.rm = TRUE,
      type = 1
    )
  )
  
  if (q[1] >= q[2]) {
    stop(
      "Quantile thresholds are tied. ",
      "Review classifications before mapping."
    )
  }
  
  as.integer(
    cut(
      values,
      breaks = c(-Inf, q[1], q[2], Inf),
      labels = 1:3,
      include.lowest = TRUE
    )
  )
}

analysis$household_class <- make_terciles(
  analysis$average_household_size
)

analysis$carbon_class <- make_terciles(
  analysis$partial_tonnes
)

analysis$bivariate_class <- paste0(
  analysis$household_class,
  "-",
  analysis$carbon_class
)

# 5. Bivariate palette --------------------------------------

# Columns: household size, low to high.
# Rows: partial carbon proxy, low to high.

bivar_colors <- matrix(
  c(
    "#e8e8e8", "#ace4e4", "#5ac8c8",
    "#dfb0d6", "#a5add3", "#5698b9",
    "#be64ac", "#8c62aa", "#3b4994"
  ),
  nrow = 3,
  byrow = TRUE
)

lookup <- c()

for (c in 1:3) {
  for (h in 1:3) {
    lookup[paste0(h, "-", c)] <- bivar_colors[c, h]
  }
}

classes <- sf::st_drop_geometry(analysis) |>
  dplyr::select(
    WijkenEnBuurten,
    household_class,
    carbon_class,
    bivariate_class
  )

map_data <- leiden |>
  dplyr::left_join(
    classes,
    by = "WijkenEnBuurten",
    relationship = "one-to-one"
  )

bivar_fill <- unname(
  lookup[map_data$bivariate_class]
)

bivar_fill[is.na(bivar_fill)] <- "#d5d5d5"

# 6. Map 1: Bivariate carbon × household size ----------------

bivar_path <- paste0(
  "outputs/maps/",
  "05_leiden_carbon_household_bivariate_2024.png"
)

png(
  bivar_path,
  width = 2800,
  height = 1850,
  res = 250,
  bg = "white"
)

layout(
  matrix(c(1, 2), nrow = 1),
  widths = c(4.1, 1.6)
)

par(mar = c(1, 1, 4, 1))

plot(
  sf::st_geometry(map_data),
  col = bivar_fill,
  border = "white",
  lwd = 0.65,
  axes = FALSE,
  main = "Leiden | Household Size and Partial Carbon"
)

mtext(
  "2024 | CBS neighborhoods | 53 usable observations",
  side = 3,
  line = 0.4,
  cex = 0.8
)

# Legend panel
par(mar = c(2, 1, 4, 1))

plot.new()
plot.window(
  xlim = c(-0.7, 4.6),
  ylim = c(-1.1, 5.5)
)

text(
  1.5, 5.0,
  "Bivariate legend",
  font = 2,
  cex = 1
)

for (c in 1:3) {
  for (h in 1:3) {
    rect(
      h - 1, c - 1, h, c,
      col = bivar_colors[c, h],
      border = "white"
    )
  }
}

text(1.5, -0.45, "Average household size", cex = 0.72)
text(0, -0.75, "Low", cex = 0.65)
text(3, -0.75, "High", cex = 0.65)

text(
  3.65, 1.5,
  "Partial CO2e",
  srt = 90,
  cex = 0.75
)

text(
  0, 4.1,
  "District heat excluded",
  adj = 0,
  cex = 0.72
)

text(
  0, 3.7,
  "Grey = unavailable",
  adj = 0,
  cex = 0.72
)

text(
  0, 3.35,
  "Three quantile classes",
  adj = 0,
  cex = 0.72
)

dev.off()

cat("MAP SAVED:", bivar_path, "\n")

# 7. Analyze district heating and partial carbon ------------

heat_data <- leiden |>
  dplyr::filter(
    is.finite(district_heating_homes_pct),
    is.finite(partial_tonnes)
  )

if (nrow(heat_data) < 5) {
  stop("Insufficient district-heating observations.")
}

heat_pearson <- cor(
  heat_data$district_heating_homes_pct,
  heat_data$partial_tonnes,
  method = "pearson"
)

heat_spearman <- cor(
  heat_data$district_heating_homes_pct,
  heat_data$partial_tonnes,
  method = "spearman"
)

# 8. Figure 2: District heat versus partial CO2e -------------

scatter_path <- paste0(
  "outputs/figures/",
  "09_district_heat_vs_partial_carbon.png"
)

png(
  scatter_path,
  width = 2300,
  height = 1600,
  res = 250,
  bg = "white"
)

par(mar = c(5.5, 5.5, 4.5, 2))

plot(
  heat_data$district_heating_homes_pct,
  heat_data$partial_tonnes,
  pch = 21,
  bg = "#277E84",
  col = "white",
  cex = 1.7,
  xlab = "Homes connected to district heating (%)",
  ylab = "Partial energy-related CO2e (t/dwelling/year)",
  main = "District Heating and Reported Carbon"
)

grid(col = "grey90")

points(
  heat_data$district_heating_homes_pct,
  heat_data$partial_tonnes,
  pch = 21,
  bg = "#277E84",
  col = "white",
  cex = 1.7
)

abline(
  lm(
    partial_tonnes ~ district_heating_homes_pct,
    data = sf::st_drop_geometry(heat_data)
  ),
  col = "#D65A43",
  lwd = 2.5
)

legend(
  "topright",
  legend = c(
    paste("n =", nrow(heat_data)),
    paste("Pearson r =", round(heat_pearson, 3)),
    "District heat emissions excluded"
  ),
  bty = "n",
  cex = 0.82
)

dev.off()

cat("FIGURE SAVED:", scatter_path, "\n")

# 9. Map 3: Carbon map with heating warning outlines --------

# Five fixed classes, in t CO2e per dwelling/year.
# These show the incomplete gas + grid electricity proxy.

carbon_breaks <- c(0, 0.8, 1.6, 2.4, 3.2, 4.0)

carbon_colors <- c(
  "#fff7bc",
  "#fec44f",
  "#fe9929",
  "#ec7014",
  "#993404"
)

carbon_groups <- cut(
  leiden$partial_tonnes,
  breaks = carbon_breaks,
  include.lowest = TRUE,
  labels = FALSE
)

carbon_fill <- carbon_colors[carbon_groups]
carbon_fill[is.na(carbon_fill)] <- "#d5d5d5"

warning_path <- paste0(
  "outputs/maps/",
  "06_leiden_partial_carbon_heat_warning_2024.png"
)

png(
  warning_path,
  width = 2800,
  height = 1850,
  res = 250,
  bg = "white"
)

layout(
  matrix(c(1, 2), nrow = 1),
  widths = c(4.2, 1.6)
)

par(mar = c(1, 1, 4, 1))

plot(
  sf::st_geometry(leiden),
  col = carbon_fill,
  border = "white",
  lwd = 0.6,
  axes = FALSE,
  main = "Leiden | Partial Residential Carbon, 2024"
)

# Outline neighborhoods with >=80% reported district heat.
# This does NOT imply zero heating emissions elsewhere.

if (any(leiden$heat_80plus)) {
  plot(
    sf::st_geometry(leiden[leiden$heat_80plus, ]),
    col = NA,
    border = "#252525",
    lwd = 3,
    add = TRUE
  )
}

mtext(
  "Gas + grid electricity only | District heat excluded",
  side = 3,
  line = 0.4,
  cex = 0.8
)

par(mar = c(2, 1, 4, 1))

plot.new()
plot.window(
  xlim = c(0, 1),
  ylim = c(0, 1)
)

legend(
  "center",
  legend = c(
    "0.0–0.8",
    "0.8–1.6",
    "1.6–2.4",
    "2.4–3.2",
    "3.2–4.0",
    "Unavailable"
  ),
  fill = c(carbon_colors, "#d5d5d5"),
  title = "t CO2e / dwelling / year",
  bty = "n",
  cex = 0.85
)

text(
  0.05, 0.15,
  "Black outline: >=80% district heat",
  adj = 0,
  cex = 0.65
)

text(
  0.05, 0.10,
  "Unreported heating share is unknown",
  adj = 0,
  cex = 0.65
)

dev.off()

cat("MAP SAVED:", warning_path, "\n")

# 10. Export neighborhood table -----------------------------

result_table <- sf::st_drop_geometry(map_data) |>
  dplyr::select(
    WijkenEnBuurten,
    average_household_size,
    population,
    multifamily_pct,
    solar_homes_pct,
    district_heating_homes_pct,
    partial_tonnes,
    heat_80plus,
    household_class,
    carbon_class,
    bivariate_class
  )

readr::write_csv(
  result_table,
  "outputs/tables/phase_3c_neighborhoods.csv"
)

# 11. Export updated spatial GeoPackage ---------------------

spatial_path <- paste0(
  "data/processed/",
  "leiden_2024_carbon_demographics.gpkg"
)

sf::st_write(
  map_data,
  spatial_path,
  layer = "leiden_carbon_demographics_2024",
  delete_dsn = TRUE,
  quiet = TRUE
)

# 12. Save limitation notes ---------------------------------

limitation_notes <- c(
  "PHASE 3C - MAP INTERPRETATION NOTES",
  "",
  "Carbon estimates are incomplete proxy measures.",
  "They combine reported average residential gas",
  "and electricity grid delivery using 2024 factors.",
  "",
  "Delivered district heating is not included.",
  "Black outlines show areas where reported district",
  "heating coverage is at least 80 percent.",
  "Missing district heating shares are not zero.",
  "",
  "The bivariate map uses neighborhood-level",
  "household-size and carbon-proxy terciles.",
  "Quantile boundaries preserve equal values.",
  "",
  "These measures are per dwelling, not per capita.",
  "Associations are ecological, not causal.",
  "No direct household carbon footprints are measured.",
  "",
  "END OF PHASE 3C NOTES"
)

writeLines(
  limitation_notes,
  "docs/phase_3c_map_limitations.txt"
)

# 13. Generate diagnostic report ----------------------------

report <- c(
  "LEIDEN HOUSEHOLD ENERGY & CARBON",
  "PHASE 3C - CARBON AND DEMOGRAPHICS ATLAS",
  paste("Date:", Sys.Date()),
  "",
  "A. COVERAGE",
  paste("Total polygons:", nrow(leiden)),
  paste("Complete bivariate observations:", nrow(analysis)),
  paste("District heating observations:", nrow(heat_data)),
  paste(
    "Neighborhoods with >=80% reported district heat:",
    sum(leiden$heat_80plus)
  ),
  "",
  "B. DISTRICT HEATING VS PARTIAL CARBON",
  paste("Pearson r:", round(heat_pearson, 4)),
  paste("Spearman rho:", round(heat_spearman, 4)),
  "",
  "C. CLASSIFICATION COUNTS",
  capture.output(
    print(
      table(
        Household = analysis$household_class,
        Carbon = analysis$carbon_class
      )
    )
  ),
  "",
  "D. OUTPUT FIGURES",
  "05_leiden_carbon_household_bivariate_2024.png",
  "09_district_heat_vs_partial_carbon.png",
  "06_leiden_partial_carbon_heat_warning_2024.png",
  "",
  "E. RESEARCH CAUTIONS",
  "Carbon estimates exclude delivered district heat.",
  "District-heating correlation uses reporting areas only.",
  "Household-size classes are neighborhood-level.",
  "Quantile classes are relative, not equal intervals.",
  "No causal or complete-footprint claim is justified.",
  "",
  "END OF PHASE 3C REPORT"
)

writeLines(
  report,
  "outputs/reports/phase_3c_diagnostics.txt"
)

cat("\n=== PHASE 3C COMPLETE ===\n")
cat("=== PHASE 3C CONSOLE END ===\n")
