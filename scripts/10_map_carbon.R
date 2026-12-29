
# ============================================================
# LEIDEN HOUSEHOLD ENERGY, CARBON & URBAN FORM
# PHASE 3B - Carbon Atlas
# Script: scripts/10_map_carbon.R
# ============================================================

cat("\n=== PHASE 3B CONSOLE START ===\n")

# 1. Packages -----------------------------------------------

packages <- c("sf", "dplyr", "readr")

missing <- setdiff(
  packages,
  rownames(installed.packages())
)

if (length(missing) > 0) {
  install.packages(missing)
}

invisible(lapply(
  packages, library, character.only = TRUE
))

# 2. Directories --------------------------------------------

dir.create("outputs/maps", recursive = TRUE,
           showWarnings = FALSE)
dir.create("outputs/reports", recursive = TRUE,
           showWarnings = FALSE)
dir.create("data/processed", recursive = TRUE,
           showWarnings = FALSE)
dir.create("docs", recursive = TRUE,
           showWarnings = FALSE)

# 3. Read validated carbon and spatial datasets -------------

carbon <- readr::read_csv(
  "data/processed/leiden_2024_partial_carbon.csv",
  show_col_types = FALSE
)

geometry <- sf::st_read(
  "data/processed/leiden_2024_spatial.gpkg",
  layer = "leiden_buurten_2024",
  quiet = TRUE
)

stopifnot(
  nrow(carbon) == 54,
  nrow(geometry) == 54,
  !anyDuplicated(carbon$WijkenEnBuurten),
  !anyDuplicated(geometry$WijkenEnBuurten)
)

# Select only the new carbon fields to avoid duplicated
# columns already present in the spatial GeoPackage.

carbon_fields <- carbon |>
  dplyr::select(
    WijkenEnBuurten,
    gas_co2e_kg_per_dwelling,
    grid_co2e_kg_per_dwelling,
    partial_co2e_kg_per_dwelling,
    partial_net_scenario_kg_per_dwelling,
    valid_carbon_proxy,
    district_heating_material,
    zero_gas_flag
  )

leiden <- geometry |>
  dplyr::left_join(
    carbon_fields,
    by = "WijkenEnBuurten",
    relationship = "one-to-one"
  ) |>
  sf::st_transform(28992)

if (nrow(leiden) != 54 ||
    sum(leiden$valid_carbon_proxy) != 53) {
  stop("Unexpected carbon or spatial coverage.")
}

if (any(!sf::st_is_valid(leiden))) {
  leiden <- sf::st_make_valid(leiden)
}

cat("Matched 54 official Leiden polygons.\n")

# 4. Create a reusable publication-style map function -------

# Maps use five numerical intervals.
# Missing values are grey.
# Legends are separate from the map itself.

make_carbon_map <- function(
    variable,
    title,
    subtitle,
    output_file,
    palette
) {
  
  values <- leiden[[variable]]
  
  valid <- values[is.finite(values)]
  
  if (length(valid) < 2 ||
      diff(range(valid)) <= 0) {
    stop("Insufficient variation for ", variable)
  }
  
  # Human-readable class boundaries.
  breaks <- pretty(
    range(valid),
    n = 5
  )
  
  breaks <- sort(unique(breaks))
  
  if (length(breaks) < 3) {
    stop("Too few numerical breaks.")
  }
  
  # Ensure all observations fall within boundaries.
  breaks[1] <- min(
    breaks[1],
    min(valid) - 0.001
  )
  
  breaks[length(breaks)] <- max(
    breaks[length(breaks)],
    max(valid) + 0.001
  )
  
  n_classes <- length(breaks) - 1
  
  colors <- grDevices::colorRampPalette(
    palette
  )(n_classes)
  
  classes <- cut(
    values,
    breaks = breaks,
    include.lowest = TRUE,
    labels = FALSE
  )
  
  fill_colors <- colors[classes]
  fill_colors[is.na(fill_colors)] <- "#D9D9D9"
  
  # Convert kg to metric tonnes for legend labels.
  legend_labels <- vapply(
    seq_len(n_classes),
    function(i) {
      sprintf(
        "%.2f–%.2f",
        breaks[i] / 1000,
        breaks[i + 1] / 1000
      )
    },
    character(1)
  )
  
  png(
    filename = output_file,
    width = 2800,
    height = 1900,
    res = 250,
    bg = "white"
  )
  
  layout(
    matrix(c(1, 2), nrow = 1),
    widths = c(4.2, 1.45)
  )
  
  # Main geographic panel.
  par(mar = c(1, 1, 4, 1))
  
  plot(
    sf::st_geometry(leiden),
    col = fill_colors,
    border = "#FFFFFF",
    lwd = 0.65,
    axes = FALSE,
    main = title
  )
  
  mtext(
    subtitle,
    side = 3,
    line = 0.3,
    cex = 0.8
  )
  
  # Separate numerical legend panel.
  par(mar = c(2, 0, 4, 1))
  
  plot.new()
  
  legend(
    "center",
    legend = c(
      legend_labels,
      "Unavailable"
    ),
    fill = c(
      colors,
      "#D9D9D9"
    ),
    title = "t CO2e / dwelling / year",
    bty = "n",
    cex = 0.85,
    pt.cex = 1.2
  )
  
  dev.off()
  
  cat("MAP SAVED:", output_file, "\n")
  
  invisible(data.frame(
    lower_kg = head(breaks, -1),
    upper_kg = tail(breaks, -1)
  ))
}

# 5. Map 1: Gas-related emissions ----------------------------

gas_breaks <- make_carbon_map(
  variable = "gas_co2e_kg_per_dwelling",
  title = "Leiden | Residential Gas-Related CO2e",
  subtitle = "2024 | WTW estimate from reported natural gas",
  output_file = paste0(
    "outputs/maps/",
    "01_leiden_gas_co2e_2024.png"
  ),
  palette = c(
    "#fff7ec",
    "#fdbb84",
    "#b30000"
  )
)

# 6. Map 2: Grid-electricity emissions -----------------------

electricity_breaks <- make_carbon_map(
  variable = "grid_co2e_kg_per_dwelling",
  title = "Leiden | Grid-Electricity-Related CO2e",
  subtitle = "2024 | WTW estimate from grid delivery",
  output_file = paste0(
    "outputs/maps/",
    "02_leiden_grid_co2e_2024.png"
  ),
  palette = c(
    "#f7fbff",
    "#6baed6",
    "#08306b"
  )
)

# 7. Map 3: Combined partial emissions -----------------------

combined_breaks <- make_carbon_map(
  variable = "partial_co2e_kg_per_dwelling",
  title = "Leiden | Partial Residential Energy CO2e",
  subtitle = paste(
    "2024 | Natural gas + grid electricity;",
    "district heat excluded"
  ),
  output_file = paste0(
    "outputs/maps/",
    "03_leiden_partial_co2e_2024.png"
  ),
  palette = c(
    "#ffffcc",
    "#fd8d3c",
    "#800026"
  )
)

# 8. Map 4: District-heating coverage ------------------------

# Critical contextual map:
# Missing coverage is NOT interpreted as 0%.
# The dataset reports a percentage in 18 neighborhoods.

heat_values <- leiden$district_heating_homes_pct

heat_breaks <- c(0, 20, 40, 60, 80, 100)

heat_colors <- c(
  "#edf8fb",
  "#b2e2e2",
  "#66c2a4",
  "#2ca25f",
  "#006d2c"
)

heat_class <- cut(
  heat_values,
  breaks = heat_breaks,
  include.lowest = TRUE,
  labels = FALSE
)

heat_fill <- heat_colors[heat_class]
heat_fill[is.na(heat_fill)] <- "#D9D9D9"

heat_output <- paste0(
  "outputs/maps/",
  "04_leiden_district_heating_2024.png"
)

png(
  filename = heat_output,
  width = 2800,
  height = 1900,
  res = 250,
  bg = "white"
)

layout(
  matrix(c(1, 2), nrow = 1),
  widths = c(4.2, 1.45)
)

par(mar = c(1, 1, 4, 1))

plot(
  sf::st_geometry(leiden),
  col = heat_fill,
  border = "white",
  lwd = 0.65,
  axes = FALSE,
  main = "Leiden | District-Heating Coverage"
)

mtext(
  "CBS neighborhoods, 2024 | Reported percentage of homes",
  side = 3,
  line = 0.3,
  cex = 0.8
)

par(mar = c(2, 0, 4, 1))

plot.new()

legend(
  "center",
  legend = c(
    "0–20%",
    "20–40%",
    "40–60%",
    "60–80%",
    "80–100%",
    "Not reported"
  ),
  fill = c(
    heat_colors,
    "#D9D9D9"
  ),
  title = "Homes with district heat",
  bty = "n",
  cex = 0.85
)

dev.off()

cat("MAP SAVED:", heat_output, "\n")

# 9. Save spatial dataset for future QGIS use ----------------

output_gpkg <- paste0(
  "data/processed/",
  "leiden_2024_carbon_atlas.gpkg"
)

if (file.exists(output_gpkg)) {
  file.remove(output_gpkg)
}

sf::st_write(
  leiden,
  output_gpkg,
  layer = "leiden_carbon_2024",
  quiet = TRUE
)

# 10. Save map caveats ---------------------------------------

caveats <- c(
  "LEIDEN HOUSEHOLD ENERGY & CARBON",
  "PHASE 3B - MAP INTERPRETATION CAVEATS",
  "",
  "The carbon maps are partial estimates, not",
  "complete residential carbon footprints.",
  "",
  "Gas maps represent the reported natural gas",
  "component using a 2024 Dutch WTW factor.",
  "",
  "Grid electricity maps represent delivered",
  "electricity using a national-average factor.",
  "",
  "The combined map omits emissions from",
  "district heating and on-site energy use.",
  "",
  "District heat is particularly important:",
  "several apparently low-carbon neighborhoods",
  "report very high district-heating coverage.",
  "",
  "Unreported district-heating percentages",
  "must not be interpreted as zero.",
  "",
  "Results are averages per dwelling, not",
  "neighborhood totals or per-person footprints.",
  "",
  "No causal claims are justified.",
  "",
  "END OF CAVEATS"
)

writeLines(
  caveats,
  "docs/phase_3b_map_caveats.txt"
)

# 11. Write diagnostics --------------------------------------

valid <- leiden |>
  dplyr::filter(valid_carbon_proxy)

report <- c(
  "LEIDEN HOUSEHOLD ENERGY & CARBON",
  "PHASE 3B - CARBON ATLAS VALIDATION",
  paste("Date:", Sys.Date()),
  "",
  "A. GEOGRAPHIC COVERAGE",
  paste("Total neighborhoods:", nrow(leiden)),
  paste("Valid carbon records:", nrow(valid)),
  paste(
    "Reported district-heating percentages:",
    sum(!is.na(leiden$district_heating_homes_pct))
  ),
  "",
  "B. COMBINED PARTIAL EMISSIONS",
  paste(
    "Minimum, kg CO2e/dwelling:",
    round(min(valid$partial_co2e_kg_per_dwelling))
  ),
  paste(
    "Median, kg CO2e/dwelling:",
    round(median(valid$partial_co2e_kg_per_dwelling))
  ),
  paste(
    "Maximum, kg CO2e/dwelling:",
    round(max(valid$partial_co2e_kg_per_dwelling))
  ),
  "",
  "C. DISTRICT-HEATING CAVEAT",
  "Low gas-related estimates do not imply",
  "low total heating emissions.",
  "Delivered district-heat energy is not included.",
  "Missing district-heating percentages are unknown.",
  "",
  "D. GENERATED MAPS",
  "01_leiden_gas_co2e_2024.png",
  "02_leiden_grid_co2e_2024.png",
  "03_leiden_partial_co2e_2024.png",
  "04_leiden_district_heating_2024.png",
  "",
  "E. GIS OUTPUT",
  "data/processed/leiden_2024_carbon_atlas.gpkg",
  "",
  "END OF PHASE 3B REPORT"
)

writeLines(
  report,
  "outputs/reports/phase_3b_diagnostics.txt"
)

cat("\n=== PHASE 3B COMPLETE ===\n")
cat("=== PHASE 3B CONSOLE END ===\n")
