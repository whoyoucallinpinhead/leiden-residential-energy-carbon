
# ============================================================
# LEIDEN HOUSEHOLD ENERGY PARADOX
# PHASE 1F - Preliminary neighborhood maps
# Discrete legend workaround for ggplot2 4.0.5
# ============================================================

cat("\n=== PHASE 1F CONSOLE START ===\n")

# 1. Packages -----------------------------------------------

packages <- c("sf", "dplyr", "ggplot2")

missing <- setdiff(
  packages,
  rownames(installed.packages())
)

if (length(missing) > 0) {
  install.packages(missing)
}

invisible(lapply(
  packages,
  library,
  character.only = TRUE
))

# 2. Load previously validated spatial data ----------------

gpkg_path <- "data/processed/leiden_2024_spatial.gpkg"

if (!file.exists(gpkg_path)) {
  stop("Spatial GeoPackage missing. Phase 1F download required.")
}

leiden <- sf::st_read(
  gpkg_path,
  layer = "leiden_buurten_2024",
  quiet = TRUE
)

stopifnot(
  nrow(leiden) == 54,
  sum(leiden$valid_core) == 53,
  !anyDuplicated(leiden$WijkenEnBuurten)
)

cat("Spatial data loaded:", nrow(leiden), "neighborhoods\n")

dir.create(
  "outputs/maps",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/reports",
  recursive = TRUE,
  showWarnings = FALSE
)

# 3. Create five-class map function -------------------------

make_map <- function(
    variable,
    title,
    subtitle,
    legend_title,
    filename
) {
  
  values <- leiden[[variable]]
  
  # Equal-count categories based on valid observations.
  # Ties may occur across adjacent classes.
  classes <- rep(NA_integer_, length(values))
  valid <- which(!is.na(values))
  
  classes[valid] <- dplyr::ntile(
    values[valid],
    5
  )
  
  class_labels <- c(
    "Lowest 20%",
    "Low",
    "Middle",
    "High",
    "Highest 20%"
  )
  
  map_data <- leiden
  
  map_data$map_class <- factor(
    classes,
    levels = 1:5,
    labels = class_labels
  )
  
  colors <- c(
    "#edf8fb",
    "#b2e2e2",
    "#66c2a4",
    "#2ca25f",
    "#006d2c"
  )
  
  names(colors) <- class_labels
  
  p <- ggplot2::ggplot(map_data) +
    ggplot2::geom_sf(
      ggplot2::aes(fill = map_class),
      color = "white",
      linewidth = 0.2
    ) +
    ggplot2::scale_fill_manual(
      values = colors,
      na.value = "grey85",
      drop = FALSE,
      name = legend_title,
      guide = ggplot2::guide_legend()
    ) +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      caption = paste(
        "CBS 2024 | PDOK 2024",
        "| Equal-count classes",
        "| Grey = unavailable"
      )
    ) +
    ggplot2::coord_sf(datum = NA) +
    ggplot2::theme_void(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold",
        size = 17
      ),
      plot.subtitle = ggplot2::element_text(
        color = "grey35"
      ),
      legend.position = "right",
      plot.margin = ggplot2::margin(
        15, 15, 15, 15
      )
    )
  
  ggplot2::ggsave(
    filename,
    plot = p,
    width = 9,
    height = 7,
    dpi = 300,
    bg = "white"
  )
  
  cat("MAP SAVED:", filename, "\n")
}

# 4. Household size map -------------------------------------

make_map(
  variable = "average_household_size",
  title = "Household size across Leiden",
  subtitle = "Average household size by neighborhood, 2024",
  legend_title = "Household size",
  filename = "outputs/maps/leiden_household_size_2024.png"
)

# 5. Electricity delivery map -------------------------------

make_map(
  variable = "electricity_kwh_dwelling",
  title = "Residential electricity delivery across Leiden",
  subtitle = "Average annual grid delivery per dwelling, 2024",
  legend_title = "Electricity delivery",
  filename = "outputs/maps/leiden_electricity_2024.png"
)

# 6. Save diagnostic report ---------------------------------

report <- c(
  "LEIDEN HOUSEHOLD ENERGY PARADOX",
  "PHASE 1F - SPATIAL VALIDATION",
  paste("Date:", Sys.Date()),
  "",
  paste("Neighborhoods:", nrow(leiden)),
  paste("Valid core observations:", sum(leiden$valid_core)),
  paste("CRS EPSG:", sf::st_crs(leiden)$epsg),
  paste("Invalid geometries:", sum(!sf::st_is_valid(leiden))),
  "",
  "MAPS",
  "leiden_household_size_2024.png",
  "leiden_electricity_2024.png",
  "",
  "CLASSIFICATION",
  "Five equal-count categories.",
  "Categories describe relative neighborhood rankings.",
  "They do not represent equal numeric intervals.",
  "Tied values may cross class boundaries.",
  "",
  "INTERPRETATION",
  "Electricity is average grid delivery per dwelling.",
  "Electricity delivery is not total energy consumption.",
  "District heating requires separate treatment.",
  "",
  "END OF PHASE 1F REPORT"
)

writeLines(
  report,
  "outputs/reports/phase_1f_diagnostics.txt"
)

cat("\n=== PHASE 1F COMPLETE ===\n")
cat("=== PHASE 1F CONSOLE END ===\n")
