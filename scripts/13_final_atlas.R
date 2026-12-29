
# ============================================================
# LEIDEN HOUSEHOLD ENERGY & CARBON
# PHASE 4B - FINAL VISUAL ATLAS
# File: scripts/13_final_atlas.R
# ============================================================

cat("\n=== PHASE 4B CONSOLE START ===\n")

library(sf)
library(dplyr)

dir.create("outputs/maps", recursive = TRUE,
           showWarnings = FALSE)
dir.create("outputs/figures", recursive = TRUE,
           showWarnings = FALSE)
dir.create("outputs/reports", recursive = TRUE,
           showWarnings = FALSE)

# ------------------------------------------------------------
# 1. LOAD VERIFIED SPATIAL DATA
# ------------------------------------------------------------

file <- "data/processed/leiden_2024_carbon_demographics.gpkg"

if (!file.exists(file)) {
  stop("Missing GeoPackage: ", file)
}

leiden <- sf::st_read(
  file,
  layer = "leiden_carbon_demographics_2024",
  quiet = TRUE
) |>
  sf::st_transform(28992)

needed <- c(
  "WijkenEnBuurten",
  "average_household_size",
  "partial_co2e_kg_per_dwelling",
  "district_heating_homes_pct"
)

missing <- setdiff(needed, names(leiden))

if (length(missing)) {
  stop("Missing fields: ", paste(missing, collapse = ", "))
}

stopifnot(nrow(leiden) == 54)

leiden$carbon_t <-
  leiden$partial_co2e_kg_per_dwelling / 1000

valid <- is.finite(leiden$carbon_t) &
  is.finite(leiden$average_household_size)

cat("Neighborhoods:", nrow(leiden), "\n")
cat("Valid carbon and household observations:",
    sum(valid), "\n")

# ------------------------------------------------------------
# 2. COMMON STYLING
# ------------------------------------------------------------

navy <- "#17324D"
muted <- "#566473"
missing_color <- "#D9D9D9"

carbon_palette <- c(
  "#FFF7BC",
  "#FEC44F",
  "#FE9929",
  "#EC7014",
  "#993404"
)

household_palette <- c(
  "#EFF9F8",
  "#B6E2DF",
  "#6AC5B7",
  "#289D82",
  "#00684F"
)

heat_palette <- c(
  "#EDF8FB",
  "#B2E2E2",
  "#66C2A4",
  "#2CA25F",
  "#006D2C"
)

# Fixed carbon intervals in tonnes CO2e.
carbon_breaks <- c(0, 0.8, 1.6, 2.4, 3.2, 4.0)

# Household intervals are calculated from observed data.
household_breaks <- unique(
  as.numeric(
    quantile(
      leiden$average_household_size[valid],
      probs = seq(0, 1, length.out = 6),
      na.rm = TRUE
    )
  )
)

if (length(household_breaks) != 6) {
  stop("Household quantiles contain ties. Review breaks.")
}

# Extend only the outer boundaries to include endpoints.
household_breaks[1] <- -Inf
household_breaks[6] <- Inf

heat_breaks <- c(0, 20, 40, 60, 80, 100)

classify <- function(values, breaks, palette) {
  groups <- cut(
    values,
    breaks = breaks,
    labels = FALSE,
    include.lowest = TRUE
  )
  
  result <- palette[groups]
  result[is.na(result)] <- missing_color
  result
}

carbon_fill <- classify(
  leiden$carbon_t,
  carbon_breaks,
  carbon_palette
)

household_fill <- classify(
  leiden$average_household_size,
  household_breaks,
  household_palette
)

heat_fill <- classify(
  leiden$district_heating_homes_pct,
  heat_breaks,
  heat_palette
)

# ------------------------------------------------------------
# 3. COMMON MAP DRAWING FUNCTION
# ------------------------------------------------------------

draw_map <- function(fill, heading, subtitle) {
  
  par(mar = c(1.2, 1.2, 3.5, 1.2))
  
  plot(
    sf::st_geometry(leiden),
    col = fill,
    border = "white",
    lwd = 0.6,
    axes = FALSE,
    main = heading,
    cex.main = 1.1,
    font.main = 2
  )
  
  mtext(
    subtitle,
    side = 3,
    line = 0.3,
    cex = 0.68,
    col = muted
  )
}

# ------------------------------------------------------------
# 4. THREE-PANEL FINAL ATLAS
# ------------------------------------------------------------

draw_three_panel_atlas <- function() {
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par), add = TRUE)
  
  layout(
    matrix(1:3, nrow = 1),
    widths = c(1, 1, 1)
  )
  
  draw_map(
    carbon_fill,
    "A | Partial carbon",
    "t CO2e / dwelling / year"
  )
  
  legend(
    "bottomleft",
    legend = c(
      "0.0-0.8",
      "0.8-1.6",
      "1.6-2.4",
      "2.4-3.2",
      "3.2-4.0",
      "Unavailable"
    ),
    fill = c(carbon_palette, missing_color),
    title = "Partial CO2e",
    bty = "n",
    cex = 0.58,
    inset = 0.01
  )
  
  draw_map(
    household_fill,
    "B | Household size",
    "Average persons per household"
  )
  
  household_labels <- paste0(
    round(
      quantile(
        leiden$average_household_size[valid],
        probs = seq(0, 0.8, by = 0.2)
      ),
      2
    ),
    " +"
  )
  
  legend(
    "bottomleft",
    legend = c(household_labels, "Unavailable"),
    fill = c(household_palette, missing_color),
    title = "Household-size quintiles",
    bty = "n",
    cex = 0.58,
    inset = 0.01
  )
  
  draw_map(
    heat_fill,
    "C | District heating",
    "Share of homes, where reported"
  )
  
  legend(
    "bottomleft",
    legend = c(
      "0-20%",
      "20-40%",
      "40-60%",
      "60-80%",
      "80-100%",
      "Not reported"
    ),
    fill = c(heat_palette, missing_color),
    title = "District heat",
    bty = "n",
    cex = 0.58,
    inset = 0.01
  )
  
}

# Save at publication resolution.
atlas_path <- "outputs/figures/11_leiden_three_panel_atlas.png"

png(
  atlas_path,
  width = 3900,
  height = 1800,
  res = 250,
  bg = "white"
)

draw_three_panel_atlas()
dev.off()

# Display in bottom-right Plots pane.
draw_three_panel_atlas()

cat("ATLAS SAVED AND DISPLAYED:", atlas_path, "\n")

# ------------------------------------------------------------
# 5. FINAL BIVARIATE MAP
# ------------------------------------------------------------

# Use terciles with consistent handling of ties.

tercile <- function(x) {
  
  q <- as.numeric(
    quantile(
      x,
      probs = c(1/3, 2/3),
      na.rm = TRUE,
      type = 1
    )
  )
  
  if (q[1] >= q[2]) {
    stop("Tercile boundaries overlap.")
  }
  
  cut(
    x,
    breaks = c(-Inf, q, Inf),
    labels = FALSE,
    include.lowest = TRUE
  )
}

household_class <- rep(NA_integer_, nrow(leiden))
carbon_class <- rep(NA_integer_, nrow(leiden))

household_class[valid] <- tercile(
  leiden$average_household_size[valid]
)

carbon_class[valid] <- tercile(
  leiden$carbon_t[valid]
)

bivar_palette <- matrix(
  c(
    "#E8E8E8", "#ACE4E4", "#5AC8C8",
    "#DFB0D6", "#A5ADD3", "#5698B9",
    "#BE64AC", "#8C62AA", "#3B4994"
  ),
  nrow = 3,
  byrow = TRUE
)

bivar_fill <- rep(missing_color, nrow(leiden))

for (i in which(valid)) {
  bivar_fill[i] <- bivar_palette[
    carbon_class[i],
    household_class[i]
  ]
}

draw_bivariate <- function() {
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par), add = TRUE)
  
  layout(
    matrix(c(1, 2), nrow = 1),
    widths = c(3.5, 1.4)
  )
  
  draw_map(
    bivar_fill,
    "Leiden | Household Size and Partial Carbon",
    "CBS 2024 | 53 usable neighborhoods"
  )
  
  par(mar = c(2, 1, 3, 1))
  
  plot.new()
  plot.window(
    xlim = c(-0.5, 4.5),
    ylim = c(-1.3, 5.4)
  )
  
  text(
    1.5, 5.0,
    "Carbon x demographics",
    font = 2,
    cex = 0.9
  )
  
  for (c in 1:3) {
    for (h in 1:3) {
      rect(
        h - 1,
        c - 1,
        h,
        c,
        col = bivar_palette[c, h],
        border = "white"
      )
    }
  }
  
  text(1.5, -0.4, "Household size", cex = 0.75)
  text(0, -0.8, "Low", cex = 0.65)
  text(3, -0.8, "High", cex = 0.65)
  
  text(
    3.5, 1.5,
    "Partial CO2e",
    srt = 90,
    cex = 0.7
  )
  
  text(
    0, 4.2,
    "District heating excluded",
    adj = 0,
    cex = 0.7
  )
  
  text(
    0, 3.8,
    "Grey = unavailable",
    adj = 0,
    cex = 0.7
  )
  
  text(
    0, 3.45,
    "Three quantile classes per variable",
    adj = 0,
    cex = 0.65
  )
}

bivar_path <- "outputs/maps/07_leiden_final_carbon_demographics.png"

png(
  bivar_path,
  width = 3000,
  height = 1900,
  res = 250,
  bg = "white"
)

draw_bivariate()
dev.off()

# Show this second figure last, so it remains visible.
draw_bivariate()

cat("BIVARIATE MAP SAVED AND DISPLAYED:",
    bivar_path, "\n")

# ------------------------------------------------------------
# 6. SAVE FIGURE CAPTIONS AND NOTES
# ------------------------------------------------------------

notes <- c(
  "LEIDEN HOUSEHOLD ENERGY & CARBON",
  "PHASE 4B - FINAL ATLAS CAPTIONS",
  "",
  "FIGURE 1: THREE-PANEL ATLAS",
  "A. Estimated partial energy-related CO2e per dwelling.",
  "B. Average household size by neighborhood.",
  "C. Reported district-heating share of homes.",
  "",
  "The three panels depict distinct measures.",
  "Partial CO2e excludes delivered district heat.",
  "Heating data are not reported for all neighborhoods.",
  "Grey means missing, not zero.",
  "",
  "FIGURE 2: BIVARIATE MAP",
  "Household size and partial CO2e are classified",
  "into three relative groups for each variable.",
  "The map does not establish causal relationships.",
  "",
  "SOURCE",
  "CBS neighborhood statistics and residential energy, 2024.",
  "PDOK/CBS neighborhood boundaries, 2024.",
  "",
  "IMPORTANT LIMITATIONS",
  "This is not a complete carbon footprint.",
  "Per-dwelling figures are not per-capita figures.",
  "District-heating emissions are excluded.",
  "Electricity delivery differs from total use.",
  "Neighborhood averages cannot identify",
  "individual household behavior.",
  "",
  "END OF PHASE 4B NOTES"
)

writeLines(
  notes,
  "outputs/reports/phase_4b_atlas_captions.txt"
)

cat("\n=== PHASE 4B COMPLETE ===\n")
cat("=== PHASE 4B CONSOLE END ===\n")
