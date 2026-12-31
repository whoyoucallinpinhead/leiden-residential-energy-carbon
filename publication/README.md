
# Publication notes

This directory documents the publication snapshot of the
Leiden Residential Energy & Carbon project (2024).

The project was published on GitHub in December 2026.

## Featured figures

See `featured_figure_manifest.csv` for the six featured figures,
including the final QGIS residential carbon map.

## Deliberately excluded from showcase

- Experimental resident proxy figure.
- Administrative Phase 5B audit chart.

## Source scripts

The original numbered R scripts are preserved.

Scripts 01 and 02 contain overlapping CBS acquisition code.
Script 02 is the canonical CBS acquisition workflow.

## Validation status

An independent review has checked:

- Core carbon calculations and emissions factors.
- Neighborhood identifiers and spatial geometries.
- Main correlations and regression estimates.
- Featured figures and QGIS map classifications.
- Saved-file integrity and checksums.

The project remains an exploratory, neighborhood-level analysis.

A complete independent clean-session execution of the entire
R pipeline has not yet been demonstrated.

Spatial autocorrelation in the carbon-model residuals means
conventional OLS inference should be interpreted cautiously.

The partial carbon indicator excludes delivered district-heating
emissions and must not be interpreted as a complete residential
carbon footprint.

## Research status

Analysis and initial publication completed in December 2026.

Further reproducibility testing and visual refinements may be
incorporated in subsequent repository updates.
