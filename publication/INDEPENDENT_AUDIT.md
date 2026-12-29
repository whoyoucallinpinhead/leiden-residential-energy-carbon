# Independent saved-data audit — 29 December 2026

## Scope

The archived 2024 Leiden CBS/PDOK snapshot, processed data, four GeoPackages, six featured figures, statistics tables, R scripts, QGIS project and Markdown documents were inspected. Independent arithmetic, correlations and OLS regressions were recalculated in Python. The full R pipeline was **not** executed in a clean R session; live source observations were not downloaded anew.

## Independently reproduced values

- 54 Leiden buurten; 53 usable partial-carbon observations; unique area identifiers.
- Partial-carbon arithmetic: gas m³ × 2.134 plus electricity kWh × 0.328; maximum discrepancy below 1e-9 kg CO₂e in all nonmissing records.
- Unweighted neighborhood mean 2.122035 t CO₂e/dwelling/year; median 2.2056.
- Pearson r: household size +0.154410; multifamily share −0.446086; solar homes share +0.423775; district heating share −0.964820 (n=18).
- Adjusted OLS model `carbon_t ~ average_household_size + multifamily_pct + solar_homes_pct`: household-size estimate −1.301254 and R² 0.347989; 53 observations.
- Heating reporting: 18 reported, 35 unreported among valid buurten. Reported ≥80% group: six buurten, mean 0.851570 t CO₂e/dwelling/year.
- All four subgroup regression coefficients, p-values and 95% OLS confidence intervals match archived tables.
- Source raw-to-processed joins reproduce eleven representative variables, including source energy delivery and district heating percentages.
- The two archived CBS heating-share fields agree to within 0.5 percentage point for the 18 reporting buurten (differences consistent with rounding).
- Processed boundaries consist of 54 valid EPSG:28992 Leiden polygons, matching the 54 official PDOK source buurt codes and geometries to negligible floating-point transformation tolerance.
- All six featured files match the archived source figures byte-for-byte. The QGIS expression uses `partial_co2e_kg_per_dwelling / 1000`, and all five quantile breakpoints equal the underlying dataset quantiles.

## New spatial-inference diagnostic

Using 53 complete polygons, queen-touching contiguity (145 undirected neighbor pairs), row-standardized weights, and 9,999 label permutations (seed 123), independent Moran’s I estimates are:

| Outcome | Moran's I | Approximate two-sided permutation p |
|---|---:|---:|
| Partial-carbon proxy | +0.2742 | 0.0004 |
| Carbon OLS model residuals | +0.4583 | 0.0001 |

The residual finding persisted under symmetric k-nearest-neighbor weights (k = 4, 6, 8). It signals remaining spatial structure and means *nominal* OLS uncertainty estimates are not spatially robust. It does **not** imply any error in the coefficients, descriptive means, or maps. No causal claim is supported.

## Source and license checks

The selected 2024 emission factors match the source pages: 2.134 kg CO₂e/Nm³ for G-gas (WTW) and 0.328 kg CO₂e/kWh for Dutch grid electricity (production plus upstream). CBS 86159NED explicitly counts low/zero-gas homes with district heating in its gas averages and does not supply delivered-heat quantities. CBS 85984NED notes greater uncertainty in its heating-share variable and publishes only reported shares of at least 3%. T001100 means *Totaal woningen*. CBS and the 2024 PDOK dataset state CC BY 4.0 attribution terms.

Sources:
- https://co2emissiefactoren.nl/factoren/2024/27/135/brandstoffen-energieopwekking-gasvormige-brandstoffen-aardgas-g-gas/
- https://co2emissiefactoren.nl/factoren/2024/11/52/elektriciteit-stroom-onbekend-gridmix/
- https://www.cbs.nl/nl-nl/cijfers/detail/86159NED
- https://www.cbs.nl/nl-nl/cijfers/detail/85984NED
- https://api.pdok.nl/cbs/wijken-en-buurten-2024/ogc/v1?f=html&lang=en
- https://www.cbs.nl/en-gb/over-ons/website/copyright

## Qualification and limitations

This was a saved-snapshot audit, not a clean-session R re-run, spatial-econometric re-estimation, formal peer review, or comparison against the latest 2024 data revisions. No independent carbon residual spatial-error model was fit. The six figures were visually inspected and linked to their source files and plotting code, but every map pixel was not independently re-rendered using R/QGIS.

The bivariate map's lowest combination is a nearly white grey resembling missing-data grey; its color ambiguity is noted in README. The project avoids presenting the gas-plus-grid indicator as a complete carbon footprint, or missing heating data as zero.

## Packaging changes relative to uploaded archive

The public archive `leiden-carbon-github-reviewed.zip` additionally repairs the relative QGIS data paths, strips two local absolute-path metadata fields from the QGIS XML, excludes `.DS_Store` and temporary GeoPackage SQLite sidecars, adds ignore rules for these sidecars, refreshes the publication manifest, and adds these audit notes and caveats. None of the source CSVs, analytical values, six figure PNGs, or numbered R scripts were modified.
