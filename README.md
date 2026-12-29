
# Leiden Residential Energy & Carbon: Demographics, Housing and Heating Infrastructure (2024)

**Independent GIS and R research project**

**Location:** Leiden, Netherlands  
**Reference year:** 2024  
**Spatial unit:** CBS buurten (neighborhoods)  
**Methods:** GIS, R, regression, spatial diagnostics, emissions-factor estimation and sensitivity analysis

## Research question

How do neighborhood demographics and housing characteristics relate to partial residential energy-related carbon estimates across Leiden, and how does heating infrastructure complicate their interpretation?

## Overview

This project examines neighborhood variation in residential energy-related carbon estimates using official Dutch demographic, housing, energy and geographic data.

The analysis combines Statistics Netherlands (CBS) neighborhood indicators with official 2024 neighborhood boundaries from PDOK/CBS. It investigates relationships between residential carbon estimates, household characteristics and housing composition, while examining how incomplete district-heating data affect interpretation.

The central contribution is demonstrating why neighborhood carbon patterns cannot be understood from demographic characteristics alone. Housing form, energy infrastructure and measurement coverage are essential to interpreting spatial differences.

The project includes reproducible R analysis scripts, five statistical and spatial research figures, and a publication-quality QGIS neighborhood map.

## Featured research figures

### 1. Leiden neighborhood atlas

A three-panel spatial overview of neighborhood characteristics and residential energy-related carbon estimates.

![Three-panel neighborhood atlas](figures/01_leiden_spatial_atlas.png)

### 2. Carbon and household-size relationships

A bivariate visualization examining the spatial relationship between household size and partial residential carbon estimates. The low–low combination is a very pale grey, visually similar to the separate unavailable-data grey; use the other maps to distinguish missing observations from low values.

![Bivariate carbon and household-size map](figures/02_carbon_demographics.png)

### 3. Partial carbon and heating-data coverage

A visualization emphasizing the limitations of interpreting gas-plus-electricity carbon estimates where district heating is relevant.

![Partial-carbon map with heating warning](figures/03_heating_coverage_warning.png)

### 4. Regression sensitivity and heating groups

An examination of how model results change across different heating-data subsets.

![Regression sensitivity and heating groups](figures/04_model_sensitivity.png)

### 5. Housing composition, heating and carbon

A comparison of housing characteristics, district-heating infrastructure and measured partial residential carbon.

![Housing composition, heating and carbon](figures/05_housing_heating_carbon.png)

### 6. Residential energy-related carbon in Leiden | QGIS map

A neighborhood-level choropleth of annual partial CO₂e per dwelling, classified into five quantile groups. The map includes the main statistical findings, data coverage, district-heating caveats, interpretation and source documentation.

![Residential Energy-Related Carbon in Leiden, 2024](figures/Leiden_Residential_Carbon_Map_2024.png)

**QGIS project:** [Leiden Residential Carbon Map 2024.qgz](qgis/Leiden%20Residential%20Carbon%20Map%202024.qgz)

**Underlying spatial dataset:** `data/processed/leiden_2024_carbon_demographics.gpkg`

The QGIS project references its GeoPackage by the repository-relative path `../data/processed/leiden_2024_carbon_demographics.gpkg`.

## Key findings

- **53 of Leiden's 54 neighborhoods** have usable partial carbon estimates.
- **2.12 t CO₂e per dwelling annually** is the unweighted mean of the 53 valid neighborhood estimates. It is not a dwelling-weighted municipal average.
- **Multifamily housing:** Neighborhoods with higher multifamily housing shares tend to have lower partial residential carbon estimates (Pearson r = −0.446).
- **Household size:** The unadjusted relationship with partial carbon is weakly positive (Pearson r = +0.154).
- **Model sensitivity:** The adjusted household-size coefficient changes substantially across district-heating reporting subsets and is not consistently distinguishable from zero in those subsets.
- **Heating-data coverage:** District-heating shares are reported for 18 of the 53 neighborhoods with valid carbon estimates and unreported for 35.
- **High district-heating coverage:** Six neighborhoods with at least 80% reported district-heating coverage have a mean measured partial carbon estimate of approximately 0.85 t CO₂e per dwelling annually.

**Crucially, lower partial carbon does not necessarily mean lower complete residential emissions.** Delivered district-heating emissions are excluded from the indicator, potentially making neighborhoods with extensive district heating appear to have particularly low emissions.

These findings describe neighborhood-level associations, not causal relationships.

## Carbon indicator

The annual partial residential carbon indicator is calculated as:

```text
Partial kg CO2e per dwelling =
    2.134 × gas (m³ per dwelling)
  + 0.328 × grid electricity (kWh per dwelling)
```

The selected factors represent Dutch 2024 well-to-wheel emission estimates for natural gas and grid electricity.

The indicator measures standardized emissions associated with the reported gas and electricity quantities. It does **not** measure a complete household carbon footprint.

In particular, delivered district-heating emissions are not included.

## Data sources

| Source | Dataset or information | Reference year |
|---|---|---|
| Statistics Netherlands (CBS) | 85984NED: neighborhood demographic and housing indicators | 2024 |
| Statistics Netherlands (CBS) | 86159NED: residential energy delivery by neighborhood and housing type; provisional data | 2024 |
| PDOK / CBS | Official neighborhood (buurt) boundaries | 2024 |
| CO2emissiefactoren.nl | Selected Dutch natural-gas and grid-electricity emission factors | 2024 |

The repository includes source provenance, emission-factor documentation and processed datasets.

## Methods

The analysis combines neighborhood-level spatial data and statistical modeling.

1. Acquire and audit official Dutch statistical and geographic datasets.
2. Construct neighborhood-level demographic, housing and residential-energy indicators.
3. Estimate partial residential carbon using standardized emission factors.
4. Examine descriptive associations and housing-composition relationships.
5. Estimate adjusted statistical models and evaluate sensitivity to district-heating reporting and coverage.
6. Conduct spatial diagnostics and generate research visualizations in R.
7. Produce a publication-quality choropleth and analytical summary in QGIS.

All statistical associations are interpreted at the neighborhood level.

## Interpretation and limitations

Several measurement and analytical limitations are central to this project:

- District-heating emissions are omitted.
- Unreported district-heating shares are unknown, not necessarily zero.
- Gas and electricity averages may describe different underlying dwelling populations.
- Grid-electricity delivery does not capture all on-site generation and self-consumption.
- National emission factors are standardized approximations rather than direct measurements of individual household emissions.
- Neighborhood-level associations are ecological and cannot establish individual behavior or causal effects.
- An independent queen-contiguity diagnostic of the archived adjusted carbon-model residuals found spatial autocorrelation (Moran's I ≈ 0.46, permutation p < 0.001). The displayed OLS confidence intervals and p-values have not been corrected for spatial dependence; treat them as descriptive model diagnostics, not spatially robust inferential evidence.
- Subgroup regression samples are small, limiting the stability of adjusted estimates.
- The project does not establish a universal household carbon paradox or calculate complete per-resident carbon footprints.

### Why model sensitivity matters

The adjusted household-size association is sensitive to the neighborhoods included in the analysis.

Restricting models according to district-heating reporting or coverage changes both sample composition and the estimated coefficient. These comparisons are descriptive sensitivity checks, not causal evidence that district heating changes household-size effects.

Because delivered district-heating emissions are excluded, neighborhoods with extensive district heating may appear artificially low in the partial carbon indicator.

The analysis therefore emphasizes measurement coverage, housing characteristics and careful interpretation rather than claiming a definitive demographic explanation for residential carbon differences.

## Repository structure

```text
leiden-carbon-github/
├── data/
│   ├── raw/
│   └── processed/
├── docs/
├── figures/
│   ├── 01_leiden_spatial_atlas.png
│   ├── 02_carbon_demographics.png
│   ├── 03_heating_coverage_warning.png
│   ├── 04_model_sensitivity.png
│   ├── 05_housing_heating_carbon.png
│   └── Leiden_Residential_Carbon_Map_2024.png
├── outputs/
│   ├── figures/
│   ├── maps/
│   ├── reports/
│   └── tables/
├── publication/
├── qgis/
│   └── Leiden Residential Carbon Map 2024.qgz
├── scripts/
├── METHODOLOGY.md
├── README.md
└── REPRODUCIBILITY.md
```

The `figures/` directory contains the six curated publication figures. The `outputs/` directory retains additional analytical outputs.

The `qgis/` directory contains the editable cartographic project, while `scripts/` contains the numbered R analysis workflow.

## Reproducibility

The repository contains the saved research snapshot, processed data, numbered R scripts and QGIS project.

The QGIS map uses a GeoPackage stored in `data/processed/` and relative project paths.

**Reproducibility qualification:** The saved-data R workflow has not yet passed an independent clean-session reproduction test. Live CBS downloads may also differ from the saved snapshot because provisional statistical data can be revised.

See [REPRODUCIBILITY.md](REPRODUCIBILITY.md) for workflow details and requirements.

## Documentation

- [Methodology](METHODOLOGY.md)
- [Reproducibility](REPRODUCIBILITY.md)
- [Data provenance](publication/DATA_PROVENANCE.md)
- [Publication notes](publication/README.md)
- [Emission factors](docs/2024_emissions_factors.csv)
- [Limitations register](docs/limitations_register.csv)

## Research status

**Analysis and cartographic outputs completed:** December 2026.

The project includes finalized research figures and an editable QGIS map. Independent clean-session reproduction remains unverified and is explicitly documented.

## Attribution

Official statistical and geographic data are attributed to Statistics Netherlands (CBS) and PDOK. Dutch emission-factor information is attributed to CO2emissiefactoren.nl.

See the data-provenance documentation for further details.
