# Methodology

## Study area and year

Leiden municipality, Netherlands,
using 2024 CBS neighborhoods (buurten).

## Data integration

CBS datasets 85984NED and 86159NED
were joined using official neighborhood codes.

Energy observations were selected using
housing category T001100.

The selected housing category and measure
definitions should be checked against
the archived CBS metadata.

Neighborhood geometries originate from
the official PDOK/CBS 2024 boundaries.

## Carbon estimation

Natural gas: 2.134 kg CO2e/Nm3.

Grid electricity: 0.328 kg CO2e/kWh.

The factors were recorded from the 2024
Dutch emission-factor reference entries.

Partial emissions per dwelling are estimated
by multiplying each published energy-delivery
average by its corresponding factor,
then adding the two resulting components.

The gas factor assumes compatibility
between CBS reported gas volume and
the standard cubic meter factor.

The electricity factor represents the
selected production-plus-upstream
emissions accounting boundary.

## Statistical analysis

The analysis includes descriptive
statistics, Pearson correlations,
ordinary least-squares regression,
spatial diagnostics and heating-coverage
sensitivity comparisons.

The adjusted carbon model uses
average household size, multifamily
housing percentage and solar-homes
percentage as predictors.

All neighborhood summary means discussed
in the principal results are unweighted
unless otherwise stated.

## District heating

Emissions from delivered district heating
are not included in the dependent variable.

An unreported heating share is treated
as missing, not as zero.

Reported heating shares are grouped into
below 20%, 20-79%, and 80% or above.

Subsample regression coefficients
are descriptive sensitivity analyses.
They are not formal tests of interactions
or evidence of causal differences.

## Demographic denominators

Population, household counts, housing
stock and the dwelling universe underlying
CBS energy averages are distinct concepts.

The primary outcome is per dwelling.
No complete per-capita emissions
are claimed.

The experimental resident-normalized
figure from script 19 is not included
in the featured research visuals.

## Interpretation

Observed relationships are ecological.
They cannot establish individual-level
behavior, household economies of scale
or causal impacts of heating systems.

The strongest conclusion concerns
measurement coverage: apparent spatial
carbon differences depend partly on
which energy carriers are represented.

## Factor provenance

See docs/2024_emissions_factors.csv
and docs/partial_carbon_methodology.txt.

Gas reference:
https://co2emissiefactoren.nl/factoren/2024/27/135/brandstoffen-energieopwekking-gasvormige-brandstoffen-aardgas-g-gas/

Electricity reference:
https://co2emissiefactoren.nl/factoren/2024/11/52/elektriciteit-stroom-onbekend-gridmix/?unit=kwh
