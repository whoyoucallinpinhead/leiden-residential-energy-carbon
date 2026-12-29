# Reproducibility

## Reproduction status

The central carbon estimates and
regression statistics were independently
reconstructed from the saved data
during the Phase 6C audit.

The audit reported:

- 43 passing checks
- 5 review items
- 0 failed checks

These results do not constitute
a complete clean-session rerun
of the entire analytical pipeline.

## Verified results

- Valid analytical neighborhoods: 53
- Mean partial carbon: 2.12204 t CO2e/dwelling
- Median partial carbon: 2.20560 t CO2e/dwelling
- Household-size correlation: 0.15441
- Multifamily-share correlation: -0.44609
- Adjusted household-size coefficient: -1.30125
- Adjusted model R-squared: 0.34799
- Heating share reported: 18 neighborhoods
- Heating share unreported: 35 neighborhoods

## Software

The analysis was developed in R on macOS.

The local package inventory is available
in publication/package_versions.csv.

The R session information is available
in publication/publication_session_info.txt.

These files record the local environment.
They are not a dependency lockfile.

Some historical scripts automatically
install missing R packages.

Review dependencies before running them
in a new environment.

## Saved-data workflow

1. Use the saved data/ files.
2. Set the working directory to
   the repository root.
3. Inspect the numbered scripts and
   their input/output dependencies.
4. Run selected analytical scripts
   in a separate working copy.
5. Compare regenerated outputs with
   the archived publication snapshot.

The exact full-pipeline execution order
has not been independently validated.
Therefore, these instructions are
not represented as a tested one-command
reproduction procedure.

## Acquisition

Script 02 is the canonical CBS
observation acquisition script.

Script 01 contains historical exploration
and overlapping acquisition code.

Neither script is needed to inspect
the archived 2024 research snapshot.

Running script 02 may retrieve
revised provisional observations.

See publication/DATA_PROVENANCE.md.

## Carbon calculation

The main outcome is partial
gas-plus-grid-electricity carbon
per dwelling, not a complete
household carbon footprint.

Gas: 2.134 kg CO2e/Nm3.
Grid electricity: 0.328 kg CO2e/kWh.

The underlying source definitions
and factor boundaries are discussed
in METHODOLOGY.md and docs/.

## Remaining limitations

- No independent full-pipeline rerun.
- No dependency lockfile.
- Historical automatic package installation.
- Provisional data can change.
- The research is observational
  and ecological, not causal.

## Publishing note

`scripts/20_final_publication.R` is an **older staging script** that creates a five-figure publication snapshot and README. Do not rerun it over this repository without updating its figure list and generated documentation; it does not include the subsequently created QGIS figure.

See `publication/INDEPENDENT_AUDIT.md` for the independent saved-data scientific cross-check and spatial-inference caveat.
