# CBS acquisition and data provenance

## Reference year

2024.

## Official datasets

- CBS 85984NED: Kerncijfers wijken en buurten 2024.
- CBS 86159NED: Residential energy consumption
  by housing type, district and neighborhood, 2024.

API base:

https://datasets.cbs.nl/odata/v1/CBS

## Geographic selection

Municipality: Leiden (GM0546).

Neighborhood identifier prefix: BU0546.

## Housing category

The energy acquisition selects T001100.

The archived CBS WoningkenmerkenCodes
metadata should be consulted to confirm
the category's full definition.

## Canonical acquisition script

scripts/02_download_leiden_data.R

This is the canonical CBS observation
download script in the repository.

scripts/01_acquire_and_audit.R
contains earlier exploratory work and
a duplicated acquisition section.

Do not execute both as consecutive
independent acquisition steps.

## Saved-data reproduction

Use the archived data/raw/cbs files.

Do not run scripts 01 or 02 when
reproducing the original data snapshot.

## Live-data refresh

Running script 02 contacts the live
CBS API and may overwrite raw observations.

CBS provisional data may be revised.

A refreshed dataset is therefore not
guaranteed to reproduce the original
published figures or regression results.

## Geographic boundaries

The spatial analysis uses official
2024 CBS neighborhood boundaries
obtained through PDOK.

## Data limitations

CBS gas and electricity averages
may use different dwelling populations.

Missing heating percentages are
not interpreted as zero.

District-heating emissions are omitted
from the partial carbon estimate.

## Reuse / attribution

CBS data and the CBS 2024 neighborhood geometry service are made available with CC BY 4.0 attribution requirements. Attribute Statistics Netherlands (CBS) for the statistics and CBS/PDOK for the geographic data. This attribution does not imply endorsement by CBS.

- https://www.cbs.nl/en-gb/over-ons/website/copyright
- https://api.pdok.nl/cbs/wijken-en-buurten-2024/ogc/v1?f=html&lang=en
