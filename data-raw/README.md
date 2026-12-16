# Building the itapop data

The scripts in this folder rebuild the yearly files published in the GitHub
release and the lookup tables in `data/` from the ISTAT sources. From the
package root, the full build runs with:

```r
source("data-raw/run_all.R")
```

The build requires R >= 4.1 with `data.table` and `qs2`. A full run downloads
about 170 MB, of which 88 MB is the ISTAT reconstruction archive, and takes
about 10 minutes. Files in `raw/`, `intermediate/` and `output/*.qs2` are not
versioned. The entire `data-raw/` folder is excluded from the package build via
`.Rbuildignore`.

| Step | Script | Output |
|---|---|---|
| Download | `00_download.R` | `raw/` (not versioned), `sources_manifest.csv` (URLs, sizes, MD5) |
| Parse | `01_read_sources.R` | `intermediate/sources_YYYY.qs2`: codes as published, one file per year |
| Crosswalk | `02_crosswalk.R` | `crosswalk.csv` (versioned), `output/boundary_changes.csv`, `output/new_municipalities.csv` |
| Harmonize | `03_harmonize.R` | `output/respop_YYYY.qs2` (zstd level 22), `data/*.rda` |
| Validate | `04_validate.R` | stops on any failed check; `output/large_changes.csv` for review |

## Sources

- 2002-2018: ISTAT intercensal reconstruction of the resident population on
  1 January, by municipality, citizenship, sex and single year of age
  ([RIC](https://demo.istat.it/app/?i=RIC)). These figures use the 2019
  municipality classification.
- 2019-2026: resident population (POSAS) and foreign resident population
  (STRASA) on 1 January, by municipality, sex and single year of age
  ([POS](https://demo.istat.it/app/?i=POS), [STR](https://demo.istat.it/app/?i=STR)).
  Italian citizens are calculated as total minus foreign residents. ISTAT
  publishes 2026 as an estimate.
- Codes and changes: current list of municipalities and administrative changes
  since 1991 ([ISTAT codes](https://www.istat.it/classificazione/codici-dei-comuni-delle-province-e-delle-regioni/)).

Ages run from 0 to 100, with 100 meaning 100 and over.

## How harmonization works

All years are expressed on the municipalities that exist in the last POSAS year
(7,896 in 2026). Every code published in a source is traced through the ISTAT
administrative changes until it reaches one of those municipalities.

Suppression events (`ES`, when a municipality merges into another or into a new
one) and province changes (`AP`, when a municipality moves to another province
under a new code) form the links in each chain. Rows marked `AQES` are used
only to check that each merger has a matching `ES` row. The build stops if a
code has more than one successor, forms a cycle, cannot be resolved, or still
appears in source data after its suppression.

The populations of all source codes that reach the same municipality are then
summed. `crosswalk.csv` records every mapping with its full path, so each
conversion can be checked by hand.

## Known limits

Territory transfers between municipalities that both still exist (`AQ`/`CE`,
listed in `output/boundary_changes.csv`) cannot be undone because the source
data are only available at the municipal level.

Baranzate (2004), Mappano (2017) and Misiliscemi (2021) were split off from
other municipalities: Bollate for Baranzate; Caselle Torinese, Borgaro
Torinese, Settimo Torinese and Leinì for Mappano; and Trapani for Misiliscemi.
Their first 1 January in the ISTAT data is in 2004, 2017 and 2022. Before
those dates, ISTAT counts their residents in the parent municipalities, so
`03_harmonize.R` estimates them instead. For each cell (citizenship, sex,
age), it takes the new municipality's share of its parent in the first year
with data, applies that share to the parent in earlier years, and moves the
result from the parent to the new municipality. When a new municipality has
several parents, it is divided among them in proportion to the population each
parent lost in the first year with data. For Mappano, this gives Settimo
Torinese a weight of zero because its population did not fall in 2017; its
drop of 1,233 residents came in 2018 and is not used. The estimates are whole
numbers, so province, region and national totals stay equal to the ISTAT
figures. Before the first year with data, every row for both the new and
parent municipalities has `estimated = TRUE`, even for cells the estimate did
not change. `04_validate.R` checks that each of the nine municipalities
changes by less than 10% between the last estimated year and the first year
with data (the actual change is under 3% for all of them).

The 2002-2018 reconstruction joins onto the 2019 permanent census. Some small
municipalities show large one-year changes in ISTAT's own figures, listed in
`output/large_changes.csv`.

Because `average_population` is the mean of 1 January in year t and year t+1,
it is `NA` in the last year.

## Publishing

The files `output/respop_YYYY.qs2` are uploaded as assets of a new GitHub
release (for example `v0.1.0-data`), and `download_itapop_data()` is updated to
point to that release.
