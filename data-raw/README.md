# Building the itapop data

The scripts in this folder rebuild the yearly files published in the GitHub
release and the lookup tables in `data/` from the ISTAT sources. From the
package root, the full build runs with:

```r
source("data-raw/run_all.R")
```

The build requires R >= 4.1 with `data.table`, `qs2` and `jsonlite`. A full run downloads
about 318 MB and takes about 15 minutes. Files in `raw/`, `intermediate/` and `output/*.qs2` are not
versioned. The entire `data-raw/` folder is excluded from the package build via
`.Rbuildignore`.

| Step | Script | Output |
|---|---|---|
| Download | `00_download.R` | `raw/` (not versioned), `sources_manifest.csv` (URLs, sizes, MD5) |
| Parse | `01_read_sources.R` | `intermediate/sources_YYYY.qs2`: codes as published, one file per year |
| Crosswalk | `02_crosswalk.R` | `crosswalk.csv` (versioned), `output/boundary_changes.csv`, `output/new_municipalities.csv` |
| Harmonize | `03_harmonize.R` | `output/population_YYYY.qs2` (zstd level 22), `data/*.rda` |
| Classifications | `04_classifications.R` | adds classification columns to `data/municipalities.rda`; `output/classification_merges.csv` |
| Balance | `05_balance.R` | `output/balance.qs2`: demographic balance by year, municipality, citizenship and sex |
| Marital status | `06_marital_status.R` | `output/marital_status_YYYY.qs2` |
| Households | `07_households.R` | `output/households.qs2` |
| Countries | `08_origin.R` | `output/origin_citizenship_YYYY.qs2`, `output/origin_birth_YYYY.qs2`, `data/countries.rda` |
| Validate | `09_validate.R` | stops on any failed check; `output/large_changes.csv` for review |
| Release list | `10_release_files.R` | `R/sysdata.rda`: name, size and MD5 of every release file |

Steps 4 to 8 use the municipalities and the population written by `03_harmonize.R`,
and `09_validate.R` checks the results of all of them.

## Sources

- 2002-2018: ISTAT intercensal reconstruction of the resident population on
  1 January, by municipality, citizenship, sex and single year of age
  ([RIC](https://demo.istat.it/app/?i=RIC)). These figures use the 2019
  municipality classification.
- 2019-2026: resident population (POSAS) and foreign resident population
  (STRASA) on 1 January, by municipality, sex and single year of age
  ([POS](https://demo.istat.it/app/?i=POS), [STR](https://demo.istat.it/app/?i=STR)).
  Italian citizens are calculated as total minus foreign residents. The 2026
  files are those of 17 December 2026, which replaced the earlier ISTAT
  estimate.
- 2002-2018 demographic balance: intercensal reconstruction by municipality,
  sex and citizenship ([RBD](https://demo.istat.it/app/?i=RBD)), on the 2019
  municipalities.
- 2019-2025 demographic balance: total population
  ([P02](https://demo.istat.it/app/?i=P02)) and foreign residents
  ([P03](https://demo.istat.it/app/?i=P03)), by municipality and sex. Italian
  citizens are calculated as total minus foreign residents.
- 2019-2026 marital status: POSAS, as above. 2019-2025 households: P02, as above.
- 2002-2026 countries of citizenship and birth: residents by municipality, sex and
  country ([RCS](https://demo.istat.it/app/?i=RCS)).
- Codes and changes: current list of municipalities and administrative changes
  since 1991 ([ISTAT codes](https://www.istat.it/classificazione/codici-dei-comuni-delle-province-e-delle-regioni/)).
- Classifications: [SITUAS](https://situas.istat.it/web/#/territorio), read
  through its JSON API
  (`https://situas-servizi.istat.it/publish/reportspooljson?pfun=<report>&pdata=<dd/mm/yyyy>`)
  on 1 January 2026. Report 73, "Comuni - Caratteristiche del territorio",
  gives the altitude zone, the altitude of the town hall, coastal and
  small-island municipalities and the degree of urbanisation 2021. Report 74,
  "Comuni - Dimensione", gives the area in force in 2026. Report 75, "Comuni -
  Aree di policy", gives the 2020 inner areas classification used for the
  2021-2027 SNAI cycle. Report 61 gives the 2026 codes and the cadastral codes.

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

## Demographic balance

`05_balance.R` puts the balance of each calendar year from 2002 to 2025 on the
2026 boundaries, with the same crosswalk as the population. Its items are:

| Column | Content |
|---|---|
| `population_jan_1`, `population_dec_31` | residents at the start and at the end of the year |
| `births`, `deaths` | live births and deaths of residents |
| `internal_in`, `internal_out` | moves from and to other Italian municipalities |
| `foreign_in`, `foreign_out` | moves from and to other countries |
| `citizenship_change` | foreign residents who became Italian: positive for Italian citizens, negative for foreign residents |
| `territorial_change` | residents gained or lost through boundary changes (from 2019) |
| `statistical_adjustment` | ISTAT correction towards the census count (from 2019) |
| `before_split` | `TRUE` for split-off municipalities and their parents in the years before the split |

In every row, the population on 1 January plus all items equals the population on
31 December, and both ends match the population files. Four points matter when
using the data:

- Migration flows of 2002-2018 and of 2019-2025 are not comparable. In the
  reconstruction, ISTAT adds the correction towards the censuses to the migration
  flows; from 2019 it is the separate item `statistical_adjustment`. Births and
  deaths are not affected.
- When municipalities merged after 2018, moves between them before the merger are
  still counted in both `internal_in` and `internal_out`. Their difference is
  correct.
- Baranzate, Mappano and Misiliscemi have no flows before their first 1 January
  with data (2004, 2017 and 2022). Their flows are `NA` and stay in the parent
  municipalities; they are not estimated. The only values kept for these years
  are those of Misiliscemi in 2021, when ISTAT records its 8,415 residents as a
  `territorial_change` from Trapani.
- Territory transfers, such as the 949 residents moved between Agrigento and
  Favara in 2020, appear in `territorial_change` and are not undone.

## Marital status, households and countries

These datasets use the same crosswalk. Unlike the population, they are not estimated
for Baranzate, Mappano and Misiliscemi before the split: the new municipality is
`NA`, the parents keep the counts, and `before_split` marks both.

- Marital status: to protect confidentiality, ISTAT adds civil unions to married,
  divorced and widowed in municipalities with fewer than 20,000 residents.
  `06_marital_status.R` makes the same sums in the others, so the four classes have
  the same meaning everywhere.
- Households: the average size is not stored, because the package computes it after
  summing. It agrees with the published value within rounding; in 2019 some small
  municipalities differ by up to 0.15.
- Countries: the ISTAT files have known errors, kept as published. In 2019, the 195
  residents of Castellar (now in Saluzzo) are counted in Bonvicino, and the 387 of
  Ca' d'Andrea (now in Torre de' Picenardi) in Casale Cremasco-Vidolasco. In 2021 and
  2022, 17 municipalities differ by one to three persons by sex. In 2026, Lirio,
  Castegnero and Nanto are missing (5,967 residents). `09_validate.R` accepts only
  these differences.

## Municipal classifications

SITUAS reports read on 1 January 2026 already cover the 7,896 municipalities of
2026, so no crosswalk is needed. From that date, however, SITUAS assigns the 377
Sardinian municipalities the codes of the new Sardinian provinces (112 to 119),
while `Elenco-comuni-italiani.csv` and POSAS 2026 still use the previous codes
(provinces 90, 91, 92, 95 and 111). `04_classifications.R` matches the two lists
by cadastral code, which is unique in both. `02_crosswalk.R` uses the same match
to add the 377 new codes to `municipality_crosswalk`, so `harmonize_codes()`
converts them.

Factor levels use the official Italian labels:

- `altitude_zone`: Montagna interna, Montagna litoranea, Collina interna,
  Collina litoranea, Pianura (SITUAS codes 1 to 5), as in the ISTAT codelist
  `CL_ZONA_ALTIM` (`https://esploradati.istat.it/SDMXWS/rest/codelist/IT1/CL_ZONA_ALTIM`).
- `degurba`: Città, Piccole città e sobborghi, Zone rurali (codes 1 to 3), the
  short names of the three classes in the ISTAT note of 20 October 2025 on the
  2021 update of the degree of urbanisation
  (`https://www.istat.it/wp-content/uploads/2025/10/Nota-informativa-FUA-20-10-2025.pdf`).
- `inner_area`: Polo, Polo intercomunale, Cintura, Intermedio, Periferico,
  Ultraperiferico (codes A to F), as in the `DES_AI_2020` column of the 2020 map
  of inner areas published by the Department for Cohesion Policies (NUVAP,
  14 February 2022), without the class letter.

Seven municipalities were formed by mergers after the reference date for degree
of urbanisation (SITUAS 1 January 2022) or inner areas (SITUAS 1 January 2023).
ISTAT assigns their classes in SITUAS, and those values are kept.
`output/classification_merges.csv` compares each new municipality, by field,
with the municipalities that formed it and flags whether each value matches that
of the municipality with the largest resident population. This holds in every
case except the town hall altitude of Bardello con Malgesso e Bregano and
Uggiate con Ronago, which follows the new town hall. `09_validate.R` checks that
every class except altitude follows this rule.

The legal classification of mountain municipalities (totally, partially or not
mountainous, Law 991/1952) is not included: SITUAS has no such field, and the
ISTAT geographic statistics page on municipalities provides no file for the 2026
municipalities. SITUAS report 75 has a binary field `ZONE_MONTANE_2014`, which
does not distinguish totally from partially mountainous municipalities and is
not used.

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
not change. `09_validate.R` checks that each of the nine municipalities
changes by less than 10% between the last estimated year and the first year
with data (the actual change is under 3% for all of them).

The 2002-2018 reconstruction joins onto the 2019 permanent census. Some small
municipalities show large one-year changes in ISTAT's own figures, listed in
`output/large_changes.csv`.

Because `average_population` is the mean of 1 January in year t and year t+1,
it is `NA` in the last year.

## Publishing

The files listed in `R/sysdata.rda` are uploaded from `output/` as assets of a new
GitHub release (such as `v0.2.0-data`), and `itapop_release_url` in `R/cache.R` is
updated to point to it. The package compares the MD5 sum of each file with
`R/sysdata.rda`, so the assets must be the same files listed by
`10_release_files.R`: after any rebuild, that script runs again and all changed
files are uploaded. The release must exist before the package version that uses it
is published.
