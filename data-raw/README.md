# Building the itapop data

This directory holds the pipeline that rebuilds the GitHub release files and the
lookup tables in `data/` directly from ISTAT, MEF and election sources. From the package root, the
full build runs with:

```r
source("data-raw/run_all.R")
```

The pipeline requires R >= 4.1 together with `data.table`, `qs2`, `jsonlite` and
`pkgload`. A complete run downloads roughly 1.3 GB. The census tables, about 1 GB, take
most of an hour because the ISTAT web service is slow and accepts few requests per
minute; the other steps take about 15 minutes. Files under
`raw/`, `intermediate/` and `output/*.qs2` are unversioned, and `data-raw/` as a
whole is excluded from the built package via `.Rbuildignore`.

The ISTAT sources and the data built from them are licensed under
[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/);
[`inst/COPYRIGHTS`](../inst/COPYRIGHTS) lists sources and changes, and must be
updated whenever a source or a processing step changes. The description of every
data release must include the same attribution. The income data come from the Ministry
of Economy and Finance (MEF) under
[CC BY 3.0 IT](https://creativecommons.org/licenses/by/3.0/it/).

## Pipeline overview

| Stage | Script | Key outputs |
|---|---|---|
| Download | `00_download.R` | `raw/` (not versioned), `sources_manifest.csv` (URLs, sizes, MD5) |
| Parse | `01_read_sources.R` | `intermediate/sources_YYYY.qs2`: source codes as published, one file per year |
| Crosswalk | `02_crosswalk.R` | `crosswalk.csv` (versioned), `output/boundary_changes.csv`, `output/new_municipalities.csv` |
| Harmonize | `03_harmonize.R` | `output/population_YYYY.qs2` (zstd level 22), `data/*.rda` |
| Classifications | `04_classifications.R` | adds classification columns to `data/municipalities.rda`; `output/classification_merges.csv` |
| Balance | `05_balance.R` | `output/balance.qs2`: demographic balance by year, municipality, citizenship and sex |
| Marital status | `06_marital_status.R` | `output/marital_status_YYYY.qs2` |
| Households | `07_households.R` | `output/households.qs2` |
| Countries | `08_origin.R` | `output/origin_citizenship_YYYY.qs2`, `output/origin_birth_YYYY.qs2`, `data/countries.rda` |
| Education, employment | `09_census.R` | `output/education.qs2`, `output/employment.qs2` |
| Income | `10_income.R` | `output/income_total.qs2`, `output/income_class.qs2`, `output/income_source.qs2` |
| Fragility | `11_fragility.R` | `output/fragility_2021.qs2`, `output/fragility_2018.qs2` |
| Elections | `elections/01_votes.R` | votes and turnout of the general and European elections, in `intermediate/elections/` |
| Regional elections | `elections/03_regional.R`, which reads the sources with `elections/02_regional_read.R` | votes and turnout of the regional elections, in `intermediate/elections/` |
| Election files | `elections/04_package.R` | `output/election_votes_*.qs2`, `output/election_turnout_*.qs2`, `data/parties.rda`, `data/election_lists.rda` |
| Validate | `12_validate.R` | halts on any failed check; writes `output/large_changes.csv` for review |
| Release manifest | `13_release_files.R` | `R/sysdata.rda`: file names, sizes and MD5 checksums for the release |

Scripts 04 to 11 depend on the municipal tables and population files produced by
`03_harmonize.R`. `12_validate.R` checks the outputs of all preceding stages.

## Source files

- **2002-2018 population**: ISTAT intercensal reconstruction of the 1 January
  resident population by municipality, citizenship, sex and single year of age
  ([RIC](https://demo.istat.it/app/?i=RIC)), published on the 2019 municipal
  classification.
- **2019-2026 population**: resident population (POSAS) and foreign resident
  population (STRASA) on 1 January by municipality, sex and single year of age
  ([POS](https://demo.istat.it/app/?i=POS), [STR](https://demo.istat.it/app/?i=STR)).
  Italian citizens are computed as total minus foreign residents. The 2026 files
  are those released on 17 December 2026, replacing the earlier ISTAT estimate.
- **2002-2018 demographic balance**: intercensal reconstruction by municipality,
  sex and citizenship ([RBD](https://demo.istat.it/app/?i=RBD)), on 2019
  municipalities.
- **2019-2025 demographic balance**: balance of the total population
  ([P02](https://demo.istat.it/app/?i=P02)) and of foreign residents
  ([P03](https://demo.istat.it/app/?i=P03)), by municipality and sex. Italian
  citizens are computed as total minus foreign residents.
- **Marital status and households**: marital status (2019-2026) is extracted
  from POSAS; households (2019-2025) are extracted from P02.
- **2002-2026 countries of citizenship and birth**: residents by municipality,
  sex and country ([RCS](https://demo.istat.it/app/?i=RCS)).
- **Educational attainment and activity status**: municipal tables of the permanent
  census, read from the SDMX web service of
  [IstatData](https://esploradati.istat.it) (tables `DF_DCSS_ISTR_LAV_PEN_2_TV_1` and
  `DF_DCSS_ISTR_LAV_PEN_2_TV_3`), one file per category and pair of years.
- **Municipal fragility**: class and 12 indicators of the composite index (IFC) from IstatData, in the
  series with reference years 2021 and 2018. The value of the index is not published
  and is recomputed.
- **Income tax returns**: one file per tax year, 2002-2024, from the
  [open data of the MEF Department of Finance](https://www1.finanze.gov.it/finanze/analisi_stat/public/index.php?opendata=yes).
  The files for 2000 and 2001 are not used, because the package starts in 2002.
- **Elections**: archives of [Eligendo](https://elezionistorico.interno.gov.it) and open data of
  Friuli-Venezia Giulia, Sicilia, Trento and Bolzano. `00_download.R` does not download them: the
  files must be placed in `raw/elections/` with the names and MD5 sums listed in
  `elections/sources.csv`.
- **Codes and administrative changes**: current list of municipalities (its names
  are not updated after 2024, so names come from SITUAS report 61) and
  register of administrative changes since 1991
  ([ISTAT codes](https://www.istat.it/classificazione/codici-dei-comuni-delle-province-e-delle-regioni/)).
- **Territorial classifications**: [SITUAS](https://situas.istat.it/web/#/territorio),
  queried on 1 January 2026 through its JSON API
  (`https://situas-servizi.istat.it/publish/reportspooljson?pfun=<report>&pdata=<dd/mm/yyyy>`):
  - Report 61: 2026 municipality codes, names and cadastral codes.
  - Report 73 ("Comuni - Caratteristiche del territorio"): altitude zone, town
    hall altitude, coastal and small-island indicators and degree of
    urbanisation 2021.
  - Report 74 ("Comuni - Dimensione"): surface area in force in 2026.
  - Report 75 ("Comuni - Aree di policy"): 2020 inner areas classification for
    the 2021-2027 SNAI cycle.

In all age-disaggregated files, ages run from 0 to 100, where 100 denotes 100
and over.

## Boundary harmonization

Every year is projected onto the municipalities existing in the final POSAS year
(7,896 in 2026). Each historical source code is traced forward through the ISTAT
register of administrative changes until it lands on one of those 2026
municipalities.

Chains are built from two event types: suppressions (`ES`, mergers into an
existing or newly created municipality) and province transfers (`AP`, reassignment
to another province under a new code). `AQES` rows serve only as a cross-check
that every merger has a corresponding `ES` entry. The build aborts if any code
has multiple successors, enters a cycle, fails to resolve or still appears in
source data after suppression.

Counts from all source codes mapping to the same 2026 municipality are summed.
`crosswalk.csv` stores every mapping together with its full chain so that
individual conversions can be audited manually.

## Dataset-specific processing

### Demographic balance

`05_balance.R` harmonizes each calendar year from 2002 to 2025 onto 2026
boundaries using the same crosswalk as the population dataset. Columns produced:

| Column | Description |
|---|---|
| `population_jan_1`, `population_dec_31` | Residents on 1 January and 31 December |
| `births`, `deaths` | Live births and deaths of residents |
| `internal_in`, `internal_out` | Moves from and to other Italian municipalities |
| `foreign_in`, `foreign_out` | Moves from and to other countries |
| `citizenship_change` | Foreign residents acquiring Italian citizenship: positive for Italians, negative for foreigners |
| `territorial_change` | Residents gained or lost via boundary changes (from 2019) |
| `statistical_adjustment` | ISTAT correction towards the census count (from 2019) |
| `before_split` | `TRUE` for split-off municipalities and their parents in years prior to the split |

In every row, `population_jan_1` plus all flow and adjustment items equals
`population_dec_31`, and both boundary stocks match the population files. Four
caveats apply:

- Migration flows for 2002-2018 and 2019-2025 are not comparable. In the
  intercensal reconstruction, ISTAT folds the census correction into migration
  flows; from 2019 onward it is reported separately in `statistical_adjustment`.
  Births and deaths are unaffected.
- For municipalities that merged after 2018, pre-merger moves between them
  remain counted in both `internal_in` and `internal_out`; only their net
  difference is unaffected.
- Baranzate, Mappano and Misiliscemi have no flow series before their first
  1 January with data (2004, 2017 and 2022). Their flows are left as `NA` and
  stay in the parent municipalities without estimation. The sole exception is
  Misiliscemi in 2021, where ISTAT records its 8,415 residents as a
  `territorial_change` from Trapani.
- Boundary transfers, such as the 949 residents moved between Agrigento and
  Favara in 2020, remain in `territorial_change` and are not reversed.

### Marital status, households and countries

These three datasets share the same crosswalk. Unlike `istat_population()`,
counts for Baranzate, Mappano and Misiliscemi before their split are not
estimated: the new municipality is `NA`, the parent retains the counts, and
`before_split` flags both.

- **Marital status**: for confidentiality, ISTAT folds civil unions into
  married, divorced and widowed in municipalities with fewer than 20,000
  residents. `06_marital_status.R` applies the same aggregation to all other
  municipalities so the four classes stay consistent everywhere.
- **Households**: `average_household_size` is not stored on disk; `{itapop}`
  computes it after aggregation. The result matches published ISTAT values
  within rounding, except for differences of up to 0.15 in some small
  municipalities in 2019.
- **Countries**: known anomalies in the ISTAT source files are preserved as
  published. In 2019, the 195 residents of Castellar (now part of Saluzzo) are
  counted in Bonvicino, and the 387 residents of Ca' d'Andrea (now part of Torre
  de' Picenardi) in Casale Cremasco-Vidolasco. In 2021, 13
  municipalities differ by one to three persons between the sexes, and in 2022
  four differ by one person in the total. In 2026, Lirio, Castegnero and Nanto are
  absent. Lirio (122 residents) is rebuilt from the row of its province, which
  includes it; Castegnero and Nanto (5,845 residents) are in the same province and
  cannot be told apart. `incomplete` marks Castegnero and Nanto in 2026, whose values
  are `NA`, and the four municipalities of 2019, whose values are those of the source;
  `{itapop}` extends the mark to every total that contains them. `12_validate.R` accepts
  only these documented discrepancies.

### Education, employment and income

- **Education and employment**: only categories that do not overlap are kept, and the
  script stops unless they add up to the published totals. Combinations missing from
  the source have no residents and become zero. `12_validate.R` checks that the totals
  equal the population files of the following 1 January. Employment has no 2020 data,
  because the source publishes only the total for that year.
- **Income codes**: codes are converted with `harmonize_codes()`. In 2007 and 2017 the
  municipalities of some Sardinian provinces have the codes of the year before, and
  Lonato has code 17566 until 2007; `10_income.R` handles both cases.
- **Income of new municipalities**: the first tax returns of a new municipality cover
  few of its residents, for example 8 taxpayers in Mappano in 2013. Until the first
  complete year (Baranzate 2006, Mappano 2016, Misiliscemi 2021) they are added to the
  municipality of origin. For Mappano this is Caselle Torinese.
- **Hidden values**: classes and sources with few taxpayers are blank in the source and
  `NA` in the files. `incomplete` marks the rows that contain or leave out a blank.
- **Undisclosed income**: from 2023 the source publishes total income and the taxpayers
  who have one, so `10_income.R` adds to the income classes the category `"undisclosed"`,
  equal to the total minus the published classes. It is exactly zero in the
  municipalities without blanks and positive in the others; the script stops otherwise.
  Earlier years have no rows for it.
- **Taxpayers of each item**: total income, taxable income and net tax are kept with the
  number of taxpayers who have them, used by the MEF for its averages.
  `12_validate.R` reproduces the averages published for 2024.

### Municipal fragility

Each municipality has a class from 1 to 10, attached to its residents on 31 December. The
2018 series uses the municipalities of 31 December 2021 or later mergers, and where the
population files already count two of its municipalities as merged (codes 005122 and
012144 in 2022), residents are shared out by the population of one year before.
The value of the index is recomputed with the method of the ISTAT note (adjusted
Mazziotta-Pareto index with positive penalty). The national values of the indicators in
the base year, which get 100, are not in the source tables: they are means of the
municipal values weighted by area or residents, and for the two indicators in 20 classes
the class that best reproduces the published deciles of the base year.
The range of each indicator uses only 2021 in the 2021 series and 2018-2019 in the 2018
one. The note says all the years, but only this choice reproduces the published classes
for 99% of the municipalities (88-97% otherwise), also in years not used to choose it.
`11_fragility.R` stops if the recomputed classes match less than 98% of the published
ones in any year, or differ by more than one class.

`12_validate.R` checks that the shares of residents in classes 1-2 and 9-10 in 2023 equal
those published by ISTAT (41.7% and 9.2%).

### Municipal classifications

SITUAS reports read on 1 January 2026 already cover the 7,896 municipalities of
2026, so no boundary crosswalk is required. From that date, however, SITUAS
assigns the 377 Sardinian municipalities to the new Sardinian provinces (112 to
119), whereas `Elenco-comuni-italiani.csv` and POSAS 2026 retain the previous
codes (provinces 90, 91, 92, 95 and 111). `04_classifications.R` links the two
lists via cadastral code, which is unique in both. `02_crosswalk.R` uses the
same link to include those 377 new codes in `municipality_crosswalk` for
`harmonize_codes()`.

Official Italian factor labels are preserved:

- `altitude_zone`: Montagna interna, Montagna litoranea, Collina interna,
  Collina litoranea, Pianura (SITUAS codes 1 to 5), matching the ISTAT codelist
  `CL_ZONA_ALTIM` (`https://esploradati.istat.it/SDMXWS/rest/codelist/IT1/CL_ZONA_ALTIM`).
- `degurba`: Città, Piccole città e sobborghi, Zone rurali (codes 1 to 3), the
  short class names from the ISTAT note of 20 October 2025 on the 2021 degree of
  urbanisation update
  (`https://www.istat.it/wp-content/uploads/2025/10/Nota-informativa-FUA-20-10-2025.pdf`).
- `inner_area`: Polo, Polo intercomunale, Cintura, Intermedio, Periferico,
  Ultraperiferico (codes A to F), taken from the `DES_AI_2020` column of the
  2020 inner areas map published by the Department for Cohesion Policies (NUVAP,
  14 February 2022), without the class letter.

Seven municipalities resulted from mergers after the reference date of degree of
urbanisation (SITUAS 1 January 2022) or inner areas (SITUAS 1 January 2023). The
classes published by ISTAT in SITUAS are kept as is.
`output/classification_merges.csv` compares each merged municipality, field by
field, with its constituent municipalities and checks whether every value
matches the largest constituent by resident population. That holds in every case
except town hall altitude for Bardello con Malgesso e Bregano and Uggiate con
Ronago, which reflects the new town hall. `12_validate.R` enforces this check
for every field other than altitude.

The legal mountain municipality classification (totally, partially or not
mountainous, Law 991/1952) is omitted: SITUAS does not carry it, and the ISTAT
geographic statistics page provides no file for the 2026 municipalities. The
binary field `ZONE_MONTANE_2014` in SITUAS report 75 does not separate totally
from partially mountainous municipalities and is not used.

## Known limitations

- **Partial territory transfers**: transfers between municipalities that both
  continue to exist (`AQ`/`CE`, recorded in `output/boundary_changes.csv`)
  cannot be undone because source figures exist only at municipal level.
- **Split-off municipalities**: Baranzate (2004), Mappano (2017) and Misiliscemi
  (2021) were carved out of existing municipalities (Bollate for Baranzate;
  Caselle Torinese, Borgaro Torinese, Settimo Torinese and Leini for Mappano;
  Trapani for Misiliscemi), with first 1 January appearances in ISTAT data in
  2004, 2017 and 2022. Because ISTAT counts their earlier residents under the
  parent municipalities, `03_harmonize.R` estimates those prior years. For each
  citizenship, sex and age cell, it computes the new municipality's share of its
  parent in the first year with data, applies that share to earlier years of the
  parent, and transfers the resulting whole-number count from parent to child,
  keeping provincial, regional and national totals identical to ISTAT figures.
  Where multiple parents exist, allocation is proportional to the population
  each parent lost between the last year without data and the year after the first
  one with data. For Mappano one year would not be enough: on 1 January 2017 ISTAT
  took its 7,101 residents only from Caselle Torinese, Borgaro Torinese and Leini,
  and apparently corrected this during 2017 with internal moves that lowered Settimo Torinese
  by 1,233 residents and raised the other three by 319 to 443. The weights are
  0.643 for Caselle Torinese, 0.194 for Borgaro Torinese, 0.163 for Settimo
  Torinese and zero for Leini, which gained residents between 2016 and 2018. The
  published 2017 figures are kept, so the four series have a step in that year
  only. Before the first year with
  data, every row of both new and parent municipalities is flagged
  `estimated = TRUE`, even in cells unchanged by estimation. `12_validate.R`
  verifies that none of the nine municipalities changes by more than 10% between
  the last estimated year and the first observed year (the largest actual changes are
  -3.1% for Caselle Torinese, -3.0% for Mappano, -2.9% for Borgaro Torinese and +2.4%
  for Settimo Torinese, due to the 2017 figures, and under 2% for the other five).
- **Intercensal breaks**: the 2002-2018 reconstruction joins onto the 2019
  permanent census; some small municipalities exhibit large one-year changes in
  ISTAT's published figures, logged in `output/large_changes.csv`.
- **Final-year average population**: because `average_population` averages
  1 January counts of year t and year t+1, it is `NA` in the final year.

## Elections

The sources identify municipalities by name, so each name is matched to the municipality that had it
in the year of the election and then converted with the crosswalk. The build stops when a name has no
match or more than one.

`elections/list_party.csv` assigns a party to every list, by election, year and area, and
`elections/parties.csv` describes the parties. Both are edited by hand. A list led by one party goes
under it, with its parties in `components`; a list without a leader has a code of its own
(`joint`); civic, local and candidate lists are `local`. Assignments of the smallest lists are based
mostly on their name.

In 2018 and 2022 a ballot can be valid for the candidate of a single-member district and for no
list. `share_candidate_votes()` in `elections/functions.R` gives these votes to the lists of the
candidate by the rule of law 165/2017 (articles 58 and 77 of DPR 361/1957): in the whole district, in
proportion to the votes of the lists and by the largest remainders. The votes are then divided
among the municipalities, so that the sums are exact both by list in the district and by
candidate in the municipality. Large cities are split into several districts, which are summed after
this step. A list without a candidate in a district keeps its votes, and Valle d'Aosta (with
Trentino-Alto Adige for the Senate in 2022) has only candidates with one symbol, so
nothing is shared out. `list_votes` and `valid_votes` include the shared votes and are equal in these
elections.

`elections/suspect_rows.csv` lists 22 municipalities whose results for the Chamber and the Senate in
the same year are so different that the source is probably wrong. They are kept as published, apart from the votes for a candidate only:
`elections/01_votes.R` checks that the recorded shares are still in the data, and the help of
`eligendo_elections()` names the municipalities.

Counts of a municipality that contradict each other are set to `NA` by `drop_contradictions()` in
`elections/functions.R`, with the same rules in every election. Exchanged rows are corrected in the
code only when the other elections prove the error. `12_validate.R` compares the totals with the
official results of the national elections and lists the known differences. For the lists of 2018 they
are at most 142 votes. In 2022 they are larger, because the votes of the lists of a coalition differ between
official sources even before the votes for a candidate only are shared out. In Toscana, Impegno Civico
has 7,642 such votes in the files by municipality, 9,240 in the figures of the central electoral
offices, which Eligendo uses for districts and national totals, and 7,921 in those corrected by the
[Giunta delle elezioni](https://www.camera.it/deputati/elezioni/risultati-19-relazioni-csv-excel) of
the Chamber. The votes shared out are nearly the same in the three versions (279, 334 and 290).
Sharing them out by municipality, by multi-member district, by constituency or nationally, in equal
parts or without the smallest lists was also tried on 28 districts, and is further from Eligendo.
`12_validate.R` compares the Chamber with both versions.

## Publishing a data release

For a new data release, the files recorded in `R/sysdata.rda` are uploaded from
`output/` as assets of a new GitHub release (for example `v0.2.0-data`), and
`itapop_release_url` in `R/cache.R` is updated accordingly. Because `{itapop}`
verifies every downloaded file against its MD5 checksum in `R/sysdata.rda`, the
uploaded assets must match the exact files catalogued by `13_release_files.R`:
after any rebuild, that script is run again and every modified file is uploaded.
The data release must be published before the package version that references
it.
