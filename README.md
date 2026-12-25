# itapop <img src="man/figures/logo.png" align="right" height="139" alt="itapop logo" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/giovannitinervia9/itapop/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/giovannitinervia9/itapop/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

`{itapop}` gives R users direct access to ISTAT demographic data for Italian
municipalities: resident population by sex, citizenship, age, marital status and
country of origin, educational attainment and activity status, together with the
annual demographic balance and household counts. It also includes taxpayers and
income from the tax returns published by the Ministry of Economy and Finance (MEF),
and the results of general, European and regional elections.

All series are harmonized to the 7,896 municipalities in force on 1 January 2026.
Wherever municipalities merged in the past, their counts are summed across every
year so that municipal time series remain consistent over time.

## Installation

```r
# install.packages("pak")
pak::pak("giovannitinervia9/itapop")
```

## Quick start and datasets

All data retrieval goes through `get_itapop()`. Its first argument is a
constructor, `istat_*()`, `mef_income()` or `eligendo_elections()`, specifying which dataset and demographic breakdowns to
load; the remaining arguments choose the years, geographic aggregation level
(`geo_level`) and area filters.

```r
library(itapop)

# Residents of every region in 2026
get_itapop(istat_population(), years = 2026, geo_level = "region")

# Italy by year, sex and single year of age
get_itapop(istat_population(by = c("sex", "age")), years = 2002:2026, geo_level = "national")

# Votes by party in the 2024 European elections, by province
get_itapop(eligendo_elections("europee"), years = 2024, geo_level = "province")

# Births, deaths and moves of Italian and foreign residents, by municipality of Sicilia
get_itapop(istat_balance(by = "citizenship"), years = 2025, region = "Sicilia")
```

Ten datasets are available:

| Constructor | Content | Years | Available `by` breakdowns |
|---|---|---|---|
| `istat_population()` | Residents on 1 January and average population | 2002-2026 | `sex`, `citizenship`, `age` |
| `istat_balance()` | Births, deaths, moves and other annual changes | 2002-2025 | `sex`, `citizenship` |
| `istat_origin()` | Residents on 1 January by country of citizenship or birth | 2002-2026 | `country`, `sex` |
| `istat_marital_status()` | Residents on 1 January by marital status | 2019-2026 | `marital_status`, `sex`, `age` |
| `istat_households()` | Households and institutional households on 31 December | 2019-2025 | none |
| `istat_education()` | Residents aged 9 and over by educational attainment on 31 December | 2018-2025 | `education`, `sex`, `age` |
| `istat_employment()` | Residents aged 15 and over by activity status on 31 December | 2018-2019, 2021-2025 | `activity_status`, `sex`, `age` |
| `istat_fragility()` | Municipal fragility index, and residents by class of the index on 31 December | 2021-2023, or 2018-2019 and 2021-2022 in the earlier series | `fragility_class` |
| `mef_income()` | Taxpayers and income from tax returns | 2002-2024 | `income_class` or `income_source` |
| `eligendo_elections()` | Votes by party or list, and turnout, in elections | 1995-2025, only years with elections | `party`, `list`, `candidate` (regional elections) |

Any breakdown omitted from `by` is summed out. By default, `istat_population()`,
`istat_balance()` and `mef_income()` return totals, whereas the other datasets keep
their main breakdown, such as `"country"` in `istat_origin()` or `"party"` in
`eligendo_elections()`. Each constructor's help
page (for example `?istat_balance`) documents its columns and caveats.
`get_itapop()` returns a `data.frame` with one row per group and area names
placed next to their codes.

The [vignette](https://github.com/giovannitinervia9/itapop/blob/master/vignettes/itapop.Rmd) first explains the main functions step by
step, then answers five questions with complete examples, from ageing by province
to foreign citizenships by region.

### Downloads and caching

The full collection of data files is hosted in a
[GitHub release](https://github.com/giovannitinervia9/itapop/releases/tag/v0.2.0-data)
and totals 157 MB (0.1 to 7 MB per file). Files are downloaded on first use and
stored locally in `tools::R_user_dir("itapop", "cache")`. Interactive sessions
ask for confirmation before downloading, while non-interactive scripts require
`download = TRUE`. Whenever a newer version of `{itapop}` updates a file, the
updated file is fetched again under the same rule. `download_itapop()` fetches a
dataset ahead of time for offline use, and `clear_itapop_cache()` deletes all
cached files.

## Common queries

### Grouping ages

Both `istat_population()` and `istat_marital_status()` accept `age_breaks`, which
aggregates single years of age into intervals defined by their lower bounds
starting at 0. It replaces `age` with an `age_group` column whose final interval
is open-ended (age 100 denotes 100 and over).

```r
# Province of Napoli ("NA") in 2026, by broad age group
napoli <- get_itapop(istat_population(by = "age", age_breaks = c(0, 15, 65)),
                     years = 2026, geo_level = "province", province = "NA")
napoli[, c("province_name", "age_group", "population_jan_1")]
#>   province_name age_group population_jan_1
#> 1        Napoli      0-14           399528
#> 2        Napoli     15-64          1939306
#> 3        Napoli       65+           619470
```

### Selecting countries

`istat_origin()` counts residents by citizenship by default, or by country of
birth when `type = "birth"`. The `countries` argument filters to specific
countries by ISTAT code or Italian name from the `countries` table.

```r
get_itapop(istat_origin(countries = c("Romania", "Marocco")),
           years = c(2002, 2025), geo_level = "region", region = "Sicilia")
#>   year region_code region_name country_code country_name population_jan_1 incomplete
#> 1 2002          19     Sicilia          235      Romania             1125      FALSE
#> 2 2002          19     Sicilia          436      Marocco             4835      FALSE
#> 3 2025          19     Sicilia          235      Romania            44515      FALSE
#> 4 2025          19     Sicilia          436      Marocco            15066      FALSE
```

`incomplete` is `TRUE` for areas that include a municipality missing from the ISTAT
files (Castegnero and Nanto in 2026) or with unreliable figures (four municipalities in
2019); see `?istat_origin`.

### Filtering by area

The `region`, `province` and `municipality` arguments restrict the query to the
chosen municipalities. Each accepts ISTAT codes or names, whatever their case,
accents and hyphens, and `province` also accepts two-letter abbreviations. Multiple entries in one
argument are combined (union), whereas multiple arguments must all be satisfied
(intersection). Filters apply 2026 boundaries and provinces in every year and
work at every `geo_level`.

Municipality names shared by more than one province, such as Samone (Torino and
Trento), raise an error listing the matching codes, unless `province` or `region`
leaves only one of them.

`municipality` also recognises the new Sardinian codes used by ISTAT SITUAS from
1 January 2026, such as 112050 for Sassari, while the returned table keeps the
codes of the population files (90064). `province` accepts only the province
codes present in the population files, not the new Sardinian provinces (112 to
119).

## Territorial classifications

The bundled `municipalities` table carries ISTAT territorial classifications for
the 2026 municipalities: altitude zone, town hall altitude, surface area,
coastal and small-island indicators, degree of urbanisation (DEGURBA 2021) and
inner areas (SNAI 2020). `get_itapop()` does not attach these attributes
automatically, but merging on `municipality_code` allows population counts to be
grouped by any classification. Official ISTAT Italian labels (such as `"Pianura"`,
`"Città"` or `"Polo"`) are preserved throughout; `?municipalities` defines every
class.

```r
pop <- get_itapop(istat_population(), years = 2026)
pop <- merge(pop, municipalities[, c("municipality_code", "degurba")],
             by = "municipality_code")
aggregate(population_jan_1 ~ degurba, data = pop, FUN = sum)
#>                     degurba population_jan_1
#> 1                     Città         21703102
#> 2 Piccole città e sobborghi         26753309
#> 3               Zone rurali         10450943

# Share of residents aged 65 and over by inner area class
pop <- get_itapop(istat_population(by = "age", age_breaks = c(0, 65)), years = 2026)
pop <- merge(pop, municipalities[, c("municipality_code", "inner_area")],
             by = "municipality_code")
tab <- xtabs(population_jan_1 ~ inner_area + age_group, data = pop)
round(100 * proportions(tab, margin = 1), 1)
#>                     age_group
#> inner_area           0-64  65+
#>   Polo               74.6 25.4
#>   Polo intercomunale 74.9 25.1
#>   Cintura            75.7 24.3
#>   Intermedio         74.3 25.7
#>   Periferico         73.0 27.0
#>   Ultraperiferico    71.9 28.1
```

These classifications describe the 2026 municipalities and stay constant across
years. The legal classification of mountain municipalities (totally, partially
or not mountainous) is excluded because no official ISTAT source covers the 2026
municipalities.

## Aligning external municipal data

External municipal datasets, such as deaths, hospital admissions, election
results or tax returns, carry the municipality codes valid in their own year.
Since 2002, mergers have retired 334 municipality codes and transfers between
provinces have altered codes nearly 400 times.

Joining such data directly to the 2026 population table introduces two errors:
rows with retired codes fail to match and disappear, and when one municipality
absorbed another, the surviving code matches the combined post-merger population
while omitting counts from the suppressed municipality, which biases computed
rates downward.

`harmonize_codes()` solves both problems by adding a `harmonized_code` column
containing the 2026 municipality code corresponding to each historical code.
Summing external counts by `harmonized_code` before merging brings both tables
onto the same boundaries.

The example below uses made-up 2018 death counts. In 2018, Riva Valdobbia (code
2114) was still separate before merging into Alagna Valsesia (2002) in 2019, and
Torre de' Busi carried the Lecco code 97080 until January 2018, when it moved to
the province of Bergamo as 16215.

```r
deaths <- data.frame(
  year   = 2018,
  code   = c(2002, 2114, 97080, 15146),
  deaths = c(9, 4, 21, 13650)
)
pop <- get_itapop(istat_population(), years = 2018)
```

Merging directly with `pop` drops Riva Valdobbia and Torre de' Busi, leaving
only two of the four rows, and pairs Alagna Valsesia's post-merger population of
696 with just 9 of its 13 deaths.

Running `harmonize_codes()` maps both 2002 and 2114 to 2002, and maps 97080 to
16215. Aggregating by `harmonized_code` before joining restores Torre de' Busi
and assigns Alagna Valsesia all 13 deaths.

```r
deaths <- harmonize_codes(deaths, code = "code", year = "year")
deaths
#>   year  code deaths harmonized_code
#> 1 2018  2002      9            2002
#> 2 2018  2114      4            2002
#> 3 2018 97080     21           16215
#> 4 2018 15146  13650           15146

deaths <- aggregate(deaths ~ harmonized_code, data = deaths, FUN = sum)
rates <- merge(deaths, pop, by.x = "harmonized_code", by.y = "municipality_code")
rates$per_1000 <- round(1000 * rates$deaths / rates$population_jan_1, 1)
rates[, c("municipality_name", "deaths", "population_jan_1", "per_1000")]
#>   municipality_name deaths population_jan_1 per_1000
#> 1   Alagna Valsesia     13              696     18.7
#> 2            Milano  13650          1380995      9.9
#> 3    Torre de' Busi     21             2125      9.9
```

Every historical code resolves to a single 2026 municipality, even after
multiple code changes. Torre de' Busi was 016215 (Bergamo), switched to 097080
(Lecco) from 1992 to January 2018, and then returned to 016215. Sardinian
municipalities changed codes during the 2006 and 2016 province reorganisations,
with some reverting to earlier codes and others receiving new ones. The new
Sardinian province codes (112 to 119), used by ISTAT from 1 January 2026, also
map to the 2026 municipalities. The `year` argument only checks whether a code
was still active: a code used after its retirement returns `NA`, which usually
indicates an error in the input data. A code remains valid in the year of the
change that retires it, because ISTAT counts on 1 January of that year still use
the old code; codes used before they existed are not checked. The complete
lookup table is `municipality_crosswalk`, while `municipalities`, `provinces`
and `regions` list the 2026 codes and names.

## Data sources

- 2002-2018 population: [intercensal reconstruction](https://demo.istat.it/app/?i=RIC)
  of the resident population on 1 January by municipality, citizenship, sex and
  age.
- 2019-2026 population and marital status:
  [resident population](https://demo.istat.it/app/?i=POS) (POSAS) and
  [foreign resident population](https://demo.istat.it/app/?i=STR) (STRASA) on
  1 January. Italian citizens are calculated as total minus foreign residents.
  The 2026 figures are those released by ISTAT on 17 December 2026. Marital
  status comes from the POSAS files.
- Demographic balance and households:
  [intercensal reconstruction](https://demo.istat.it/app/?i=RBD) for 2002-2018,
  followed by the balance of the [total](https://demo.istat.it/app/?i=P02) and
  [foreign](https://demo.istat.it/app/?i=P03) population. Households come from
  the total population balance.
- Country of citizenship or birth:
  [residents by citizenship or country of birth](https://demo.istat.it/app/?i=RCS).
- Educational attainment and activity status: permanent census of population and
  housing, municipal tables of [IstatData](https://esploradati.istat.it).
- Taxpayers and income:
  [income tax returns by municipality](https://www1.finanze.gov.it/finanze/analisi_stat/public/index.php?opendata=yes)
  of the MEF Department of Finance.
- Elections: [Eligendo](https://elezionistorico.interno.gov.it), the archive of the
  Ministry of the Interior, and the open data of
  [Friuli-Venezia Giulia](https://www.dati.friuliveneziagiulia.it),
  [Sicilia](https://dati.regione.sicilia.it), [Trento](https://dati.trentino.it) and
  [Bolzano](https://data.civis.bz.it) for their own elections.
- Municipal fragility: composite index of municipal fragility (IFC), from IstatData.
- Administrative codes and changes:
  [list of municipalities and administrative changes since 1991](https://www.istat.it/classificazione/codici-dei-comuni-delle-province-e-delle-regioni/).
- Territorial classifications: [SITUAS](https://situas.istat.it/web/#/territorio),
  the ISTAT system of territorial units, read on 1 January 2026 (reports
  "Comuni - Caratteristiche del territorio", "Comuni - Dimensione" and
  "Comuni - Aree di policy"); see also
  [main geographic statistics on municipalities](https://www.istat.it/classificazione/principali-statistiche-geografiche-sui-comuni/).

## Method and limitations

Every code appearing in the source files is traced through the ISTAT register of
administrative changes to the municipality containing it in 2026, and counts are
summed. The build halts if any code cannot be resolved or maps to more than one
municipality, and verifies that national totals by citizenship and sex match the
sources in every year.

Four limitations remain in the municipal series:

- Territory transfers between municipalities that both continue to exist remain
  where ISTAT counted them in each year. In nearly all cases, the transferred
  territory had few or no residents; the exceptions, such as the 949 residents
  moved from Agrigento to Favara in 2020, are listed in `?istat_population`.
- The 2002-2018 figures come from an ISTAT reconstruction linking the 2011
  census to the 2019 permanent census. A few small municipalities display large
  year-to-year jumps in those published figures.
- Migration flows from 2002-2018 and from 2019-2025 are not comparable, because
  ISTAT treats the census adjustment differently in the two periods (see
  `?istat_balance`).
- Baranzate (2004), Mappano (2017) and Misiliscemi (2021) were split off from
  other municipalities, so ISTAT publishes no data for them before their first
  1 January (2004, 2017 and 2022). In `istat_population()`, their population in
  earlier years is estimated: within each citizenship, sex and age group, the
  new municipality keeps the share of its parent municipality observed in its
  first year with data, and those estimated counts are subtracted from the
  parent so that provincial, regional and national totals stay unchanged. Before
  the first year with data, every row for both the new and parent municipalities
  carries `estimated = TRUE`, even for cells the estimate did not alter. For
  Mappano, the estimate comes from Caselle Torinese, Borgaro Torinese and
  Settimo Torinese, in proportion to the residents they lost between 2016 and
  2018; Leini did not lose residents and keeps its published figures. The
  published figures of these four municipalities for 2017 are inconsistent with
  those of 2018, apparently because the residents taken from Settimo Torinese were
  moved one year late. The other
  datasets are not estimated: the new municipalities have missing values, their
  counts remain in the parent municipalities, and `before_split` flags both.
  Rates of the parent municipalities that combine `istat_population()` with
  another dataset are therefore wrong in those years (see `?istat_population`).
  Above municipality level the two columns are absent, and `get_itapop()` gives a
  message when a filter selects only some of the municipalities of a split. In
  `istat_households()`, `istat_education()`, `istat_employment()` and
  `istat_fragility()`, counted on 31 December, Misiliscemi has data from 2021.
  In `mef_income()`, Baranzate, Mappano and Misiliscemi have data from
  tax years 2006, 2016 and 2021.

Income data have limitations of their own, such as values hidden for confidentiality
and changes in tax rules: see `?mef_income`.

Election files have no ISTAT codes, so municipalities are matched by name. Votes are
published by list, not by party: `{itapop}` assigns each list to a party, and the table
`election_lists` shows every choice so that lists can be grouped differently. Some regional
elections are not available: see `?eligendo_elections`.

The scripts that rebuild the data from the source files and the full table of code
conversions are in [`data-raw/`](https://github.com/giovannitinervia9/itapop/blob/master/data-raw/README.md).

## License and attribution

**Code**: MIT.

**Data**: based on data published by [ISTAT](https://www.istat.it), the Italian
National Institute of Statistics, under the
[Creative Commons Attribution 4.0 license](https://creativecommons.org/licenses/by/4.0/)
(CC BY 4.0), as stated in the [ISTAT legal notes](https://www.istat.it/note-legali/).
The original data were modified: they were harmonized to the municipalities of
1 January 2026, aggregated and, where stated, estimated. The modified data are
released under the same license. [`inst/COPYRIGHTS`](https://github.com/giovannitinervia9/itapop/blob/master/inst/COPYRIGHTS) lists all
sources and changes.

Income data are based on the open data of the
[Ministry of Economy and Finance, Department of Finance](https://www1.finanze.gov.it/finanze/analisi_stat/public/index.php?opendata=yes),
released under
[Creative Commons Attribution 3.0 Italy](https://creativecommons.org/licenses/by/3.0/it/)
(CC BY 3.0 IT) and modified in the same way.

Election data are based on the open data of the Ministry of the Interior, Regione Siciliana
and the provinces of Trento and Bolzano (CC BY 4.0 or public domain) and of Regione
Friuli-Venezia Giulia (IODL 2.0), modified in the same way and with parties assigned to the
lists by `{itapop}`.

Works that use the data must credit the source, link to the license and state that the
data were modified. For example:

> Source: ISTAT data (CC BY 4.0), harmonized with the R package itapop.
>
> Source: MEF - Dipartimento delle Finanze data (CC BY 3.0 IT), harmonized with the R package itapop.
>
> Source: Ministero dell'Interno, Eligendo data (CC BY 4.0), harmonized with the R package itapop.

`{itapop}` is an independent project. ISTAT, the MEF and the other sources have not reviewed or endorsed the package
or the changes made to the data.
