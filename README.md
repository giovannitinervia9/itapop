# itapop

<!-- badges: start -->
[![R-CMD-check](https://github.com/giovannitinervia9/itapop/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/giovannitinervia9/itapop/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

`{itapop}` provides ISTAT data on the population of Italian municipalities:
residents by sex, citizenship, age, marital status and country of origin, the
yearly demographic balance and households.

Every year uses the 7,896 municipalities that existed on 1 January 2026. When
two or more municipalities merged, their counts are summed in all years, so each
municipal series stays comparable over time.

## Installation

```r
# install.packages("pak")
pak::pak("giovannitinervia9/itapop")
```

## Getting data

`get_itapop()` returns any dataset. An `istat_*()` function says what to load, with
the options of that dataset; the other arguments of `get_itapop()` say which years
and areas.

```r
library(itapop)

# Residents of every region in 2026
get_itapop(istat_population(), years = 2026, geo_level = "region")

# Italy by year, sex and single year of age
get_itapop(istat_population(by = c("sex", "age")), years = 2002:2026, geo_level = "national")

# Births, deaths and moves of Italian and foreign residents, by municipality of Sicilia
get_itapop(istat_balance(by = "citizenship"), years = 2025, region = "Sicilia")
```

| Dataset | Content | Years | Breakdowns in `by` |
|---|---|---|---|
| `istat_population()` | residents on 1 January and average population | 2002-2026 | `sex`, `citizenship`, `age` |
| `istat_balance()` | births, deaths, moves and other changes during the year | 2002-2025 | `sex`, `citizenship` |
| `istat_origin()` | residents on 1 January by country of citizenship or birth | 2002-2026 | `country`, `sex` |
| `istat_marital_status()` | residents on 1 January by marital status | 2019-2026 | `marital_status`, `sex`, `age` |
| `istat_households()` | households and institutional households on 31 December | 2019-2025 | none |

Breakdowns not listed in `by` are summed out. The help page of each function, such
as `?istat_balance`, describes its columns and limits. The result is a `data.frame`
with one row per group and the names of areas next to their codes.

The data files are in a
[GitHub release](https://github.com/giovannitinervia9/itapop/releases/tag/v0.2.0-data)
and take 130 MB in total, from 0.3 to 6 MB each. They are downloaded on first use
and kept in a local cache (`tools::R_user_dir("itapop", "cache")`). Interactive
sessions ask before downloading; scripts need `download = TRUE`. Files that a new
version of the package has updated are downloaded again in the same way.
`download_itapop()` downloads a dataset in advance, and `clear_itapop_cache()`
deletes the files.

## Age groups

`age_breaks`, in `istat_population()` and `istat_marital_status()`, sums single
years of age into groups. It takes the lower bound of each group, starting at 0, and
returns an `age_group` column in place of `age`. The last group is open: age 100
stands for 100 and over.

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

## Countries

`istat_origin()` counts residents by citizenship or, with `type = "birth"`, by
country of birth. `countries` selects some of them by code or Italian name, as listed
in the `countries` table.

```r
get_itapop(istat_origin(countries = c("Romania", "Marocco")),
           years = c(2002, 2025), geo_level = "region", region = "Sicilia")
#>   year region_code region_name country_code country_name population_jan_1
#> 1 2002          19     Sicilia          235      Romania             1125
#> 2 2002          19     Sicilia          436      Marocco             4835
#> 3 2025          19     Sicilia          235      Romania            44515
#> 4 2025          19     Sicilia          436      Marocco            15066
```

## Geographic filters

`region`, `province` and `municipality` keep only the selected municipalities.
Each accepts codes or case-insensitive names; provinces can also be specified by
two-letter abbreviation. Multiple values in one argument are combined, and
multiple arguments must all match. The filters use 2026 boundaries and provinces
in every year and work at every `geo_level`.

Names shared by multiple municipalities, such as Samone (Torino and Trento),
raise an error listing their codes; the code must be used instead.

`municipality` also accepts the new Sardinian codes used by ISTAT SITUAS from
1 January 2026, such as 112050 for Sassari, but the output keeps the codes of the
population files (90064). `province` accepts only the provinces of the population
files, not the new Sardinian ones (112 to 119).

## Municipal classifications

The `municipalities` table also includes ISTAT classifications of the 2026
municipalities: altitude zone, town hall altitude, area, coastal and
small-island status, degree of urbanisation (DEGURBA 2021) and inner areas
classification (SNAI 2020). `get_itapop()` does not attach them, but they can be
merged with its output by `municipality_code` and used to aggregate the
population. The classes keep the official Italian labels used by ISTAT, such as
"Pianura", "Città" or "Polo"; `?municipalities` explains each class.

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

The classifications describe the 2026 municipalities and are the same for every
year. The legal classification of mountain municipalities (totally, partially or
not mountainous) is not included because no official ISTAT source covers the 2026
municipalities.

## Linking other municipal data

Data from other sources, such as deaths, hospital admissions, election results
or tax returns, use the municipality codes valid in their own year. Many of
those codes no longer exist: since 2002, mergers have retired 334 municipality
codes, and moves to another province have changed codes almost 400 times.

Joining such data directly to the 2026 population table causes two problems.
Rows with old codes find no match and are dropped. When one municipality
absorbed another, the surviving code matches the combined post-merger
population while missing the counts from the suppressed municipality, which
makes computed rates too low.

`harmonize_codes()` fixes both problems by adding a `harmonized_code` column
with the 2026 code that each old code maps to. Once converted, rows can be
summed by `harmonized_code` before joining to the population table.

In the following example, the death counts are made up. In 2018, Riva Valdobbia
(code 2114) was still a separate municipality before merging into Alagna
Valsesia (2002) in 2019. Torre de' Busi carried the Lecco code 97080 until January
2018, when it moved to the province of Bergamo as 16215.

```r
deaths <- data.frame(
  year   = 2018,
  code   = c(2002, 2114, 97080, 15146),
  deaths = c(9, 4, 21, 13650)
)
pop <- get_itapop(istat_population(), years = 2018)
```

A direct join to `pop` keeps only two of the four rows. The deaths of Riva
Valdobbia and Torre de' Busi are lost, and Alagna Valsesia is paired with its
post-merger population of 696 while counting only 9 of its 13 deaths.

Calling `harmonize_codes()` maps both 2002 and 2114 to 2002, and maps 97080 to
16215. Summing deaths by `harmonized_code` before merging restores Torre de'
Busi and gives Alagna Valsesia all 13 deaths.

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

Each old code always maps to the same 2026 municipality, even when a
municipality's code changed more than once. Torre de' Busi was 016215
(Bergamo), then 097080 (Lecco) from 1992 to January 2018, and then 016215
again. Sardinian municipalities changed codes when the provinces were
reorganized in 2006 and again in 2016; some went back to their old code and
others got a new one. The codes of the new Sardinian provinces (112 to 119),
used by ISTAT from 1 January 2026, also map to the 2026 municipalities. The year
only checks whether a code was still in use. A code used after it was retired returns `NA`, which usually points to an error
in the input data. A code stays valid in the year of the change that retires
it, because ISTAT counts on 1 January of that year still use the old code.
Codes used before they existed are not checked. The full mapping table is
`municipality_crosswalk`, while `municipalities`, `provinces` and `regions` list the 2026 codes and names.

## Sources

- 2002-2018: [intercensal reconstruction](https://demo.istat.it/app/?i=RIC) of
  the resident population on 1 January, by municipality, citizenship, sex and
  age.
- 2019-2026: [resident population](https://demo.istat.it/app/?i=POS) (POSAS)
  and [foreign resident population](https://demo.istat.it/app/?i=STR) (STRASA)
  on 1 January. Italian citizens are obtained as total minus foreign residents.
  The 2026 figures are those released by ISTAT on 17 December 2026. Marital status
  comes from the POSAS files.
- Demographic balance: [intercensal reconstruction](https://demo.istat.it/app/?i=RBD)
  for 2002-2018, then balance of the [total](https://demo.istat.it/app/?i=P02) and
  [foreign](https://demo.istat.it/app/?i=P03) population. Households come from the
  balance of the total population.
- Countries: [residents by citizenship or country of birth](https://demo.istat.it/app/?i=RCS).
- Codes: [list of municipalities and administrative changes since 1991](https://www.istat.it/classificazione/codici-dei-comuni-delle-province-e-delle-regioni/).
- Classifications: [SITUAS](https://situas.istat.it/web/#/territorio), the
  ISTAT system of territorial units, on 1 January 2026 (reports "Comuni -
  Caratteristiche del territorio", "Comuni - Dimensione" and "Comuni - Aree di
  policy"); see also
  [main geographic statistics on municipalities](https://www.istat.it/classificazione/principali-statistiche-geografiche-sui-comuni/).

## Method and limits

Each code in the sources is traced through the ISTAT record of administrative
changes to the municipality that contains it in 2026, and the counts are
summed. The build stops if a code cannot be traced or leads to more than one
municipality. It also checks that national totals by citizenship and sex match
the sources in every year.

The municipal series have some remaining limits:

- Land transferred between two municipalities that both still exist stays where
  ISTAT counted it in each year. In almost all cases, that land had few or no
  residents.
- The 2002-2018 figures come from an ISTAT reconstruction that links the 2011
  census to the 2019 permanent census. A few small municipalities show large
  year-to-year changes in those figures.
- Migration flows of 2002-2018 and of 2019-2025 are not comparable, because ISTAT
  treats the correction towards the censuses differently (see `?istat_balance`).
- Baranzate (2004), Mappano (2017) and Misiliscemi (2021) were created from
  parts of other municipalities. ISTAT publishes no data for them before their
  first 1 January, in 2004, 2017 and 2022. In `istat_population()`, their
  population in earlier years is estimated: for each citizenship, sex and age group, the new municipality
  keeps the share of its parent municipality that it had in its first year.
  These estimated counts are subtracted from the parent municipalities, so
  totals for provinces, regions and Italy stay the same. Before the first year
  with data, every row for both the new and parent municipalities has
  `estimated = TRUE`, even for cells the estimate did not change. For Mappano,
  the estimate comes almost entirely from Caselle Torinese, Borgaro Torinese
  and Leinì, which lost residents in 2017. Settimo Torinese did not lose
  residents that year and keeps its ISTAT figures. The other datasets are not
  estimated: the new municipalities have missing values, their counts stay in the
  municipalities they came from, and `before_split` marks both.

The scripts that build the data from the ISTAT files are in
[`data-raw/`](data-raw/README.md), together with the full list of code
conversions.

## License

Code: MIT. Data: ISTAT, [CC BY 4.0](https://www.istat.it/note-legali/).
