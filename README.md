# itapop

<!-- badges: start -->
[![R-CMD-check](https://github.com/giovannitinervia9/itapop/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/giovannitinervia9/itapop/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

`{itapop}` provides the resident population of Italian municipalities from 2002
to 2026, broken down by sex, citizenship (Italian or foreign) and single year
of age. All figures come from ISTAT.

Every year uses the 7,896 municipalities that existed on 1 January 2026. When
two or more municipalities merged, their populations are summed in all years so
each municipal series stays comparable over time.

## Installation

```r
# install.packages("pak")
pak::pak("giovannitinervia9/itapop")
```

## Population data

`get_itapop()` loads one or more years and aggregates the population by
municipality, province, region or Italy as a whole. Sex, citizenship and age
are kept by default and can be summed out.

```r
library(itapop)

# Italy, 2019-2026, by year and age
italy <- get_itapop(2019:2026, geo_level = "national",
                    by_sex = FALSE, by_citizenship = FALSE)

# Regional totals in 2026
regions <- get_itapop(2026, geo_level = "region",
                      by_sex = FALSE, by_citizenship = FALSE, by_age = FALSE)

# All municipalities in 2024, by sex, citizenship and age (3.2 million rows)
pop <- get_itapop(2024)
```

The output has one row per group, with region, province and municipality names
next to their codes, two population columns and an `estimated` flag:

| Column | Content |
|---|---|
| `resident_population_jan_1` | Residents on 1 January of the year |
| `average_population` | Mean of residents on 1 January of the year and 1 January of the next year; `NA` for 2026 |
| `estimated` | `TRUE` when counts are estimated (municipality level only; see below) |

Ages run from 0 to 100, where 100 means 100 and over.

Each year is stored as a file of up to 3.5 MB in a
[GitHub release](https://github.com/giovannitinervia9/itapop/releases/tag/v0.1.0-data).
Files are downloaded on first use and read from a local cache on later calls
(`tools::R_user_dir("itapop", "cache")`). Interactive sessions ask before
downloading; scripts need `force_download = TRUE` (or `overwrite = TRUE`).
`download_itapop_data()` returns one year of data without aggregation.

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
pop <- get_itapop(2018, by_sex = FALSE, by_citizenship = FALSE, by_age = FALSE)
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
rates$per_1000 <- round(1000 * rates$deaths / rates$resident_population_jan_1, 1)
rates[, c("municipality_name", "deaths", "resident_population_jan_1", "per_1000")]
#>   municipality_name deaths resident_population_jan_1 per_1000
#> 1   Alagna Valsesia     13                       696     18.7
#> 2            Milano  13650                   1380995      9.9
#> 3    Torre de' Busi     21                      2125      9.9
```

Each old code always maps to the same 2026 municipality, even when a
municipality's code changed more than once. Torre de' Busi was 016215
(Bergamo), then 097080 (Lecco) from 1992 to January 2018, and then 016215
again. Sardinian municipalities changed codes when the provinces were
reorganized in 2006 and again in 2016; some went back to their old code and
others got a new one. The year only checks whether a code was still in use. A
code used after it was retired returns `NA`, which usually points to an error
in the input data. A code stays valid in the year of the change that retires
it, because ISTAT counts on 1 January of that year still use the old code.
Codes used before they existed are not checked. The full mapping table is
`municipality_crosswalk`, while `municipality_code`, `province_code` and
`region_code` list the 2026 codes and names.

## Sources

- 2002-2018: [intercensal reconstruction](https://demo.istat.it/app/?i=RIC) of
  the resident population on 1 January, by municipality, citizenship, sex and
  age.
- 2019-2026: [resident population](https://demo.istat.it/app/?i=POS) (POSAS)
  and [foreign resident population](https://demo.istat.it/app/?i=STR) (STRASA)
  on 1 January. Italian citizens are obtained as total minus foreign residents.
  The 2026 figures are provisional ISTAT estimates. They are not marked in the
  `estimated` column, which applies only to the split-off municipalities
  described below.
- Codes: [list of municipalities and administrative changes since 1991](https://www.istat.it/classificazione/codici-dei-comuni-delle-province-e-delle-regioni/).

## Method and limits

Each code in the sources is traced through the ISTAT record of administrative
changes to the municipality that contains it in 2026, and the populations are
summed. The build stops if a code cannot be traced or leads to more than one
municipality. It also checks that national totals by citizenship and sex match
the sources in every year.

The municipal series has two remaining limits and one set of estimated figures:

- Land transferred between two municipalities that both still exist stays where
  ISTAT counted it in each year. In almost all cases, that land had few or no
  residents.
- The 2002-2018 figures come from an ISTAT reconstruction that links the 2011
  census to the 2019 permanent census. A few small municipalities show large
  year-to-year changes in those figures.
- Baranzate (2004), Mappano (2017) and Misiliscemi (2021) were created from
  parts of other municipalities. ISTAT publishes no data for them before their
  first 1 January, in 2004, 2017 and 2022. Their population in earlier years
  is estimated: for each citizenship, sex and age group, the new municipality
  keeps the share of its parent municipality that it had in its first year.
  These estimated counts are subtracted from the parent municipalities, so
  totals for provinces, regions and Italy stay the same. Before the first year
  with data, every row for both the new and parent municipalities has
  `estimated = TRUE`, even for cells the estimate did not change. For Mappano,
  the estimate comes almost entirely from Caselle Torinese, Borgaro Torinese
  and Leinì, which lost residents in 2017. Settimo Torinese did not lose
  residents that year and keeps its ISTAT figures.

The scripts that build the data from the ISTAT files are in
[`data-raw/`](data-raw/README.md), together with the full list of code
conversions.

## License

Code: MIT. Data: ISTAT, [CC BY 4.0](https://www.istat.it/note-legali/).
