#' Resident population by sex, citizenship and age
#'
#' Configures a request for the resident population of Italian municipalities on
#' 1 January, covering 2002-2026, for use with [get_itapop()] and
#' [download_itapop()].
#'
#' Baranzate, Mappano and Misiliscemi were carved out of existing municipalities.
#' Prior to their first year in the ISTAT series (2004, 2017 and 2022), their
#' counts are estimated and subtracted from the parent municipalities, leaving
#' provincial, regional and national totals unchanged.
#'
#' @param by Character vector naming the breakdowns to retain, chosen from
#'   `"sex"`, `"citizenship"` (Italian or foreign) and `"age"` (single year of
#'   age). The default `NULL` aggregates to totals. Breakdown columns appear in
#'   the order supplied in `by`.
#' @param age_breaks Optional numeric vector of lower age bounds, such as
#'   `c(0, 15, 65)` or `seq(0, 100, 5)`. Values must begin at 0, increase
#'   strictly and stay within 0 to 100. When supplied, an ordered factor
#'   `age_group` (with labels like `"0-14"`, `"15-64"` and `"65+"`) replaces
#'   `age`. Requires `"age"` in `by`.
#'
#' @section Columns:
#' Alongside `year`, the geographic columns and any requested breakdowns,
#' [get_itapop()] returns:
#' \describe{
#'   \item{population_jan_1}{Resident population on 1 January (integer).}
#'   \item{average_population}{Arithmetic mean of residents on 1 January of the
#'     given year and 1 January of the next year (numeric); `NA` in 2026.}
#'   \item{estimated}{Present at municipality level only; `TRUE` for the
#'     pre-split estimated rows described above, covering both the new
#'     municipalities and their municipalities of origin.}
#' }
#' Single years of age span 0 to 100, where 100 denotes 100 and over.
#'
#' @section License:
#' Based on ISTAT data, released under CC BY 4.0 and modified; see [itapop-package].
#' @source ISTAT intercensal reconstruction for 2002-2018
#'   (<https://demo.istat.it/app/?i=RIC>); resident population (POSAS,
#'   <https://demo.istat.it/app/?i=POS>) and foreign resident population (STRASA,
#'   <https://demo.istat.it/app/?i=STR>) from 2019 onward. Figures for 2026
#'   reflect the ISTAT release of 17 December 2026.
#' @return An S7 object describing the dataset request; no data are loaded.
#' @family datasets
#' @export
#'
#' @examples
#' istat_population()
#' istat_population(by = c("sex", "age"), age_breaks = c(0, 15, 65))
istat_population <- function(by = NULL, age_breaks = NULL) {
  by <- check_by(by, c("sex", "citizenship", "age"), "istat_population")
  population_class(by = by, age_breaks = check_age_breaks(age_breaks, by))
}

#' Demographic balance
#'
#' Configures a request for the annual demographic balance of Italian
#' municipalities, covering 2002-2025, for use with [get_itapop()] and
#' [download_itapop()]: live births, deaths, residential moves and the other
#' components linking 1 January population to 31 December population.
#'
#' Every row satisfies the accounting identity: `population_jan_1` plus births
#' and arrivals, minus deaths and departures, plus changes and adjustments
#' equals `population_dec_31`, with missing components treated as zero. Three
#' caveats apply:
#'
#' - Migration flows for 2002-2018 are not comparable with those for 2019-2025.
#'   Through 2018, ISTAT folded the census correction into migration flows; from
#'   2019 onward, it appears separately in `statistical_adjustment`. Births and
#'   deaths are unaffected.
#' - `internal_in` and `internal_out` measure moves across municipal boundaries.
#'   At provincial, regional and national levels they therefore include moves
#'   occurring inside the aggregated area, so only their net difference reflects
#'   exchange with outside areas. The same applies to pre-merger moves between
#'   municipalities that merged after 2018.
#' - Baranzate, Mappano and Misiliscemi have no flow figures before their first
#'   1 January with data (2004, 2017 and 2022). Unlike [istat_population()],
#'   their earlier counts are not estimated: values are `NA` and remain in the
#'   parent municipalities. The only exception is Misiliscemi in 2021, when ISTAT
#'   records its first 8,415 residents as a `territorial_change` from Trapani.
#'
#' @param by Character vector naming the breakdowns to retain, chosen from
#'   `"sex"` and `"citizenship"` (Italian or foreign). The default `NULL`
#'   aggregates to totals.
#'
#' @section Columns:
#' Alongside `year`, the geographic columns and any requested breakdowns,
#' [get_itapop()] returns these integer counts:
#' \describe{
#'   \item{population_jan_1}{Resident population on 1 January.}
#'   \item{births, deaths}{Live births and deaths of residents during the year.}
#'   \item{internal_in, internal_out}{Residential moves from and to other Italian
#'     municipalities.}
#'   \item{foreign_in, foreign_out}{Residential moves from and to other countries.}
#'   \item{citizenship_change}{Foreign residents who acquired Italian
#'     citizenship: positive for Italian citizens, negative for foreign residents
#'     and zero in total.}
#'   \item{territorial_change}{Residents gained or lost via boundary changes;
#'     `NA` before 2019.}
#'   \item{statistical_adjustment}{ISTAT correction towards the census count;
#'     `NA` before 2019.}
#'   \item{population_dec_31}{Resident population on 31 December.}
#' }
#' At municipality level only, `before_split` is `TRUE` for Baranzate, Mappano,
#' Misiliscemi and their municipalities of origin in years lacking separate
#' data.
#'
#' @section License:
#' Based on ISTAT data, released under CC BY 4.0 and modified; see [itapop-package].
#' @source ISTAT intercensal reconstruction of the demographic balance for
#'   2002-2018 (<https://demo.istat.it/app/?i=RBD>); demographic balance of the
#'   total and foreign populations from 2019 onward
#'   (<https://demo.istat.it/app/?i=P02>, <https://demo.istat.it/app/?i=P03>).
#' @return An S7 object describing the dataset request; no data are loaded.
#' @family datasets
#' @export
#'
#' @examples
#' istat_balance()
#' istat_balance(by = "citizenship")
istat_balance <- function(by = NULL) {
  balance_class(by = check_by(by, c("sex", "citizenship"), "istat_balance"))
}

#' Resident population by country of citizenship or birth
#'
#' Configures a request for 1 January residents of Italian municipalities by
#' country of citizenship or country of birth, covering 2002-2026, for use with
#' [get_itapop()] and [download_itapop()].
#'
#' The dataset covers all residents, including Italian citizens and residents
#' born in Italy. When `"country"` is included in `by`, countries with zero
#' residents in an area have no row; when `"country"` is omitted from `by`,
#' every area is returned, with zero where no residents belong to the selected
#' countries.
#'
#' Certain municipalities lack data; their `population_jan_1` is `NA`, and their
#' country columns are `NA` when `"country"` is in `by`:
#'
#' - Baranzate, Mappano and Misiliscemi before 2004, 2017 and 2022, whose
#'   residents remain counted in their municipalities of origin (`before_split`
#'   marks both).
#' - Lirio, Castegnero and Nanto in 2026, which are absent from the ISTAT source
#'   files; 2026 totals for their provinces, their regions and Italy exclude
#'   their 5,967 residents.
#'
#' Known ISTAT source discrepancies are retained as published: in 2019, 195
#' residents of Saluzzo appear in Bonvicino and 387 residents of Torre de'
#' Picenardi appear in Casale Cremasco-Vidolasco; in 2021 and 2022, counts by
#' sex in 17 municipalities differ by one to three persons from
#' [istat_population()].
#'
#' @param by Character vector naming the breakdowns to retain, chosen from
#'   `"country"` and `"sex"`. Defaults to `"country"`; `NULL` aggregates to
#'   totals.
#' @param type Classification criterion: `"citizenship"` (default) or `"birth"`.
#' @param countries Optional filter selecting countries by ISTAT numeric code or
#'   case-insensitive Italian name as listed in [countries].
#'
#' @section Columns:
#' Alongside `year`, the geographic columns and any requested breakdowns,
#' [get_itapop()] returns `population_jan_1` (residents on 1 January, integer)
#' and, at municipality level only, `before_split`. Countries are identified by
#' `country_code` and `country_name`.
#'
#' @section License:
#' Based on ISTAT data, released under CC BY 4.0 and modified; see [itapop-package].
#' @source ISTAT, resident population by citizenship or country of birth
#'   (<https://demo.istat.it/app/?i=RCS>).
#' @return An S7 object describing the dataset request; no data are loaded.
#' @family datasets
#' @export
#'
#' @examples
#' istat_origin()
#' istat_origin(by = c("country", "sex"), type = "birth", countries = c("Romania", "Marocco"))
istat_origin <- function(by = "country", type = c("citizenship", "birth"), countries = NULL) {
  by <- check_by(by, c("country", "sex"), "istat_origin")
  type <- match.arg(type)
  if (!is.null(countries)) {
    tab <- itapop_table("countries")
    countries <- match_values(countries, "countries", "country", tab$country_code, list(tab$country_name))
  }
  origin_class(by = by, type = type, countries = countries)
}

#' Resident population by marital status
#'
#' Configures a request for 1 January residents of Italian municipalities by
#' marital status, covering 2019-2026, for use with [get_itapop()] and
#' [download_itapop()].
#'
#' Civil unions are not reported separately. For confidentiality, ISTAT merges
#' civil unions into the other categories in municipalities with fewer than
#' 20,000 residents; `{itapop}` applies the same grouping to all municipalities
#' so categories stay consistent across areas and years.
#'
#' Misiliscemi has no separate data prior to 2022: its counts are `NA` and its
#' residents are included in Trapani.
#'
#' @param by Character vector naming the breakdowns to retain, chosen from
#'   `"marital_status"`, `"sex"` and `"age"` (single year of age). Defaults to
#'   `"marital_status"`; `NULL` aggregates to totals.
#' @inheritParams istat_population
#'
#' @section Columns:
#' Alongside `year`, the geographic columns and any requested breakdowns,
#' [get_itapop()] returns `population_jan_1` (residents on 1 January, integer)
#' and, at municipality level only, `before_split` (`TRUE` for Misiliscemi and
#' Trapani before 2022).
#'
#' `marital_status` is a factor with four levels: `"single"` (never married nor
#' in a civil union), `"married"` (married or in a civil union), `"divorced"`
#' (divorced or civil union dissolved) and `"widowed"` (widowed or civil-union
#' partner deceased).
#'
#' @section License:
#' Based on ISTAT data, released under CC BY 4.0 and modified; see [itapop-package].
#' @source ISTAT, resident population by age, sex and marital status (POSAS,
#'   <https://demo.istat.it/app/?i=POS>).
#' @return An S7 object describing the dataset request; no data are loaded.
#' @family datasets
#' @export
#'
#' @examples
#' istat_marital_status()
#' istat_marital_status(by = c("marital_status", "sex", "age"), age_breaks = c(0, 18, 65))
istat_marital_status <- function(by = "marital_status", age_breaks = NULL) {
  by <- check_by(by, c("marital_status", "sex", "age"), "istat_marital_status")
  marital_class(by = by, age_breaks = check_age_breaks(age_breaks, by))
}

#' Households and institutional households
#'
#' Configures a request for household and institutional-household counts of
#' Italian municipalities on 31 December, covering 2019-2025, for use with
#' [get_itapop()] and [download_itapop()].
#'
#' Institutional households (convivenze) are groups living together for reasons
#' such as care, religion, military service or detention. Misiliscemi has no
#' separate data before 31 December 2021: its counts are `NA` and its households
#' are included in Trapani.
#'
#' @section Columns:
#' Alongside `year` and the geographic columns, [get_itapop()] returns:
#' \describe{
#'   \item{households}{Number of households (integer).}
#'   \item{household_population}{Residents living in households (integer).}
#'   \item{average_household_size}{Residents in households divided by the number
#'     of households (numeric).}
#'   \item{institutional_households}{Number of institutional households (integer).}
#'   \item{institutional_population}{Residents living in institutional households
#'     (integer).}
#'   \item{before_split}{Present at municipality level only; `TRUE` for
#'     Misiliscemi and Trapani in 2019 and 2020.}
#' }
#'
#' @section License:
#' Based on ISTAT data, released under CC BY 4.0 and modified; see [itapop-package].
#' @source ISTAT, demographic balance and resident population
#'   (<https://demo.istat.it/app/?i=P02>).
#' @return An S7 object describing the dataset request; no data are loaded.
#' @family datasets
#' @export
#'
#' @examples
#' istat_households()
istat_households <- function() {
  households_class(by = character())
}
