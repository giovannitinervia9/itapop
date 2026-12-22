#' Resident population by sex, citizenship and age
#'
#' Selects the resident population of Italian municipalities on 1 January, from
#' 2002 to 2026, for [get_itapop()] and [download_itapop()].
#'
#' Baranzate, Mappano and Misiliscemi were split off from other municipalities.
#' Before their first year with data (2004, 2017 and 2022), their population is
#' estimated and subtracted from the municipalities they came from. Provincial,
#' regional and national totals are unaffected.
#'
#' @param by Character vector with the breakdowns to keep, among `"sex"`,
#'   `"citizenship"` (Italian or foreign) and `"age"` (single year). The default
#'   `NULL` returns totals. Columns follow the order given in `by`.
#' @param age_breaks Optional lower bounds of age groups, such as `c(0, 15, 65)`
#'   or `seq(0, 100, 5)`. They must start at 0, be strictly increasing and lie
#'   between 0 and 100. The result then has an ordered factor `age_group`, with
#'   labels such as `"0-14"`, `"15-64"` and `"65+"`, instead of `age`. Requires
#'   `"age"` in `by`.
#'
#' @section Columns:
#' Besides `year`, the areas and the breakdowns, [get_itapop()] returns:
#' \describe{
#'   \item{population_jan_1}{Residents on 1 January (integer).}
#'   \item{average_population}{Mean of the residents on 1 January of the year and
#'     of the following year (numeric), `NA` in 2026.}
#'   \item{estimated}{At municipality level only, `TRUE` for the estimated rows
#'     described above, including those of the municipalities of origin.}
#' }
#' Ages run from 0 to 100, with 100 standing for 100 and over.
#'
#' @source ISTAT intercensal reconstruction for 2002-2018
#'   (<https://demo.istat.it/app/?i=RIC>); resident population (POSAS,
#'   <https://demo.istat.it/app/?i=POS>) and foreign resident population (STRASA,
#'   <https://demo.istat.it/app/?i=STR>) from 2019. The 2026 figures are those
#'   released on 17 December 2026.
#' @return An S7 object describing the request. No data are loaded.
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
#' Selects the yearly demographic balance of Italian municipalities, from 2002 to
#' 2025, for [get_itapop()] and [download_itapop()]: births, deaths, moves and the
#' other items that turn the population on 1 January into that on 31 December.
#'
#' In every row, `population_jan_1` plus births and arrivals, minus deaths and
#' departures, plus the changes and the adjustment equals `population_dec_31`,
#' counting missing items as zero. When using the data:
#'
#' - Migration flows of 2002-2018 and of 2019-2025 are not comparable. Up to 2018,
#'   ISTAT adds the correction towards the censuses to the migration flows; from
#'   2019 it is the separate item `statistical_adjustment`. Births and deaths are
#'   not affected.
#' - `internal_in` and `internal_out` count moves between municipalities. For
#'   provinces, regions and Italy they include the moves within the same area, so
#'   only their difference measures the exchange with other areas. The same holds
#'   for moves between municipalities that merged after 2018.
#' - Baranzate, Mappano and Misiliscemi have no flows before their first 1 January
#'   with data (2004, 2017 and 2022). Their values are `NA` and remain in the
#'   municipalities they came from: unlike the population of [istat_population()],
#'   they are not estimated.
#'
#' @param by Character vector with the breakdowns to keep, among `"sex"` and
#'   `"citizenship"` (Italian or foreign). The default `NULL` returns totals.
#'
#' @section Columns:
#' Besides `year`, the areas and the breakdowns, [get_itapop()] returns these
#' counts (integer):
#' \describe{
#'   \item{population_jan_1}{Residents on 1 January.}
#'   \item{births, deaths}{Live births and deaths of residents during the year.}
#'   \item{internal_in, internal_out}{Moves from and to other Italian municipalities.}
#'   \item{foreign_in, foreign_out}{Moves from and to other countries.}
#'   \item{citizenship_change}{Foreign residents who became Italian: positive for
#'     Italian citizens, negative for foreign residents and zero in total.}
#'   \item{territorial_change}{Residents gained or lost through boundary changes,
#'     `NA` before 2019.}
#'   \item{statistical_adjustment}{ISTAT correction towards the census count, `NA`
#'     before 2019.}
#'   \item{population_dec_31}{Residents on 31 December.}
#' }
#' At municipality level, `before_split` is `TRUE` for Baranzate, Mappano,
#' Misiliscemi and the municipalities they came from in the years without separate
#' data.
#'
#' @source ISTAT intercensal reconstruction of the balance for 2002-2018
#'   (<https://demo.istat.it/app/?i=RBD>); balance of the total and foreign
#'   population from 2019 (<https://demo.istat.it/app/?i=P02>,
#'   <https://demo.istat.it/app/?i=P03>).
#' @return An S7 object describing the request. No data are loaded.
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
#' Selects the residents of Italian municipalities on 1 January by country of
#' citizenship or of birth, from 2002 to 2026, for [get_itapop()] and
#' [download_itapop()].
#'
#' All residents are included, also those with Italian citizenship or born in
#' Italy. A country that is absent from an area has no row; when `"country"` is not
#' in `by`, every area is returned, with zero where nobody comes from the selected
#' countries.
#'
#' Some municipalities have no data. Their population is `NA`, and so is the
#' country when `"country"` is in `by`:
#'
#' - Baranzate, Mappano and Misiliscemi before 2004, 2017 and 2022. Their residents
#'   are counted in the municipalities they came from, and `before_split` marks both.
#' - Lirio, Castegnero and Nanto in 2026, which are missing from the ISTAT files.
#'   The 2026 totals of their provinces, of their regions and of Italy do not
#'   include them (5,967 residents).
#'
#' In 2019, ISTAT counts 195 residents of Saluzzo in Bonvicino and 387 residents of
#' Torre de' Picenardi in Casale Cremasco-Vidolasco. In 2021 and 2022, the residents
#' by sex of 17 municipalities differ by one to three persons from
#' [istat_population()]. The figures are kept as published.
#'
#' @param by Character vector with the breakdowns to keep, among `"country"` and
#'   `"sex"`. The default is `"country"`; `NULL` returns totals.
#' @param type `"citizenship"` (default) or `"birth"`.
#' @param countries Optional countries to keep, as ISTAT codes (numeric) or Italian
#'   names (character, ignoring case) listed in [countries].
#'
#' @section Columns:
#' Besides `year`, the areas and the breakdowns, [get_itapop()] returns
#' `population_jan_1`, the residents on 1 January (integer), and `before_split` at
#' municipality level. The country is given by `country_code` and `country_name`.
#'
#' @source ISTAT, resident population by citizenship or country of birth
#'   (<https://demo.istat.it/app/?i=RCS>).
#' @return An S7 object describing the request. No data are loaded.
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
#' Selects the residents of Italian municipalities on 1 January by marital status,
#' from 2019 to 2026, for [get_itapop()] and [download_itapop()].
#'
#' Civil unions are not a separate class. To protect confidentiality, ISTAT adds
#' them to the other classes in municipalities with fewer than 20,000 residents;
#' `{itapop}` does the same everywhere, so that all areas and years are comparable.
#'
#' Misiliscemi has no data before 2022: its values are `NA` and its residents are
#' counted in Trapani.
#'
#' @param by Character vector with the breakdowns to keep, among
#'   `"marital_status"`, `"sex"` and `"age"` (single year). The default is
#'   `"marital_status"`; `NULL` returns totals.
#' @inheritParams istat_population
#'
#' @section Columns:
#' Besides `year`, the areas and the breakdowns, [get_itapop()] returns
#' `population_jan_1`, the residents on 1 January (integer), and `before_split` at
#' municipality level, `TRUE` for Misiliscemi and Trapani before 2022.
#'
#' `marital_status` is a factor with levels `"single"` (never married nor in a civil
#' union), `"married"` (or in a civil union), `"divorced"` (or civil union
#' dissolved) and `"widowed"` (or partner in a civil union deceased).
#'
#' @source ISTAT, resident population by age, sex and marital status (POSAS,
#'   <https://demo.istat.it/app/?i=POS>).
#' @return An S7 object describing the request. No data are loaded.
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
#' Selects the households of Italian municipalities on 31 December, from 2019 to
#' 2025, for [get_itapop()] and [download_itapop()].
#'
#' Institutional households (convivenze) are groups living together for reasons such
#' as care, religion, military service or detention. Misiliscemi has no data before
#' 31 December 2021: its values are `NA` and its households are counted in Trapani.
#'
#' @section Columns:
#' Besides `year` and the areas, [get_itapop()] returns:
#' \describe{
#'   \item{households}{Number of households (integer).}
#'   \item{household_population}{Residents living in households (integer).}
#'   \item{average_household_size}{Residents in households divided by households (numeric).}
#'   \item{institutional_households}{Number of institutional households (integer).}
#'   \item{institutional_population}{Residents living in institutional households (integer).}
#'   \item{before_split}{At municipality level only, `TRUE` for Misiliscemi and
#'     Trapani in 2019 and 2020.}
#' }
#'
#' @source ISTAT, demographic balance and resident population
#'   (<https://demo.istat.it/app/?i=P02>).
#' @return An S7 object describing the request. No data are loaded.
#' @family datasets
#' @export
#'
#' @examples
#' istat_households()
istat_households <- function() {
  households_class(by = character())
}
