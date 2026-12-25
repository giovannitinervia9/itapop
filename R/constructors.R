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
#' The other datasets are not estimated: before the split they count these residents
#' in the parent municipalities. Rates that divide their figures by the population
#' returned here are therefore wrong for the parents: Bollate in 2002-2003, Borgaro
#' Torinese, Caselle Torinese, Leini and Settimo Torinese in 2002-2016, and Trapani in
#' 2002-2021. For Trapani in 2020, births per 1,000 residents would be 8.4 instead of
#' 7.3. For these municipalities and years, the denominator can be the mean of
#' `population_jan_1` and `population_dec_31` from [istat_balance()]. Above municipality
#' level no column marks the estimates, but [get_itapop()] gives a message when a filter on
#' `municipality` separates the municipalities of a split, so that the result depends on
#' the estimates. The figures of Leini are marked as estimated, but are equal to the
#' published ones, so Leini alone gives no message.
#'
#' The figures of the municipalities around Mappano on 1 January 2017 are kept as
#' published, but they are inconsistent with the following years. The residents of
#' Mappano were taken only from Borgaro Torinese, Caselle Torinese and Leini; during
#' 2017 Settimo Torinese then lost 1,233 residents through unusually high internal
#' moves, while the other three gained 319 to 443 each. This looks like a correction
#' made one year late, so in 2017 Settimo Torinese is probably too high and the other
#' three too low. The estimates for 2002-2016 are based on the residents lost by each
#' municipality between 2016 and 2018.
#'
#' All years refer to the municipalities of 2026, but territory transferred between
#' two municipalities that both still exist stays where ISTAT counted it in each
#' year. The transfers with visible effects are Partinico to Balestrate (2008, about 300
#' residents), Arese to Bollate (2017, about 700), Villandro to Chiusa (2017-2018,
#' about 300) and Agrigento to Favara (2020, 949).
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
#' Municipal rates in the years marked by `before_split` must not use the population
#' of [istat_population()], which leaves out the estimated residents of the new
#' municipality. The mean of `population_jan_1` and `population_dec_31` of this
#' dataset refers to the same territory as the flows.
#'
#' `territorial_change` is available only from 2019, when its only values other than
#' zero are those of Misiliscemi and the 949 residents moved from Agrigento to Favara in
#' 2020. Earlier transfers of territory are counted in `internal_in` and
#' `internal_out`, such as those from Arese to Bollate in 2017 and from Villandro to
#' Chiusa in 2017-2018. The internal moves of 2017 are also unusual in Mappano and its
#' municipalities of origin, as described in [istat_population()].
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
#' - Castegnero and Nanto in 2026, which are absent from the ISTAT source files. The
#'   2026 totals for the province of Vicenza, Veneto and Italy leave out their 5,845
#'   residents (`incomplete` marks the two municipalities and these totals).
#'
#' Lirio is absent from the 2026 source files too, but it is the only missing
#' municipality of the province of Pavia: its 122 residents are calculated as the
#' published total of the province minus the other municipalities.
#'
#' Known ISTAT source discrepancies are retained as published. In 2019, 195 residents of
#' Saluzzo appear in Bonvicino, which has 294 residents here and 99 in
#' [istat_population()], and 387 residents of Torre de' Picenardi appear in Casale
#' Cremasco-Vidolasco (2,240 instead of 1,853). The figures of these four municipalities
#' are present but unreliable, and `incomplete` is `TRUE` for them too. It is also `TRUE`
#' for the 2019 totals of the provinces of Cuneo and Cremona, Piemonte, Lombardia and
#' Italy, although these are correct, because each exchange is within one province.
#'
#' Smaller discrepancies are not marked. In 2021, the counts of women and men in 13
#' municipalities differ by one to three persons from [istat_population()], with the same
#' total. In 2022, the totals of four municipalities differ by one person.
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
#' [get_itapop()] returns:
#' \describe{
#'   \item{population_jan_1}{Residents on 1 January (integer).}
#'   \item{incomplete}{`TRUE` for every row of an area that includes a municipality missing
#'     from the source (Castegnero and Nanto in 2026) or with unreliable figures (Bonvicino,
#'     Saluzzo, Casale Cremasco-Vidolasco and Torre de' Picenardi in 2019), at any
#'     `geo_level` and with any breakdown or choice of `countries`. It does not mark the
#'     municipalities without data before a split.}
#' }
#' At municipality level only, `before_split` is `TRUE` for Baranzate, Mappano,
#' Misiliscemi and their municipalities of origin in years lacking separate data.
#' Countries are identified by `country_code` and `country_name`.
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
  origin_class(by = by, type = type, countries = check_countries(countries))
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

#' Residents by educational attainment
#'
#' Configures a request for residents of Italian municipalities aged 9 and over by
#' educational attainment on 31 December, covering 2018-2025, for use with
#' [get_itapop()] and [download_itapop()].
#'
#' Figures come from the ISTAT permanent census. Since 31 December of one year and 1
#' January of the next one are the same moment, the total for a year equals the
#' residents aged 9 and over returned by [istat_population()] for the following year.
#'
#' Misiliscemi has no separate data before 31 December 2021: its counts are `NA` and
#' its residents are included in Trapani.
#'
#' @param by Character vector naming the breakdowns to retain, chosen from
#'   `"education"`, `"sex"` and `"age"`. Defaults to `"education"`; `NULL` aggregates
#'   to totals. ISTAT publishes this dataset by age group only, so `"age"` returns the
#'   column `age_group`, with the groups 9-24, 25-49, 50-64 and 65+.
#'
#' @section Columns:
#' Alongside `year`, the geographic columns and any requested breakdowns,
#' [get_itapop()] returns `population_dec_31` (residents on 31 December, integer)
#' and, at municipality level only, `before_split` (`TRUE` for Misiliscemi and
#' Trapani before 2021).
#'
#' `education` is a factor with the highest qualification obtained:
#' \describe{
#'   \item{none}{No qualification, including people who cannot read or write.}
#'   \item{primary}{Primary school certificate.}
#'   \item{lower_secondary}{Lower secondary school diploma.}
#'   \item{upper_secondary}{Upper secondary school diploma or vocational
#'     qualification, including certificates of higher technical specialisation (IFTS).}
#'   \item{bachelor}{Bachelor's degree, first level academic diploma, higher technical
#'     diploma (ITS) or university diploma of the previous system.}
#'   \item{master_or_phd}{Master's degree, degree of the previous system, second level
#'     academic diploma or doctorate.}
#' }
#'
#' @section License:
#' Based on ISTAT data, released under CC BY 4.0 and modified; see [itapop-package].
#' @source ISTAT, permanent census of population and housing, table
#'   DF_DCSS_ISTR_LAV_PEN_2_TV_1 of IstatData (<https://esploradati.istat.it>).
#' @return An S7 object describing the dataset request; no data are loaded.
#' @family datasets
#' @export
#'
#' @examples
#' istat_education()
#' istat_education(by = c("education", "sex", "age"))
istat_education <- function(by = "education") {
  education_class(by = check_by(by, c("education", "sex", "age"), "istat_education"))
}

#' Residents by activity status
#'
#' Configures a request for residents of Italian municipalities aged 15 and over by
#' activity status on 31 December, covering 2018, 2019 and 2021-2025, for use with
#' [get_itapop()] and [download_itapop()].
#'
#' Figures come from the ISTAT permanent census, which published no activity status
#' for 2020. From 2021, the statuses other than `"employed"` are statistical estimates
#' with decimals, kept as published up to three decimals. The total of all statuses is a
#' whole number, except in Longobardi in 2025, where the source adds up to 2,845.154
#' and `by = NULL` returns the rounded value. Figures for small municipalities need
#' caution.
#'
#' The series has a break between 2019 and 2021. Unemployed residents of Italy go
#' from 3,574,354 to 2,396,496 (-33%), while the other statuses change by about 10% or less,
#' in the same years in which the source moves from whole numbers to estimates with
#' decimals. The ISTAT notes on the census consulted for `{itapop}` do not explain the
#' change, so differences between 2018-2019 and later years should not be read as
#' changes in the labour market.
#'
#' The labour force is the sum of employed and unemployed residents. The
#' unemployment rate is the number of unemployed residents divided by the labour
#' force, and the employment rate is the number of employed residents divided by all
#' residents of the same age.
#'
#' Misiliscemi has no separate data before 31 December 2021: its counts are `NA` and
#' its residents are included in Trapani.
#'
#' @param by Character vector naming the breakdowns to retain, chosen from
#'   `"activity_status"`, `"sex"` and `"age"`. Defaults to `"activity_status"`; `NULL`
#'   aggregates to totals. ISTAT publishes this dataset by age group only, so `"age"`
#'   returns the column `age_group`, with the groups 15-24, 25-49, 50-64 and 65+.
#'
#' @section Columns:
#' Alongside `year`, the geographic columns and any requested breakdowns,
#' [get_itapop()] returns `population_dec_31` (residents on 31 December; numeric when
#' `by` includes `"activity_status"`, integer otherwise) and, at municipality level only,
#' `before_split` (`TRUE` for Misiliscemi and Trapani before 2021).
#'
#' `activity_status` is a factor with six levels: `"employed"`, `"unemployed"`
#' (looking for a job), `"retired"` (receiving a pension or income from capital),
#' `"student"`, `"homemaker"` and `"other"`.
#'
#' @section License:
#' Based on ISTAT data, released under CC BY 4.0 and modified; see [itapop-package].
#' @source ISTAT, permanent census of population and housing, table
#'   DF_DCSS_ISTR_LAV_PEN_2_TV_3 of IstatData (<https://esploradati.istat.it>).
#' @return An S7 object describing the dataset request; no data are loaded.
#' @family datasets
#' @export
#'
#' @examples
#' istat_employment()
#' istat_employment(by = c("activity_status", "sex"))
istat_employment <- function(by = "activity_status") {
  employment_class(by = check_by(by, c("activity_status", "sex", "age"), "istat_employment"))
}

#' Residents by class of the municipal fragility index
#'
#' Configures a request for residents of Italian municipalities on 31 December by class
#' of the ISTAT composite index of municipal fragility (Indice composito di fragilità
#' comunale, IFC), for use with [get_itapop()] and [download_itapop()]. The default
#' series covers 2021-2023; the one with `base = 2018` covers 2018, 2019, 2021 and 2022.
#'
#' The index combines 12 indicators on the territory, the environment, the population
#' and the economy of each municipality, such as landslide hazard, land consumption,
#' access to essential services, educational attainment and employment. Two results are
#' returned: the class of each municipality, published by ISTAT, and the value of the
#' index, which ISTAT does not publish and `{itapop}` recomputes. Class 1 has the lowest fragility and class 10 the highest; ISTAT describes classes 9
#' and 10 as very high and maximum fragility.
#'
#' With `by = "fragility_class"`, [get_itapop()] returns how many residents live in
#' municipalities of each class. With `by = NULL`, it returns all residents and their
#' mean index. At municipality level, each row holds the class of the municipality, its
#' index and its residents, from which other summaries, such as the median index of the
#' municipalities of a region, can be calculated.
#'
#' The limits of the classes are the deciles of the municipalities in the reference
#' year `base`, so the size of the classes changes in the other years. The two series
#' also differ in how one indicator is calculated and must not be compared with each
#' other, even in the years they share.
#'
#' A 2026 municipality formed by municipalities that had different classes has one row
#' for each class. In the 2018 series, the 2022 residents of Moransengo-Tonengo and of
#' Bardello con Malgesso e Bregano are shared out among the municipalities that formed
#' them in proportion to their population one year earlier.
#'
#' Misiliscemi has no class in 2021 in the default series, and in both 2021 and 2022 in
#' the 2018 series: its residents have a missing `fragility_class`. Before 2021, its
#' residents are included in Trapani and its own values are `NA`.
#'
#' @section Recomputed index:
#' `fragility_index` is an estimate by `{itapop}`, not an ISTAT figure. It applies the
#' method published by ISTAT, the adjusted Mazziotta-Pareto index with positive penalty,
#' to the 12 published indicators; 100 is about the value of Italy in the reference
#' year, and higher values mean more fragility. The national values of the indicators
#' are not included in the source tables, so they are estimated from the municipal ones,
#' or, for the two indicators on businesses published in 20 classes, chosen to reproduce
#' the published classes of the reference year. The years that set the range of each
#' indicator (2021, or 2018 and 2019 in the earlier series) were also chosen because they
#' reproduce the published classes.
#'
#' Classes derived from the recomputed index match the published ones for about 99% of
#' the municipalities in every year, and never differ by more than one class. The order
#' of the municipalities is more reliable than the level of the index, which may differ
#' from that of ISTAT by up to about one point. In particular, the ISTAT note places the
#' 2018 value of Italy in the third class, while 100 falls in the second class of the
#' recomputed index, which therefore seems slightly too high.
#'
#' For a province, a region or Italy, `fragility_index` is the mean of the municipal
#' values weighted by residents: the fragility of the municipality where the average
#' resident lives. It is not the index that would result from the indicators of the
#' whole area, because the method is not linear. For this reason the mean for Italy in the
#' reference year is not 100.
#'
#' @param by Character vector naming the breakdowns to retain: `"fragility_class"`
#'   (default), or `NULL` for all residents and their mean index.
#' @param base Reference year of the index: `2021` (default), with data for 2021-2023,
#'   or `2018`, with data for 2018, 2019, 2021 and 2022.
#'
#' @section Columns:
#' Alongside `year` and the geographic columns, [get_itapop()] returns:
#' \describe{
#'   \item{fragility_class}{Class of the municipalities, from 1 (lowest fragility) to 10
#'     (highest), as an integer. Classes without residents in an area have no row.}
#'   \item{population_dec_31}{Residents on 31 December (integer).}
#'   \item{fragility_index}{Index recomputed by `{itapop}`, averaged with residents as
#'     weights. Residents of Misiliscemi without a class are left out of the mean.}
#'   \item{before_split}{Present at municipality level only; `TRUE` for Misiliscemi and
#'     Trapani before 2021.}
#' }
#'
#' @section License:
#' Based on ISTAT data, released under CC BY 4.0 and modified; see [itapop-package].
#' @source ISTAT, composite index of municipal fragility, tables
#'   DF_COMP_FRA_IND_MUNICIPAL_01 and DF_COMP_FRA_IND_MUNICIPAL_B2018_01 of IstatData
#'   (<https://esploradati.istat.it>); method in the ISTAT note
#'   (<https://www.istat.it/wp-content/uploads/2024/07/IFC_Nota-metodologica.pdf>).
#' @return An S7 object describing the dataset request; no data are loaded.
#' @family datasets
#' @export
#'
#' @examples
#' istat_fragility()
#' istat_fragility(by = NULL)
#' istat_fragility(base = 2018)
istat_fragility <- function(by = "fragility_class", base = 2021) {
  by <- check_by(by, "fragility_class", "istat_fragility")
  fragility_class(by = by, base = check_base(base))
}

#' Taxpayers and income from tax returns
#'
#' Configures a request for the income tax returns (IRPEF) of the residents of Italian
#' municipalities, covering tax years 2002-2024, for use with [get_itapop()] and
#' [download_itapop()]. The source is the Italian Ministry of Economy and Finance
#' (MEF), not ISTAT.
#'
#' Amounts are in current euros, not adjusted for inflation. The averages published by
#' the MEF divide each amount by the taxpayers who have that item, and are obtained with
#' the matching column: `total_income / total_income_taxpayers`, and likewise for
#' `taxable_income` and `net_tax`. An amount divided by `taxpayers` is instead an average
#' over all taxpayers, and is lower. For Italy in 2024, total income is 25,818 euros per
#' taxpayer who has one (25,820 in the MEF report, which rounds to ten euros) and 25,127
#' per taxpayer; net tax is 5,788 (5,790 in the report) and 4,608.
#'
#' To protect confidentiality, the source leaves blank the income classes and sources
#' with few taxpayers in a municipality. These values are `NA`, and sums over several
#' municipalities leave them out: `incomplete` is `TRUE` for every row affected, at
#' all geographic levels. Totals (`by = NULL`) are not affected. In 2024, the hidden
#' classes hold 0.3% of the taxpayers with a total income and 2.4% of total income, mostly
#' in the highest classes. From 2023 the source hides many more values, and the hidden
#' classes are returned together as the category `"undisclosed"`: see the section on the
#' highest income classes.
#'
#' Taxpayers without a total income are counted in `taxpayers` when `by` is `NULL` but
#' belong to no income class: they are 2.7% of all taxpayers in 2024. They are not
#' necessarily people without income: they include those whose only income is subject to
#' a substitute tax, such as the flat-rate scheme for the self-employed (regime
#' forfetario) or the flat tax on rents (cedolare secca), which is not part of total
#' income.
#'
#' Several features of the source limit comparisons:
#'
#' - `taxable_income` falls from 607 billion euros in 2002 to 427 in 2003 and rises
#'   from 525 in 2006 to 741 in 2007, because it follows the tax rules of each year. The
#'   taxpayers who have one fall from 39.2 million in 2002 to 28.2 in 2003, and rise from
#'   30.6 in 2006 to 40.4 in 2007.
#' - `total_income` and `total_income_taxpayers` are published only from 2023. For
#'   earlier years, the sum of the income classes is a close but incomplete substitute. In
#'   2006 and 2007 it also leaves out the losses of the class `"0 or less"`.
#' - The class `"0 or less"` is not published for 2006 and 2007: its values are `NA`, with
#'   `incomplete = TRUE`. The source gives its 2008 amounts without the minus sign, which
#'   is restored here. The class has between 145,000 and 213,000 taxpayers a year until
#'   2016, 358,603 in 2017 and fewer than 3,500 a year from 2018, so it is not comparable
#'   over time.
#' - Taxpayers with income from employment are 19.9 million in 2006, 18.7 in 2007 and
#'   21.1 in 2008. From 2008, income from employment and pensions includes benefits
#'   (prestazioni di sussidio), while the source does not explain the fall in 2007.
#' - From 2008, the taxpayers with income from self-employment, business and partnerships
#'   include those whose income from that source is zero.
#' - Taxpayers with income from self-employment rise from 720,350 in 2011 to 921,867 in
#'   2012, and fall from 722,473 in 2018 to 458,810 in 2019. Those with income from
#'   business with simplified accounting are 1.40 million in 2016, 1.15 in 2017, 1.39 in
#'   2018 and 1.13 in 2019.
#' - The number of taxpayers with income from buildings falls from 21.0 million in 2011
#'   to 3.7 million in 2012, is 14.2 million in 2013 and returns to 18.7 million in 2014.
#' - Income from self-employment is published in separate sections until 2005. The two
#'   published in all these years (E-IA and E-IB) are summed here, and a person with both
#'   is counted twice in `taxpayers`. A third one (E-II), published only for 2002 and
#'   2003, is left out: it has about 105,000 taxpayers and 0.8 billion euros a year.
#' - In 2009-2011 the source leaves blank also the income sources that no taxpayer in the
#'   municipality has. These zeros cannot be told apart from hidden values, so they are
#'   `NA` with `incomplete = TRUE`: a municipality may have 0 in 2008, `NA` for three years
#'   and 0 in 2012. Sums are not affected.
#' - Taxpayers without a valid municipality are excluded: 207,555 in 2008, about
#'   90,000 in 2009 and in 2010, and fewer than 6,000 in the other years.
#' - In 2013 Castello-Molina di Fiemme has about 2,500 taxpayers more than in the
#'   years before and after, and Predaia about 2,500 fewer. In 2017 about ten
#'   municipalities of the Val di Non, in the province of Trento, have from 12% to 32%
#'   fewer taxpayers than in 2016, and recover in 2018: for example Predaia has 6,442,
#'   5,455 and 6,368. L'Aquila has 53,228 taxpayers in 2007, 43,685 in 2008 and 50,055 in
#'   2009. The figures are kept as published.
#'
#' This list is not complete. Sudden changes in a single municipality are more frequent
#' until 2009, and should be checked before they are interpreted.
#'
#' The first tax returns of municipalities carved out of others cover only part of
#' their residents. Baranzate, Mappano and Misiliscemi therefore have data from 2006,
#' 2016 and 2021: their earlier values are `NA`, and their taxpayers are counted in the
#' municipalities of origin. This applies only to municipalities created from 2002 on.
#' Those created shortly before have the figures of the source, which are too low in the
#' first years, while those of the municipality of origin are too high: Fonte Nuova has
#' 7,450 taxpayers in 2002, 9,224 in 2003 and 15,097 in 2004, while Mentana falls from
#' 16,407 in 2003 to 12,234 in 2004. The same happens in Cavallino-Treporti (6,726 in
#' 2002 and 9,562 in 2004) and Padru (697 in 2002 and 1,252 in 2003).
#'
#' @section Highest income classes from 2023:
#' From 2023, the highest income classes are not comparable with earlier years, and are
#' much too low above the municipal level. Until 2022 the source hides only the classes
#' with very few taxpayers. From 2023, when one class of a municipality is hidden, at
#' least another one is hidden too, often `"120000+"`, whatever its size.
#'
#' The class `"120000+"` is hidden in 1,708 municipalities in 2022, 2,930 in 2023 and
#' 2,712 in 2024. Among the municipalities with at least 20,000 taxpayers, it is hidden
#' in none of 311 in 2022, in 168 of 318 in 2023 and in 178 of 322 in 2024, including
#' Trieste. As a result, its taxpayers in Italy seem to fall from 429,857 in 2022 to
#' 350,285 in 2023, and their income from 97.6 to 79.3 billion euros.
#'
#' `incomplete` does not show the change, because at national level it is `TRUE` for
#' `"120000+"` in every year.
#'
#' From 2023 the category `"undisclosed"` holds what belongs to no published class: its
#' `income` is `total_income` minus the sum of the classes, and its `taxpayers` are
#' `total_income_taxpayers` minus those in the classes. It has 133,743 taxpayers and 24.9
#' billion euros in 2023, and 138,881 and 25.6 in 2024. With this category:
#'
#' - The categories of an area add up to `total_income` and `total_income_taxpayers`, at
#'   all geographic levels.
#' - `incomplete` is always `FALSE` for `"undisclosed"`, which has no missing values. It
#'   is still `TRUE` for the classes that leave out hidden values: their sum with
#'   `"undisclosed"` is complete, but each of them is too low.
#' - A municipality without hidden classes has 0 taxpayers and 0 euros in it.
#' - It is a remainder, so it would also include any difference in definition between total
#'   income and the classes. In 2023 and 2024 there is none: it is exactly zero in every
#'   municipality without hidden classes, and never negative.
#' - It is the last level of the ordered factor, but not the highest class: a comparison
#'   such as `income_class >= "75000-120000"` also selects it.
#'
#' Years before 2023 have no rows for `"undisclosed"`, because `total_income` is not
#' published and the hidden values cannot be calculated.
#'
#' @param by Breakdown to retain: `"income_class"` or `"income_source"`. The default
#'   `NULL` returns totals. The two breakdowns are published separately and cannot be
#'   combined.
#'
#' @section Columns:
#' Alongside `year` (the tax year, in which the income was earned) and the geographic
#' columns, [get_itapop()] returns, when `by` is `NULL`:
#' \describe{
#'   \item{taxpayers}{Number of people who filed a tax return or whose employer or
#'     pension institution filed one for them (integer).}
#'   \item{total_income}{Total income; `NA` before 2023.}
#'   \item{total_income_taxpayers}{Number of taxpayers with a total income (integer); `NA`
#'     before 2023.}
#'   \item{taxable_income}{Income subject to tax, after deductions.}
#'   \item{taxable_income_taxpayers}{Number of taxpayers with a taxable income (integer).}
#'   \item{net_tax}{Income tax due after tax credits.}
#'   \item{net_tax_taxpayers}{Number of taxpayers with a net tax (integer).}
#' }
#' With a breakdown, it returns:
#' \describe{
#'   \item{income_class}{Ordered factor with the class of total income in euros:
#'     `"0 or less"`, `"0-10000"`, `"10000-15000"`, `"15000-26000"`, `"26000-55000"`,
#'     `"55000-75000"`, `"75000-120000"` and `"120000+"`. From 2023 a last category,
#'     `"undisclosed"`, holds the total income that belongs to no published class.}
#'   \item{income_source}{Factor with the source of income: `"employment"`,
#'     `"pension"`, `"self_employment"`, `"business_ordinary"` and
#'     `"business_simplified"` (sole proprietors with ordinary or simplified
#'     accounting), `"partnership"` and `"buildings"`. A taxpayer may have several
#'     sources, so `taxpayers` must not be summed over them.}
#'   \item{taxpayers}{Number of taxpayers in the class or with that source (integer).}
#'   \item{income}{Their total income, for classes, or their income from that source.}
#'   \item{incomplete}{`TRUE` when values that the source hides for confidentiality, or
#'     does not publish, are missing from the row. Always `FALSE` for `"undisclosed"`.}
#' }
#' At municipality level only, `before_split` is `TRUE` for Baranzate, Mappano,
#' Misiliscemi and their municipalities of origin in years lacking separate data.
#'
#' @section License:
#' Based on data of the Italian Ministry of Economy and Finance, released under CC BY
#' 3.0 IT and modified; see [itapop-package].
#' @source MEF - Dipartimento delle Finanze, income tax returns by municipality
#'   (<https://www1.finanze.gov.it/finanze/analisi_stat/public/index.php?opendata=yes>).
#' @return An S7 object describing the dataset request; no data are loaded.
#' @family datasets
#' @export
#'
#' @examples
#' mef_income()
#' mef_income(by = "income_class")
mef_income <- function(by = NULL) {
  by <- check_by(by, c("income_class", "income_source"), "mef_income")
  if (length(by) > 1) {
    stop("`by` in mef_income() accepts only one of \"income_class\" and \"income_source\".", call. = FALSE)
  }
  income_class(by = by)
}

#' Votes and turnout in elections
#'
#' Configures a request for the results of the elections held in Italian
#' municipalities, for use with [get_itapop()] and [download_itapop()]. The main source
#' is Eligendo, the archive of the Italian Ministry of the Interior, not ISTAT.
#'
#' The years available depend on the election:
#'
#' - `"camera"` and `"senato"`: 2006, 2008, 2013, 2018 and 2022;
#' - `"europee"`: 2004, 2009, 2014, 2019 and 2024;
#' - `"regionali"`: every year from 1995 to 2025 in which at least one of the regions
#'   covered voted.
#'
#' Votes cast abroad are not included. In the general elections of 2018 and 2022, a ballot can be
#' valid for the candidate of a single-member district and for no list. As in the official
#' results, these votes are shared out among the lists that support the candidate, in proportion
#' to the votes of the lists in the whole district (law 165/2017), and are included in `votes`,
#' `list_votes` and `valid_votes`. They are 3.8% of the valid votes for the Chamber in 2018 and
#' 3.6% in 2022. In a municipality, the votes of a list are therefore slightly higher than those
#' published for it. The sources have no share by municipality: that of each list
#' is an estimate, exact for candidates supported by one list only.
#'
#' Totals are sums of the files by municipality and can differ slightly from the final
#' official results. For the general elections, electors, voters and valid votes are within
#' 0.1% of them. The votes of the lists in 2018 are the official ones, except for differences of
#' fewer than 150 votes in four lists for the Chamber.
#'
#' In 2022 the votes of the single lists of a coalition differ between official sources, even before
#' the votes for a candidate only are shared out, while the totals of the coalitions almost agree.
#' Eligendo shows as national totals the figures of the central electoral offices, which the
#' elections committee of the Chamber (Giunta delle elezioni) later corrected. The data by
#' municipality are a third version, and were not changed to match either. For the Chamber, they
#' differ from Eligendo and from the corrected figures by +0.2% and -0.2% for Partito Democratico,
#' +0.1% and -0.3% for Fratelli d'Italia, -0.2% and +0.3% for Lega, less than 0.1% for Forza Italia
#' and Movimento 5 Stelle, -0.3% and +0.4% for Alleanza Verdi e Sinistra, -0.3% and +0.2% for
#' +Europa, +0.3% and +3.6% for Noi Moderati, -2.6% and +3.2% for Impegno Civico. For the Senate,
#' for which no corrected figures were found, they differ from Eligendo by up to 0.2% for these
#' lists, except for Noi Moderati (-2.2%) and Impegno Civico (-4.9%).
#'
#' For the European election of 2004, the files have 141,500 more electors (0.3%) and 61,821
#' more votes (0.2%); for that of 2024, 21,699 fewer electors and 19,290 fewer voters (less
#' than 0.1%).
#'
#' @section Lists and parties:
#' Votes are cast for lists, and the source has no votes for the single parties of a list
#' presented together. Two breakdowns are available:
#'
#' - `"list"` is the name on the ballot, as written in the source. The same party may have
#'   different names in different years and regions.
#' - `"party"` is a code assigned by `{itapop}` that stays the same over time. A list led by
#'   one party is counted under that party, a list of several parties without a leader has
#'   a code of its own, and so do civic, local and candidate lists.
#'
#' [election_lists] shows the party assigned to every list and the parties in it, and
#' [parties] the name of each party and the parties it comes from. With `by = c("party", "list")`,
#' the lists can be grouped in a different way. The assignments are choices of `{itapop}`,
#' not official data; those of the smallest lists are based mostly on their name.
#'
#' In regional elections, lists named after a candidate or a region can take many votes
#' from the parties that support them: "Zaia Presidente" had 44.6% of the votes in
#' Veneto in 2020. The votes of those parties are then not comparable with other elections.
#' The breakdown `"candidate"` helps to group the lists that supported the same candidate.
#'
#' @section Electors living abroad:
#' In European and regional elections, `electors` includes the citizens living abroad who are
#' registered in the municipality, while in general elections they vote in a separate
#' constituency and are left out. Turnout is therefore lower than in general elections,
#' especially in municipalities with many emigrants, where electors can be almost twice the
#' adult residents.
#'
#' @section Regional elections:
#' Regions vote in different years, so a year has only the municipalities of the regions
#' that voted, and national sums cover only those regions. In Trentino-Alto Adige, the
#' elections are those of the provincial councils of Trento and Bolzano.
#'
#' These elections are not available: Sardegna and Valle d'Aosta; Sicilia in 1996, 2006
#' and 2022; Molise in 2018 and 2023; Marche in 2020 and 2025; Friuli-Venezia Giulia
#' before 2013; Trento before 2008 and in 2018 and 2023; Bolzano before 2008.
#'
#' Ten municipalities voted in a region other than the one they belong to in 2026, such as those of
#' Valmarecchia, in Marche until 2009 and now in Emilia-Romagna. Their votes are counted
#' in the 2026 region, which can therefore show lists of another region. For this reason
#' Sappada is the only municipality of Friuli-Venezia Giulia with data in 1995-2015,
#' except in 2013.
#'
#' @section Known problems of the source:
#' - **Contradictory counts** are set to `NA`, and `incomplete` is `TRUE`. Valid votes are missing
#'   when they are more than the voters or fewer than the votes of the lists (33 municipalities
#'   in regional elections, mostly in 1995 and 2000). Blank ballots are missing when, added to
#'   the valid votes, they exceed the voters (Lograto and Monticelli Brusati in the 2004
#'   European election, and three municipalities in the 2000 regional elections). Voters are missing
#'   when they are fewer than the votes (Minerbe in the 2024 European election). Votes are
#'   missing when the source has none, although people voted (Sizzano in 2000), or has
#'   voters under 5% of the electors (Savignano Irpino in 2005 and Bocchigliero in 2010).
#' - **More voters than electors** are kept as published in ten cases, which are not
#'   necessarily errors: some polling stations, such as those of hospitals, accept people
#'   registered elsewhere. Turnout is then over 100%, as in Montescano in five elections.
#' - **Exchanged rows** were corrected when the other elections prove the error: Borgorose and Borgo
#'   Velino, and Piario and Piazza Brembana, in the 2000 regional elections; the valid votes of
#'   Albissola Marina and Albisola Superiore in 1995; Roccabascerana and Rocca San Felice in the
#'   2006 Senate election; the electors of eight municipalities of Reggio nell'Emilia, from
#'   Canossa to Cavriago, in the 2004 European election.
#' - **Votes that look exchanged between lists** are kept as published in 22 municipalities, where
#'   the Chamber and the Senate have very different results in the same year: Opi in 2006;
#'   Torrita Tiberina in 2008; Moricone and Sambuci in 2013; Duronia, Erula, Lacedonia, Monte
#'   Vidon Corrado, Montemagno Monferrato, Piobesi d'Alba, Rota d'Imagna, Vasto and Villanova Tulo
#'   in 2018; Alpette, Bucciano, Cosoleto, Dosso del Liro, Feletto, Petruro Irpino, Sessa
#'   Cilento, Sogliano al Rubicone and Tiana in 2022.
#' - **Valid votes of regional elections** leave out the votes for candidates who have no list in a
#'   province, because the files have one row for each list: 1,001 votes are missing in
#'   Lombardia in 2023 and 2,438 in Emilia-Romagna in 2020, about 0.03% and 0.1%.
#' - **Missing counts**: blank ballots in Sicilia (2008, 2012 and 2017), Friuli-Venezia Giulia
#'   (2013) and Trento (2013); valid votes in Trento (2008), so those of Trentino-Alto
#'   Adige are fewer than the votes of the lists; voters in Sicilia (2008). Campofelice di
#'   Roccella, Santa Elisabetta and Santa Caterina Villarmosa have no data in Sicilia in 2008
#'   and 2012.
#' - **Missing counts of men**: electors in the Senate elections of 2006, 2008 and 2013; electors and
#'   voters in the regional elections of 1995 and 2025, of Toscana and Puglia in 2005 and 2010, and
#'   of Sicilia; in Bolzano, electors in every election and voters in 2008 and 2013.
#' - **Postal votes of Bolzano** since 2013 belong to no municipality and are excluded, from the
#'   totals of the province and the region too. They are 2.5% of the votes in 2013, 3.5% in 2018
#'   and 4.4% in 2023, and are not spread evenly: in 2023 they are 14% of the votes of the Greens
#'   and 5% of those of the Südtiroler Volkspartei.
#' - Candidates are missing for Bolzano and for Friuli-Venezia Giulia in 2023, and are
#'   numeric codes for Trento.
#'
#' @param election Type of election: `"camera"` (Chamber of Deputies, default), `"senato"`,
#'   `"europee"` or `"regionali"`.
#' @param by Character vector naming the breakdowns to retain, chosen from `"party"`
#'   (default), `"list"` and, for regional elections, `"candidate"` (candidate for president
#'   supported by the list). `NULL` returns electors, voters and ballots instead of votes.
#'
#' @section Columns:
#' Alongside `year` and the geographic columns, [get_itapop()] returns, with a breakdown:
#' \describe{
#'   \item{party}{Code of the party, such as `"PD"`; `party_name` has its name.}
#'   \item{list}{Name of the list in the source.}
#'   \item{candidate}{Candidate for president supported by the list.}
#'   \item{votes}{Votes of the lists (integer). In the general elections of 2018 and 2022 they
#'     include a share of the votes for a candidate and no list. Lists without votes in an area may have no row.}
#'   \item{vote_share}{Percentage of the votes of all lists in the area, or `NA` without votes.}
#' }
#' When `by` is `NULL`, it returns:
#' \describe{
#'   \item{electors, electors_male}{People entitled to vote, and men among them (integer).}
#'   \item{voters, voters_male}{People who voted, and men among them (integer).}
#'   \item{turnout}{Voters as a percentage of electors, over the municipalities with both.}
#'   \item{blank_ballots}{Blank ballots (integer).}
#'   \item{valid_votes}{Valid votes (integer). In regional elections they include the votes for
#'     a candidate and no list, and can be slightly underestimated (see the known problems).}
#'   \item{list_votes}{Votes of the lists (integer), the sum of `votes`. They are equal to
#'     `valid_votes`, when these are not missing, except in regional elections.}
#'   \item{incomplete}{`TRUE` when electors, voters, blank ballots, valid votes or votes of the
#'     lists are missing in the municipality, or in one of those summed. Missing counts of men
#'     are not marked.}
#' }
#' At municipality level only, `before_split` is `TRUE` for municipalities split off from
#' others after the election, whose values are `NA`, and for their municipalities of origin,
#' where their voters are counted.
#'
#' @section License:
#' Based on data of the Italian Ministry of the Interior and of the regions and provinces
#' listed in [itapop-package], released under open licenses and modified.
#' @source Ministry of the Interior, Eligendo (<https://elezionistorico.interno.gov.it>);
#'   Regione Friuli-Venezia Giulia (<https://www.dati.friuliveneziagiulia.it>), Regione
#'   Siciliana (<https://dati.regione.sicilia.it>), Provincia autonoma di Trento
#'   (<https://dati.trentino.it>) and Provincia autonoma di Bolzano
#'   (<https://data.civis.bz.it>) for their own elections.
#' @return An S7 object describing the dataset request; no data are loaded.
#' @family datasets
#' @export
#'
#' @examples
#' eligendo_elections()
#' eligendo_elections("europee", by = NULL)
#' eligendo_elections("regionali", by = c("candidate", "list"))
eligendo_elections <- function(election = "camera", by = "party") {
  check_choice(election, names(election_years), "election")
  by <- check_by(by, c("party", "list", if (election == "regionali") "candidate"), "eligendo_elections")
  election_class(by = by, election = election)
}
