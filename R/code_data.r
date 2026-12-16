#' Italian municipality (comuni) codes and names
#'
#' Official ISTAT codes and names of the Italian municipalities existing on
#' 1 January 2026, with ISTAT territorial classifications. All yearly population
#' tables in `{itapop}` are harmonized to this municipal configuration.
#'
#' The classifications come from the ISTAT SITUAS system, read on 1 January
#' 2026: report 73 "Comuni - Caratteristiche del territorio" for
#' `altitude_zone`, `altitude`, `coastal`, `island` and `degurba`; report 74
#' "Comuni - Dimensione" for `area_km2`; and report 75 "Comuni - Aree di
#' policy" for `inner_area`. They describe the 2026 municipalities only and do
#' not change over time; [get_itapop()] does not attach them, but they can be
#' merged with its output by `municipality_code`.
#'
#' Seven municipalities were formed by mergers after the reference date for
#' degree of urbanisation (2021) or inner areas (2020): Moransengo-Tonengo,
#' Bardello con Malgesso e Bregano, Uggiate con Ronago, Campospinoso Albaredo,
#' Sovizzo, Setteville and Santa Caterina d'Este. Their classes are used as
#' published by ISTAT and equal those of the constituent municipality with the
#' largest population; only the altitude follows the new town hall.
#'
#' From 1 January 2026, SITUAS assigns Sardinian municipalities the codes of the
#' new Sardinian provinces, while the 2026 ISTAT population files and
#' `municipality_code` keep the previous codes. The two lists are matched by
#' cadastral code.
#'
#' @format A data frame with 7,896 rows and 13 variables:
#' \describe{
#'   \item{municipality_code}{ISTAT municipality code (integer).}
#'   \item{istat_code}{Official 6-character ISTAT municipality code, such as \code{"015146"} (character).}
#'   \item{municipality_name}{Municipality name in Italian (character).}
#'   \item{municipality_name_full}{Municipality name in Italian together with the official second-language name where applicable (character).}
#'   \item{province_code}{ISTAT supramunicipal unit code, matching \code{province_code} (integer).}
#'   \item{region_code}{ISTAT region code, matching \code{region_code} (integer).}
#'   \item{altitude_zone}{ISTAT altitude zone: \code{"inner mountain"}, \code{"coastal mountain"},
#'     \code{"inner hill"}, \code{"coastal hill"} or \code{"plain"} (factor).}
#'   \item{altitude}{Altitude of the town hall in metres above sea level (integer).}
#'   \item{area_km2}{Area in square kilometres, as published for 2026 (numeric).}
#'   \item{coastal}{\code{TRUE} for coastal municipalities, whose territory borders the sea (logical).}
#'   \item{island}{\code{TRUE} for municipalities lying entirely on small islands, such as
#'     Lampedusa e Linosa, Capri or Monte Isola on Lake Iseo; Sicily and Sardinia do not count
#'     as small islands (logical).}
#'   \item{degurba}{Degree of urbanisation 2021 (Eurostat DEGURBA): \code{"cities"},
#'     \code{"towns and suburbs"} or \code{"rural areas"} (factor).}
#'   \item{inner_area}{Inner areas classification 2020 of the National Strategy for Inner Areas
#'     (SNAI), based on travel time to the nearest service hub: \code{"pole"} (A),
#'     \code{"inter-municipal pole"} (B), \code{"belt"} (C), \code{"intermediate"} (D),
#'     \code{"peripheral"} (E) or \code{"ultra-peripheral"} (F) (factor).}
#' }
#' @source \url{https://www.istat.it/classificazione/codici-dei-comuni-delle-province-e-delle-regioni/},
#'   \url{https://situas.istat.it/web/#/territorio},
#'   \url{https://www.istat.it/classificazione/principali-statistiche-geografiche-sui-comuni/}
"municipality_code"

#' Italian province codes and names
#'
#' Official ISTAT codes, names, and abbreviations of Italian provinces and
#' metropolitan cities.
#'
#' @format A data frame with 107 rows and 4 variables:
#' \describe{
#'   \item{province_code}{ISTAT supramunicipal unit code (integer).}
#'   \item{province_name}{Official name of the province or metropolitan city (character).}
#'   \item{province_abbreviation}{Standard two-letter province abbreviation (character).}
#'   \item{region_code}{ISTAT region code, matching \code{region_code} (integer).}
#' }
#' @source \url{https://www.istat.it/classificazione/codici-dei-comuni-delle-province-e-delle-regioni/}
"province_code"

#' Italian region codes and names
#'
#' Official ISTAT codes, names, and macro-regional groupings of Italian
#' regions.
#'
#' @format A data frame with 20 rows and 3 variables:
#' \describe{
#'   \item{region_code}{ISTAT region code (integer).}
#'   \item{region_name}{Official region name, including bilingual names where official (character).}
#'   \item{macro_region}{Geographic macro-region: 'North-West', 'North-East', 'Center', 'South', or 'Islands' (character).}
#' }
#' @source \url{https://www.istat.it/classificazione/codici-dei-comuni-delle-province-e-delle-regioni/}
"region_code"

#' Crosswalk from historical municipality codes to 2026 municipalities
#'
#' Maps every ISTAT municipality code used since 1991 to the municipality that
#' contains it on 1 January 2026. Built from the ISTAT register of administrative
#' changes, the table covers mergers, incorporations and moves to another
#' province. [harmonize_codes()] uses this table to convert codes.
#'
#' The table has one row per code, and each code maps to a single 2026
#' municipality, even when it changed more than once (for example, Torre de' Busi
#' or Sardinian municipalities in 2006 and 2016). `to_year` is the last year in
#' which the code can be used: the year of the change that retired it, or 2026
#' for codes still in use. `from_year` is always 1991, the first year of the
#' ISTAT register, so years before a code existed are not checked.
#'
#' @format A data frame with 9,002 rows and 5 variables:
#' \describe{
#'   \item{code}{Historical ISTAT municipality code (integer).}
#'   \item{istat_code}{Historical ISTAT municipality code as a 6-character string (character).}
#'   \item{from_year, to_year}{First and last year in which the code can be converted (integer).}
#'   \item{municipality_code}{Municipality code in the 2026 configuration, matching [municipality_code] (integer).}
#' }
#' @source \url{https://www.istat.it/classificazione/codici-dei-comuni-delle-province-e-delle-regioni/}
"municipality_crosswalk"
