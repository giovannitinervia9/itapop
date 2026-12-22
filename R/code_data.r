#' Italian municipality (comuni) codes and names
#'
#' Official ISTAT codes and names of the Italian municipalities existing on
#' 1 January 2026, with ISTAT territorial classifications. All data in
#' `{itapop}` are harmonized to this municipal configuration.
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
#' `municipalities` keep the previous codes. The two lists are matched by
#' cadastral code, and [harmonize_codes()] converts the new codes.
#'
#' The labels of `altitude_zone`, `degurba` and `inner_area` are the official
#' Italian labels used by ISTAT and by the SNAI map, so they match ISTAT tables.
#'
#' @format A data frame with 7,896 rows and 13 variables:
#' \describe{
#'   \item{municipality_code}{ISTAT municipality code (integer).}
#'   \item{istat_code}{Official 6-character ISTAT municipality code, such as \code{"015146"} (character).}
#'   \item{municipality_name}{Municipality name in Italian (character).}
#'   \item{municipality_name_full}{Municipality name in Italian together with the official second-language name where applicable (character).}
#'   \item{province_code}{ISTAT supramunicipal unit code, matching [provinces] (integer).}
#'   \item{region_code}{ISTAT region code, matching [regions] (integer).}
#'   \item{altitude_zone}{ISTAT altitude zone (zona altimetrica), with the official ISTAT labels
#'     (factor): \code{"Montagna interna"} (inland mountain), \code{"Montagna litoranea"}
#'     (coastal mountain), \code{"Collina interna"} (inland hill), \code{"Collina litoranea"}
#'     (coastal hill) or \code{"Pianura"} (plain). The zones follow ISTAT criteria of 1958:
#'     mountain covers relief above 600-700 metres, hill covers lower relief, and plain
#'     covers flat or hilly land not above 300 metres. To account for the moderating effect
#'     of the sea on climate, mountain and hill are split into coastal zones, bordering or
#'     close to the sea, and inland zones.}
#'   \item{altitude}{Altitude of the town hall in metres above sea level (integer).}
#'   \item{area_km2}{Area in square kilometres, as published for 2026 (numeric).}
#'   \item{coastal}{\code{TRUE} for coastal municipalities, whose territory borders the sea (logical).}
#'   \item{island}{\code{TRUE} for municipalities lying entirely on small islands, such as
#'     Lampedusa e Linosa, Capri or Monte Isola on Lake Iseo; Sicily and Sardinia do not count
#'     as small islands (logical).}
#'   \item{degurba}{Degree of urbanisation 2021 (Eurostat DEGURBA), with the short official ISTAT
#'     labels (factor). It is based on the 2021 census population on a grid of 1 square kilometre cells:
#'     \code{"Città"} (cities; full label "Città o Zone densamente popolate"), at least
#'     50% of the population lives in high-density clusters; \code{"Piccole città e sobborghi"}
#'     (towns and suburbs; "Piccole città e sobborghi o Zone a densità intermedia di
#'     popolazione"), less than 50% in high-density clusters but at least 50% in urban clusters;
#'     \code{"Zone rurali"} (rural areas; "Zone rurali o Zone scarsamente popolate"), more than
#'     50% in rural grid cells.}
#'   \item{inner_area}{Inner areas classification 2020 of the National Strategy for Inner Areas
#'     (SNAI), with the official labels of the 2020 map without the class letter (factor).
#'     \code{"Polo"} (A, hub) is a municipality offering at the same time a hospital with an
#'     emergency department (DEA) of at least first level, at least one liceo and one
#'     technical or vocational upper secondary school, and a railway station of at least
#'     Silver category; \code{"Polo intercomunale"}
#'     (B, inter-municipal hub) is a group of neighbouring municipalities offering these
#'     services together. The other municipalities are classified by road travel time to
#'     the nearest hub: \code{"Cintura"} (C, belt) up to 27.7 minutes, the median;
#'     \code{"Intermedio"} (D, intermediate) up to 40.9 minutes, the third quartile;
#'     \code{"Periferico"} (E, peripheral) up to 66.9 minutes, the 95th percentile;
#'     \code{"Ultraperiferico"} (F, ultra-peripheral) beyond that. Intermedio, Periferico
#'     and Ultraperiferico municipalities form the inner areas.}
#' }
#' @source \url{https://www.istat.it/classificazione/codici-dei-comuni-delle-province-e-delle-regioni/},
#'   \url{https://situas.istat.it/web/#/territorio},
#'   \url{https://www.istat.it/classificazione/principali-statistiche-geografiche-sui-comuni/},
#'   \url{https://esploradati.istat.it/SDMXWS/rest/codelist/IT1/CL_ZONA_ALTIM},
#'   \url{https://www.istat.it/storage/rapporti-tematici/territorio2020/appendice.pdf},
#'   \url{https://www.istat.it/wp-content/uploads/2025/10/Nota-informativa-FUA-20-10-2025.pdf},
#'   \url{https://politichecoesione.governo.it/it/politica-di-coesione/strategie-tematiche-e-territoriali/strategie-territoriali/strategia-nazionale-aree-interne-snai/le-aree-interne-2021-2027/mappa-aree-interne-2020/}
"municipalities"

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
#'   \item{region_code}{ISTAT region code, matching [regions] (integer).}
#' }
#' @source \url{https://www.istat.it/classificazione/codici-dei-comuni-delle-province-e-delle-regioni/}
"provinces"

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
"regions"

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
#' The table also includes the 377 codes of the new Sardinian provinces (112 to
#' 119), which ISTAT SITUAS uses from 1 January 2026 (for example 112050 for
#' Sassari), while the 2026 population files still use the previous codes (090064).
#' Each new code maps to the same municipality as its previous code. The two codes
#' are matched by cadastral code.
#'
#' @format A data frame with 9,379 rows and 5 variables:
#' \describe{
#'   \item{code}{Historical ISTAT municipality code (integer).}
#'   \item{istat_code}{Historical ISTAT municipality code as a 6-character string (character).}
#'   \item{from_year, to_year}{First and last year in which the code can be converted (integer).}
#'   \item{municipality_code}{Municipality code in the 2026 configuration, matching [municipalities] (integer).}
#' }
#' @source \url{https://www.istat.it/classificazione/codici-dei-comuni-delle-province-e-delle-regioni/}
"municipality_crosswalk"

#' Countries of citizenship and birth
#'
#' Countries used by [istat_origin()], with ISTAT codes and Italian names. The table
#' includes 100 (Italia), 995 (Altri Paesi, other countries) and 999 (Apolide,
#' stateless).
#'
#' @format A data frame with 199 rows and 4 variables:
#' \describe{
#'   \item{country_code}{ISTAT country code (integer).}
#'   \item{country_name}{Country name in Italian (character).}
#'   \item{continent}{Continent in Italian, \code{NA} for the codes without one (character).}
#'   \item{country_area}{ISTAT group of countries, such as \code{"Unione Europea"} (character).}
#' }
#' @source \url{https://demo.istat.it/app/?i=RCS}
"countries"
