#' Italian municipalities (comuni): codes, names and classifications
#'
#' Official ISTAT codes, names and territorial classifications of the Italian
#' municipalities in force on 1 January 2026. Every dataset in `{itapop}` is
#' harmonized to this municipal configuration.
#'
#' Names are those of ISTAT SITUAS on 1 January 2026, including the ones adopted in
#' 2025 (Murisengo Monferrato and Tripi - Abakainon, previously Murisengo and Tripi).
#'
#' Territorial attributes are sourced from ISTAT SITUAS as of 1 January 2026:
#' report 73 ("Comuni - Caratteristiche del territorio") supplies
#' `altitude_zone`, `altitude`, `coastal`, `island` and `degurba`; report 74
#' ("Comuni - Dimensione") supplies `area_km2`; report 75 ("Comuni - Aree di
#' policy") supplies `inner_area`. These fields reflect the 2026 municipalities
#' and remain fixed over time. [get_itapop()] does not append them
#' automatically, but merging by `municipality_code` attaches them to any
#' municipal result.
#'
#' Seven municipalities resulted from mergers after the reference date for
#' degree of urbanisation (2021) or inner areas (2020): Moransengo-Tonengo,
#' Bardello con Malgesso e Bregano, Uggiate con Ronago, Campospinoso Albaredo,
#' Sovizzo, Setteville and Santa Caterina d'Este. Their ISTAT-published classes
#' are retained as is and match those of the constituent municipality with the
#' largest population; only town hall altitude reflects the new town hall.
#'
#' From 1 January 2026, SITUAS assigns Sardinian municipalities the codes of the
#' new Sardinian provinces, whereas the 2026 ISTAT population files and
#' `municipalities` retain the earlier codes. The two registers are linked via
#' cadastral code, and [harmonize_codes()] converts the new codes.
#'
#' Factor levels of `altitude_zone`, `degurba` and `inner_area` retain the
#' official Italian labels used by ISTAT and the SNAI map so they align with
#' official ISTAT tables.
#'
#' @format A data frame with 7,896 rows and 13 variables:
#' \describe{
#'   \item{municipality_code}{ISTAT municipality code (integer).}
#'   \item{istat_code}{Official 6-character zero-padded ISTAT municipality code,
#'     such as \code{"015146"} (character).}
#'   \item{municipality_name}{Municipality name in Italian (character).}
#'   \item{municipality_name_full}{Municipality name in Italian paired with its
#'     official second-language name where applicable (character).}
#'   \item{province_code}{ISTAT supramunicipal unit code, matching [provinces]
#'     (integer).}
#'   \item{region_code}{ISTAT region code, matching [regions] (integer).}
#'   \item{altitude_zone}{ISTAT altitude zone (zona altimetrica) using official
#'     ISTAT labels (factor): \code{"Montagna interna"} (inland mountain),
#'     \code{"Montagna litoranea"} (coastal mountain), \code{"Collina interna"}
#'     (inland hill), \code{"Collina litoranea"} (coastal hill) or
#'     \code{"Pianura"} (plain). Defined under ISTAT 1958 criteria: mountain
#'     covers relief above 600-700 metres, hill covers lower relief, and plain
#'     covers flat or hilly terrain not exceeding 300 metres. Mountain and hill
#'     are split into coastal zones (bordering or close to the sea) and inland
#'     zones to reflect the moderating climatic effect of the sea.}
#'   \item{altitude}{Town hall elevation in metres above sea level (integer).}
#'   \item{area_km2}{Surface area in square kilometres as published for 2026
#'     (numeric).}
#'   \item{coastal}{\code{TRUE} for municipalities whose territory borders the
#'     sea (logical).}
#'   \item{island}{\code{TRUE} for municipalities located entirely on small
#'     islands, such as Lampedusa e Linosa, Capri or Monte Isola on Lake Iseo;
#'     Sicily and Sardinia do not count as small islands (logical).}
#'   \item{degurba}{Degree of urbanisation 2021 (Eurostat DEGURBA) using the
#'     short official ISTAT labels (factor), computed from the 2021 census
#'     population on a 1 square kilometre grid: \code{"Città"} (cities; full
#'     label "Città o Zone densamente popolate"), at least 50% of residents live
#'     in high-density clusters; \code{"Piccole città e sobborghi"} (towns and
#'     suburbs; "Piccole città e sobborghi o Zone a densità intermedia di
#'     popolazione"), under 50% in high-density clusters but at least 50% in
#'     urban clusters; \code{"Zone rurali"} (rural areas; "Zone rurali o Zone
#'     scarsamente popolate"), more than 50% in rural grid cells.}
#'   \item{inner_area}{Inner areas classification 2020 of the National Strategy
#'     for Inner Areas (SNAI), using the official 2020 map labels without the
#'     class letter (factor). \code{"Polo"} (A, hub) denotes a municipality
#'     simultaneously hosting a hospital with at least a first-level emergency
#'     department (DEA), at least one liceo and one technical or vocational
#'     upper secondary school, and a railway station of at least Silver
#'     category; \code{"Polo intercomunale"} (B, inter-municipal hub) denotes a
#'     cluster of neighbouring municipalities providing those services jointly.
#'     All remaining municipalities are grouped by road travel time to the
#'     nearest hub: \code{"Cintura"} (C, belt) up to 27.7 minutes (median);
#'     \code{"Intermedio"} (D, intermediate) up to 40.9 minutes (third
#'     quartile); \code{"Periferico"} (E, peripheral) up to 66.9 minutes (95th
#'     percentile); \code{"Ultraperiferico"} (F, ultra-peripheral) above 66.9
#'     minutes. Intermedio, Periferico and Ultraperiferico together constitute
#'     the inner areas.}
#' }
#' @section License:
#' Based on ISTAT data, released under CC BY 4.0 and modified; see [itapop-package].
#' @source \url{https://www.istat.it/classificazione/codici-dei-comuni-delle-province-e-delle-regioni/},
#'   \url{https://situas.istat.it/web/#/territorio},
#'   \url{https://www.istat.it/classificazione/principali-statistiche-geografiche-sui-comuni/},
#'   \url{https://esploradati.istat.it/SDMXWS/rest/codelist/IT1/CL_ZONA_ALTIM},
#'   \url{https://www.istat.it/storage/rapporti-tematici/territorio2020/appendice.pdf},
#'   \url{https://www.istat.it/wp-content/uploads/2025/10/Nota-informativa-FUA-20-10-2025.pdf},
#'   \url{https://politichecoesione.governo.it/it/politica-di-coesione/strategie-tematiche-e-territoriali/strategie-territoriali/strategia-nazionale-aree-interne-snai/le-aree-interne-2021-2027/mappa-aree-interne-2020/}
"municipalities"

#' Italian provinces: codes, names and abbreviations
#'
#' Official ISTAT codes, names and two-letter abbreviations of Italian provinces
#' and metropolitan cities.
#'
#' @format A data frame with 107 rows and 4 variables:
#' \describe{
#'   \item{province_code}{ISTAT supramunicipal unit code (integer).}
#'   \item{province_name}{Official name of the province or metropolitan city (character).}
#'   \item{province_abbreviation}{Standard two-letter province abbreviation (character).}
#'   \item{region_code}{ISTAT region code, matching [regions] (integer).}
#' }
#' @section License:
#' Based on ISTAT data, released under CC BY 4.0 and modified; see [itapop-package].
#' @source \url{https://www.istat.it/classificazione/codici-dei-comuni-delle-province-e-delle-regioni/}
"provinces"

#' Italian regions: codes, names and macro-regions
#'
#' Official ISTAT codes, names and macro-regional groupings of the 20 Italian
#' regions.
#'
#' @format A data frame with 20 rows and 3 variables:
#' \describe{
#'   \item{region_code}{ISTAT region code (integer).}
#'   \item{region_name}{Official region name, including bilingual names where official (character).}
#'   \item{macro_region}{Geographic macro-region: 'North-West', 'North-East', 'Center', 'South' or 'Islands' (character).}
#' }
#' @section License:
#' Based on ISTAT data, released under CC BY 4.0 and modified; see [itapop-package].
#' @source \url{https://www.istat.it/classificazione/codici-dei-comuni-delle-province-e-delle-regioni/}
"regions"

#' Crosswalk from historical municipality codes to 2026 boundaries
#'
#' Maps every ISTAT municipality code active since 1991 to the municipality
#' containing it on 1 January 2026. Derived from the ISTAT register of
#' administrative changes, it covers mergers, incorporations and province
#' transfers, and serves as the lookup table behind [harmonize_codes()].
#'
#' Each code appears once and resolves to a single 2026 municipality, even after
#' multiple code changes (such as Torre de' Busi, or Sardinian municipalities in
#' 2006 and 2016). `to_year` holds the final year in which the code is valid
#' (either its retirement year or 2026 for active codes); `from_year` is fixed
#' at 1991 (the start of the ISTAT register), so years prior to a code's
#' introduction are not checked. Municipalities created from part of another one, such
#' as Fiumicino in 1992, are not linked to their municipality of origin: see
#' [harmonize_codes()] for the list.
#'
#' The table also includes the 377 codes of the new Sardinian provinces (112 to
#' 119) adopted by ISTAT SITUAS on 1 January 2026 (such as 112050 for Sassari),
#' while the 2026 population files retain the previous codes (090064). Matched
#' via cadastral code, each new code resolves to the same 2026 municipality as
#' its predecessor.
#'
#' @format A data frame with 9,379 rows and 5 variables:
#' \describe{
#'   \item{code}{Historical ISTAT municipality code (integer).}
#'   \item{istat_code}{Historical ISTAT municipality code as a 6-character zero-padded string (character).}
#'   \item{from_year, to_year}{First and last year in which the code can be converted (integer).}
#'   \item{municipality_code}{Corresponding 2026 municipality code, matching [municipalities] (integer).}
#' }
#' @section License:
#' Based on ISTAT data, released under CC BY 4.0 and modified; see [itapop-package].
#' @source \url{https://www.istat.it/classificazione/codici-dei-comuni-delle-province-e-delle-regioni/}
"municipality_crosswalk"

#' Countries of citizenship and birth
#'
#' Reference table of countries used by [istat_origin()], listing ISTAT codes
#' and Italian names. Includes 100 (Italia), 995 (Altri Paesi, other countries)
#' and 999 (Apolide, stateless).
#'
#' @format A data frame with 199 rows and 4 variables:
#' \describe{
#'   \item{country_code}{ISTAT country code (integer).}
#'   \item{country_name}{Country name in Italian (character).}
#'   \item{continent}{Continent name in Italian, or \code{NA} for codes without one (character).}
#'   \item{country_area}{ISTAT country grouping, such as \code{"Unione Europea"} (character).}
#' }
#' @section License:
#' Based on ISTAT data, released under CC BY 4.0 and modified; see [itapop-package].
#' @source \url{https://demo.istat.it/app/?i=RCS}
"countries"

#' Parties in the elections
#'
#' Reference table of the parties used by [eligendo_elections()]. A party is
#' an entry chosen by `{itapop}` to follow the same political subject over time:
#' it can be a party, a list presented by several parties without a leader, or a
#' civic or local list. The Italian Socialist Party and the list "Zaia Presidente"
#' are both entries.
#'
#' The code \code{"FI"} is used for both the Forza Italia that merged into Il Popolo della
#' Libertà (\code{"PDL"}) in 2009 and the one founded again from it in 2013: each of the two codes
#' is therefore among the \code{predecessors} of the other. Local and candidate lists have
#' the same code in different years only when they are known to be the same list.
#'
#' @format A data frame with 706 rows and 4 variables:
#' \describe{
#'   \item{party}{Code of the party, such as \code{"PD"} (character).}
#'   \item{party_name}{Name in Italian (character).}
#'   \item{predecessors}{Codes of the parties that merged into it or changed name,
#'     separated by semicolons, or \code{NA} (character).}
#'   \item{split_from}{Code of the party it split from, or \code{NA} (character).}
#' }
#' @section License:
#' Compiled by `{itapop}` and released under CC BY 4.0; see [itapop-package].
#' @seealso [election_lists] for the lists of each party.
"parties"

#' Lists in the elections and their parties
#'
#' The party assigned by `{itapop}` to every list in the elections of
#' [eligendo_elections()].
#'
#' A row is identified by \code{election}, \code{year}, \code{area} and \code{list} together. The same
#' list name can be in several areas, sometimes with a different party, so a join by year
#' and list only would duplicate votes. The data of [get_itapop()] have no \code{area}, but the
#' other columns of the table are the same in all the areas where an election has the same
#' party and list. Votes loaded with \code{by = c("party", "list")} can therefore be joined by
#' year, party and list, after dropping \code{area} and the repeated rows:
#'
#' \preformatted{
#' lists <- subset(election_lists, election == "senato", select = -c(election, area))
#' votes <- get_itapop(eligendo_elections("senato", by = c("party", "list")), years = 2022)
#' merge(votes, unique(lists), by = c("year", "party", "list"))
#' }
#'
#' To group the lists in a different way, a column with the new groups can be added to
#' \code{lists} before the join.
#'
#' @format A data frame with 2,415 rows and 7 variables:
#' \describe{
#'   \item{election}{\code{"camera"}, \code{"senato"}, \code{"europee"} or \code{"regionali"} (factor).}
#'   \item{year}{Year of the election (integer).}
#'   \item{area}{Part of Italy where the list had this name, in Italian: a region, a
#'     province for Trento and Bolzano, or a larger area in the other elections (character).}
#'   \item{list}{Name of the list in the source (character).}
#'   \item{party}{Code of the party, matching [parties] (character).}
#'   \item{type}{\code{"party"} for the list of one party, \code{"led"} for a list of several
#'     parties led by the one in \code{party}, \code{"joint"} for a list of several parties
#'     without a leader, \code{"local"} for civic, local and candidate lists (character).}
#'   \item{components}{Codes of the parties known to be in the list, usually including the one
#'     that leads it, separated by semicolons, or \code{NA} (character). Those that never had a list
#'     of their own are not in [parties]. \code{NA} in a joint list means that its parties are
#'     not recorded.}
#' }
#' @section License:
#' Based on data of the Ministry of the Interior and of the regions, released under open
#' licenses and modified; see [itapop-package].
#' @source Ministry of the Interior, Eligendo (<https://elezionistorico.interno.gov.it>), and
#'   the regional sources listed in [eligendo_elections()].
"election_lists"
