#' itapop: demographic, income and election data of Italian municipalities
#'
#' `{itapop}` provides ISTAT data on the population of Italian municipalities and MEF
#' data on their income tax returns, together with the results of elections, all
#' harmonized to the municipalities of 1 January 2026. [get_itapop()] returns the
#' data, and `vignette("itapop")` explains the main functions.
#'
#' @section Data license and attribution:
#' Except for income and elections, the data come from ISTAT (<https://www.istat.it>) and are released under the
#' Creative Commons Attribution 4.0 license
#' (CC BY 4.0, <https://creativecommons.org/licenses/by/4.0/>), as stated in the
#' ISTAT legal notes (<https://www.istat.it/note-legali/>). The MIT license of the
#' package applies only to its code.
#'
#' The original data were modified: they were harmonized to the municipalities of
#' 1 January 2026, aggregated and, where stated, estimated. The complete list of
#' sources and changes is in `system.file("COPYRIGHTS", package = "itapop")`.
#'
#' The income data returned by [mef_income()] come from the Italian Ministry of Economy
#' and Finance, Department of Finance, under the Creative Commons Attribution 3.0 Italy
#' license (CC BY 3.0 IT, <https://creativecommons.org/licenses/by/3.0/it/>). They were
#' modified in the same way and must be credited to "MEF - Dipartimento delle Finanze".
#'
#' The election data returned by [eligendo_elections()] come from the Italian Ministry of the
#' Interior, Regione Siciliana and the autonomous provinces of Trento and Bolzano (CC BY 4.0, or
#' public domain for Bolzano in 2018 and 2023), and from Regione Friuli-Venezia Giulia under the
#' Italian Open Data License 2.0 (<https://www.dati.gov.it/iodl/2.0/>). They were modified in the
#' same way, and `{itapop}` assigned a party to each list. They must be credited to
#' "Ministero dell'Interno, Eligendo" or to the region or province.
#'
#' Works that use the data must credit the source, link to the license and state that the
#' data were modified. For example: "Source: ISTAT data (CC BY 4.0), harmonized with
#' the R package itapop".
#'
#' `{itapop}` is an independent project. ISTAT, the MEF and the other sources have not reviewed or endorsed the
#' package or the changes made to the data.
#'
#' @keywords internal
"_PACKAGE"
