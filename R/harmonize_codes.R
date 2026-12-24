#' Map historical municipality codes to 2026 municipalities
#'
#' Appends the 1 January 2026 ISTAT municipality code corresponding to each
#' historical code in a data frame, enabling external municipal tables (such as
#' election returns, registries or surveys) to be aggregated by harmonized code
#' and joined to `{itapop}` series.
#'
#' Conversions trace ISTAT administrative changes since 1991 that alter a
#' municipality code: mergers, incorporations and province transfers. Every
#' historical code maps to a single 2026 municipality, even after multiple code
#' changes (for example, Torre de' Busi in 1992 and 2018, or Sardinian
#' municipalities in 2006 and 2016). `year` checks only whether a code was still
#' active: codes remain valid through the year of the change that retires them
#' (matching 1 January ISTAT counts for that year) and return `NA` in later
#' years. Codes used before a municipality existed are not checked, but
#' years before 1991 or after 2026 also return `NA`. Partial
#' territory transfers between municipalities that both continue to exist cannot
#' be represented and are ignored.
#'
#' Municipalities created from part of another one are not reported either: before
#' the split, the code of the municipality of origin maps to that municipality alone,
#' although its figures include the residents of the new one. Since 1991 this concerns
#' Monserrato (from Cagliari, 1991), Fiumicino (Roma, 1992), Statte (Taranto, 1993),
#' Padru (Buddusò, 1996), Cavallino-Treporti (Venezia, 1999), Fonte Nuova (Guidonia
#' Montecelio and Mentana, 2001), Baranzate (Bollate, 2004), Mappano (Borgaro Torinese,
#' Caselle Torinese, Leini and Settimo Torinese, 2017) and Misiliscemi (Trapani, 2021).
#' For example, figures of Roma for 1991 include Fiumicino.
#'
#' Codes of the new Sardinian provinces (112 to 119), introduced by ISTAT SITUAS
#' on 1 January 2026 (such as 112050 for Sassari), are also recognised and
#' mapped to the corresponding codes of the 2026 population files (090064 for
#' Sassari).
#'
#' @param data A data frame containing municipal records.
#' @param code Name of the column holding ISTAT municipality codes as numbers
#'   (`15146`), strings with or without leading zeros (`"015146"`) or factors.
#'   Non-whole numbers become `NA`.
#' @param year Name of a column in `data` containing each row's reference year
#'   (numbers, strings or factors), or a single year applied to every row.
#' @param to Name of the output column to append (default `"harmonized_code"`).
#'   Must differ from `code` and `year`. Overwriting an existing column emits a
#'   warning.
#'
#' @return `data` with an added integer column named in `to`. Unmappable codes
#'   are returned as `NA`, accompanied by a warning summarising the failure
#'   counts by cause: invalid code, missing year, unknown code or code not in
#'   use in that year.
#' @seealso [municipality_crosswalk] for the underlying lookup table.
#' @export
#'
#' @examples
#' x <- data.frame(
#'   code = c(2114, 97080, 15146),   # Riva Valdobbia, Torre de' Busi (Lecco), Milano
#'   year = c(2018, 2010, 2024),
#'   votes = c(120, 900, 640000)
#' )
#' harmonize_codes(x, code = "code", year = "year")
#'
#' # Single reference year applied to all rows
#' harmonize_codes(x, code = "code", year = 2018)
harmonize_codes <- function(data, code, year, to = "harmonized_code") {
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  if (!is.character(code) || length(code) != 1 || !code %in% names(data)) {
    stop("`code` must name a column in `data`.", call. = FALSE)
  }
  if (!is.character(to) || length(to) != 1 || is.na(to) || !nzchar(to)) {
    stop("`to` must be a single column name.", call. = FALSE)
  }

  if (is.character(year)) {
    if (length(year) != 1 || !year %in% names(data)) {
      stop("`year` must name a column in `data` or be a single year.", call. = FALSE)
    }
    ref_year <- data[[year]]
  } else if (is.numeric(year) && length(year) == 1 && !is.na(year)) {
    ref_year <- rep(year, nrow(data))
  } else {
    stop("`year` must name a column in `data` or be a single year.", call. = FALSE)
  }
  if (to %in% c(code, if (is.character(year)) year)) {
    stop("`to` must differ from the `code` and `year` columns.", call. = FALSE)
  }
  if (to %in% names(data)) warning("Column `", to, "` already exists and was replaced.", call. = FALSE)

  raw_codes <- data[[code]]
  codes <- as_whole_number(raw_codes, "code")
  ref_year <- as_whole_number(ref_year, "year")

  cw <- itapop_table("municipality_crosswalk")
  q <- data.table::data.table(code = codes, ref_year = ref_year)
  res <- cw[q, on = .(code, from_year <= ref_year, to_year >= ref_year), x.municipality_code, mult = "first"]

  # Explain why codes were not mapped. Rows with a missing code are left NA
  # without a warning.
  given <- !is.na(raw_codes)
  bad_code <- given & is.na(codes)
  bad_year <- given & !bad_code & is.na(ref_year)
  known <- codes %in% cw$code
  unknown <- given & !bad_code & !bad_year & !known
  not_in_use <- given & !bad_code & !bad_year & known & is.na(res)
  counts <- c(sum(bad_code), sum(bad_year), sum(unknown), sum(not_in_use))
  if (any(counts > 0)) {
    labels <- c("invalid code (not a whole number)", "missing or invalid year", "unknown code",
                sprintf("code not in use in that year (or year outside %d-%d)", min(cw$from_year), max(cw$to_year)))
    warning(sum(counts), " code(s) could not be mapped and were set to NA: ",
            paste(sprintf("%d %s", counts, labels)[counts > 0], collapse = ", "), ".", call. = FALSE)
  }
  data[[to]] <- res
  data
}

# Converts codes or years given as numbers, strings or factors to integers.
# Values that are not whole numbers become NA; dates are refused.
as_whole_number <- function(x, what) {
  if (inherits(x, c("Date", "POSIXt"))) {
    stop("`", what, "` must be a number or a string, not a date.", call. = FALSE)
  }
  if (is.factor(x)) x <- as.character(x)
  if (is.character(x)) x <- trimws(x)
  x <- suppressWarnings(as.numeric(x))
  x[!is.finite(x) | x != round(x)] <- NA
  as.integer(x)
}
