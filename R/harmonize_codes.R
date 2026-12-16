#' Map historical municipality codes to the 2026 configuration
#'
#' Appends the 1 January 2026 ISTAT municipality code corresponding to each
#' historical municipality code in a data frame. External municipal datasets,
#' such as election returns, registries, or surveys, can then be aligned with
#' the `{itapop}` population series and aggregated by the harmonized code.
#'
#' The mapping follows ISTAT administrative changes since 1991 that alter a
#' municipality code: mergers, incorporations and moves to another province. Each
#' code always maps to the same 2026 municipality, even when it changed more than
#' once (Torre de' Busi in 1992 and 2018; Sardinian municipalities in 2006 and
#' 2016). The year only checks whether the code was in use. A code stays valid up
#' to the year of the change that retires it, matching ISTAT counts on 1 January
#' of that year; later years return `NA`. Codes used before the municipality
#' existed are not checked. Partial territory transfers between municipalities
#' that both continue to exist cannot be represented and are ignored.
#'
#' The codes of the new Sardinian provinces (112 to 119), which ISTAT SITUAS
#' uses from 1 January 2026 (for example 112050 for Sassari), are also
#' recognized. They map to the codes used by the 2026 population files
#' (090064 for Sassari).
#'
#' @param data A data frame containing municipal records.
#' @param code Name of the column containing ISTAT municipality codes, stored as numbers
#'   (`15146`), strings with or without leading zeros (`"015146"`) or factors.
#'   Values that are not whole numbers become `NA`.
#' @param year Name of a column in `data` giving the year of each code (as numbers, strings
#'   or factors), or a single year applied to all rows.
#' @param to Name of the column to add (default `"harmonized_code"`). It must differ from
#'   `code` and `year`. If a column with this name already exists, it is replaced
#'   and a warning is issued.
#'
#' @return `data` with the new integer column named in `to`. Codes that cannot be mapped
#'   become `NA`, with a warning reporting how many failed and why: invalid code,
#'   missing year, unknown code, or code not in use in that year.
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

  cw <- itapop_dataset("municipality_crosswalk")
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
