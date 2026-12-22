#' Load and aggregate Italian resident population data
#'
#' Loads the requested years through [download_itapop_data()], downloading
#' missing files when allowed, and sums resident counts at the chosen
#' geographic level. Breakdowns by sex, citizenship, and single year of age
#' can be retained or summed out.
#'
#' Every year uses the municipal boundaries in force on 1 January 2026, so counts
#' stay comparable over time. Three municipalities were split off from existing
#' ones: Baranzate in 2004, Mappano in 2017 and Misiliscemi in 2021. Before their
#' first year with data, their population and that of the municipalities they
#' came from are estimated; at the municipality level, those rows have
#' `estimated = TRUE`. Provincial, regional and national totals are unaffected.
#' The 2026 figures are provisional ISTAT estimates and are not marked.
#'
#' The `region`, `province` and `municipality` filters select municipalities
#' using 2026 boundaries, provinces and regions in every year. Each year is
#' filtered immediately after loading, so only the selected municipalities are
#' kept in memory. Multiple values in one argument select their union; multiple
#' arguments select their intersection. For example, `province = c("MI", "TO")`
#' selects both provinces, whereas
#' `region = "Lombardia", province = c("MI", "TO")` selects only Milano. Names
#' are matched in full, ignoring case. A municipality name shared across
#' provinces, such as Castro, Livo, Peglio, Samone and San Teodoro, raises an
#' error listing the candidate codes; these municipalities must be specified by
#' code.
#'
#' Sardinian municipalities can also be selected by the codes that ISTAT SITUAS
#' uses from 1 January 2026, such as 112050 for Sassari. The output keeps the
#' codes of the 2026 population files (90064 for Sassari); [harmonize_codes()]
#' converts the new codes in other data before merging. The codes of the new
#' Sardinian provinces (112 to 119) raise an error in `province`, because
#' most of them have different boundaries from the provinces in the population
#' files.
#'
#' @param years Vector of reference years between 2002 and 2026, such as
#'   `2019:2024`. Duplicate values are ignored.
#' @param geo_level Geographic aggregation level: `"municipality"` (default),
#'   `"province"`, `"region"`, or `"national"`.
#' @param by_sex,by_citizenship,by_age Logical flags controlling whether
#'   results remain split by sex, citizenship (Italian or foreign), and single
#'   year of age. Defaults are `TRUE`; `FALSE` sums across that dimension.
#' @param age_breaks Optional integer vector of lower bounds for age groups,
#'   such as `c(0, 15, 65)` or `seq(0, 100, 5)`. It must start at 0, be strictly
#'   increasing and lie between 0 and 100. When supplied, the output contains an
#'   `age_group` column (an ordered factor with labels such as `"0-14"`,
#'   `"15-64"` and `"65+"`) instead of `age`. The last group is open and
#'   includes the 100-and-over age class. Requires `by_age = TRUE`.
#' @param region,province,municipality Optional filters. Each accepts ISTAT
#'   codes (numeric), as in [region_code], [province_code] and
#'   [municipality_code], or names (character). Provinces can also be specified
#'   by two-letter abbreviation, such as `"MI"` or `"NA"` for Napoli. Bilingual
#'   names match in full or by either language, such as `"Bolzano/Bozen"`,
#'   `"Bolzano"` or `"Bozen"`. Unknown values raise an error. The filters work
#'   at every `geo_level`: for example, `geo_level = "region"` with
#'   `province = "MI"` returns the population of the province of Milano under
#'   its region.
#' @param include_names Logical flag. When `TRUE` (default), official names
#'   for regions, provinces, and municipalities are attached.
#' @param force_download Logical flag. When `TRUE`, missing yearly files are
#'   downloaded without confirmation.
#' @param overwrite Logical flag. When `TRUE`, yearly files are downloaded
#'   again even if cached copies exist.
#' @param as_data_frame Logical flag. When `TRUE` (default), the output is a
#'   `data.frame`; when `FALSE`, it remains a `data.table`.
#'
#' @return A `data.frame` (or a `data.table` when `as_data_frame = FALSE`)
#'   containing the grouping columns (`year`, the selected geographic codes
#'   and names, and any kept demographic dimensions among `sex`,
#'   `citizenship`, and `age` or `age_group`) followed by `resident_population_jan_1` and
#'   `average_population`. At municipality level an `estimated` column marks
#'   the estimated rows described above. A grouped sum is `NA` only when every
#'   input value in the group is `NA`, such as `average_population` in 2026. When some
#'   requested years fail to load, a warning lists the missing years. When no
#'   years can be loaded, `get_itapop()` returns `NULL`.
#' @importFrom data.table .SD .N := setorderv setcolorder
#' @export
#'
#' @examples
#' \dontrun{
#' # Full municipal detail for 2024
#' pop <- get_itapop(2024)
#'
#' # National population by year, sex, and age
#' italy <- get_itapop(2019:2024, geo_level = "national", by_citizenship = FALSE)
#'
#' # Broad age groups in the province of Napoli ("NA" is its abbreviation)
#' napoli <- get_itapop(2024, province = "NA", geo_level = "province",
#'                      by_citizenship = FALSE, age_breaks = c(0, 15, 65))
#'
#' # Five-year age groups for two municipalities
#' two <- get_itapop(2024, municipality = c("Palermo", "Catania"),
#'                   by_sex = FALSE, by_citizenship = FALSE,
#'                   age_breaks = seq(0, 100, 5))
#'
#' # Total population by region with region names
#' regions <- get_itapop(2024, geo_level = "region",
#'                       by_sex = FALSE, by_citizenship = FALSE, by_age = FALSE)
#' }
get_itapop <- function(
  years,
  geo_level = c("municipality", "province", "region", "national"),
  by_sex = TRUE,
  by_citizenship = TRUE,
  by_age = TRUE,
  age_breaks = NULL,
  region = NULL,
  province = NULL,
  municipality = NULL,
  include_names = TRUE,
  force_download = FALSE,
  overwrite = FALSE,
  as_data_frame = TRUE
) {
  years <- check_years(years)
  geo_level <- match.arg(geo_level)
  for (nm in c("by_sex", "by_citizenship", "by_age", "include_names", "force_download", "overwrite", "as_data_frame")) {
    check_flag(get(nm), nm)
  }
  age_breaks <- check_age_breaks(age_breaks, by_age)
  keep_codes <- resolve_geo_filter(region, province, municipality)

  geo_cols <- switch(geo_level,
    municipality = c("region_code", "province_code", "municipality_code"),
    province = c("region_code", "province_code"),
    region = "region_code",
    national = character()
  )
  age_col <- if (is.null(age_breaks)) "age" else "age_group"
  by_cols <- c("year", geo_cols, c("sex", "citizenship", age_col)[c(by_sex, by_citizenship, by_age)])

  # Each year is loaded and aggregated on its own, so memory use stays at about
  # one year of detailed data however many years are requested.
  agg_list <- lapply(years, function(y) {
    dt <- download_itapop_data(y, force_download = force_download, overwrite = overwrite)
    if (is.null(dt)) return(NULL)
    if (!is.null(keep_codes)) dt <- dt[municipality_code %in% keep_codes]
    aggregate_year(dt, by_cols, age_breaks)
  })
  loaded <- !vapply(agg_list, is.null, logical(1))
  if (!any(loaded)) {
    message("No population data were loaded.")
    return(invisible(NULL))
  }
  if (!all(loaded)) {
    warning("Data could not be loaded for year(s): ", paste(years[!loaded], collapse = ", "),
            ". Output includes only ", paste(years[loaded], collapse = ", "), ".", call. = FALSE)
  }
  agg <- data.table::rbindlist(agg_list[loaded])

  # Estimates move residents between municipalities of the same province, so
  # only municipal figures are affected.
  if (geo_level == "municipality") agg[, estimated := .n_estimated > 0L]
  agg[, .n_estimated := NULL]
  setorderv(agg, by_cols)

  if (include_names && geo_level != "national") {
    agg <- add_names(agg, geo_level)
  }

  if (as_data_frame) data.table::setDF(agg)
  agg
}

# Attaches region, province, and municipality names right after their codes
# while preserving row order.
add_names <- function(x, geo_level) {
  reg <- itapop_dataset("region_code")
  x[reg, on = "region_code", region_name := i.region_name]
  if (geo_level %in% c("province", "municipality")) {
    prov <- itapop_dataset("province_code")
    x[prov, on = "province_code", `:=`(province_name = i.province_name,
                                         province_abbreviation = i.province_abbreviation)]
  }
  if (geo_level == "municipality") {
    mun <- itapop_dataset("municipality_code")
    x[mun, on = "municipality_code", municipality_name := i.municipality_name]
  }
  order <- c("year", "region_code", "region_name", "province_code", "province_name",
             "province_abbreviation", "municipality_code", "municipality_name")
  setcolorder(x, intersect(order, names(x)))
  x
}

# Sums one year of detailed data by `by_cols`. A sum is NA only when every
# value in the group is NA. Helper columns count the non-missing values so
# data.table can use its fast grouped sum.
aggregate_year <- function(dt, by_cols, age_breaks = NULL) {
  if (!is.null(age_breaks)) dt[, age_group := age_to_group(age, age_breaks)]
  value_cols <- c("resident_population_jan_1", "average_population")
  n_cols <- paste0(".n_", value_cols)
  dt[, (n_cols) := lapply(.SD, function(x) as.integer(!is.na(x))), .SDcols = value_cols]
  dt[, .n_estimated := as.integer(estimated)]
  agg <- dt[, lapply(.SD, sum, na.rm = TRUE), by = by_cols, .SDcols = c(value_cols, n_cols, ".n_estimated")]
  for (i in seq_along(value_cols)) {
    v <- value_cols[i]
    n <- n_cols[i]
    agg[, (v) := as.numeric(get(v))]
    agg[get(n) == 0L, (v) := NA_real_]
  }
  agg[, (n_cols) := NULL]
  agg[, resident_population_jan_1 := as.integer(resident_population_jan_1)]
  agg
}
