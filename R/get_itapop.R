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
#' @param years Vector of reference years between 2002 and 2026, such as
#'   `2019:2024`. Duplicate values are ignored.
#' @param geo_level Geographic aggregation level: `"municipality"` (default),
#'   `"province"`, `"region"`, or `"national"`.
#' @param by_sex,by_citizenship,by_age Logical flags controlling whether
#'   results remain split by sex, citizenship (Italian or foreign), and single
#'   year of age. Defaults are `TRUE`; `FALSE` sums across that dimension.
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
#'   `citizenship`, and `age`) followed by `resident_population_jan_1` and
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

  geo_cols <- switch(geo_level,
    municipality = c("region_code", "province_code", "municipality_code"),
    province = c("region_code", "province_code"),
    region = "region_code",
    national = character()
  )
  by_cols <- c("year", geo_cols, c("sex", "citizenship", "age")[c(by_sex, by_citizenship, by_age)])

  # Each year is loaded and aggregated on its own, so memory use stays at about
  # one year of detailed data however many years are requested.
  agg_list <- lapply(years, function(y) {
    dt <- download_itapop_data(y, force_download = force_download, overwrite = overwrite)
    if (is.null(dt)) return(NULL)
    aggregate_year(dt, by_cols)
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
aggregate_year <- function(dt, by_cols) {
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
