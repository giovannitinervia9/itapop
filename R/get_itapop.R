#' Get ISTAT data for Italian municipalities
#'
#' Loads an ISTAT dataset for the requested years, downloading the missing files
#' when allowed, and sums it by municipality, province, region or for Italy. The
#' dataset and its own options are chosen with one of the `istat_*()` functions:
#'
#' - [istat_population()]: residents by sex, citizenship and age, 2002-2026;
#' - [istat_balance()]: births, deaths, moves and other balance items, 2002-2025;
#' - [istat_origin()]: residents by country of citizenship or birth, 2002-2026;
#' - [istat_marital_status()]: residents by marital status, sex and age, 2019-2026;
#' - [istat_households()]: households and institutional households, 2019-2025.
#'
#' Every year uses the municipal boundaries in force on 1 January 2026, so counts
#' stay comparable over time. The help page of each dataset describes its columns,
#' its sources and the few municipalities that need special care.
#'
#' The `region`, `province` and `municipality` filters select municipalities
#' using 2026 boundaries, provinces and regions in every year. Multiple values in
#' one argument select their union; multiple arguments select their intersection.
#' For example, `province = c("MI", "TO")` selects both provinces, whereas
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
#' @param dataset Object created by an `istat_*()` function, such as
#'   `istat_population(by = "sex")`.
#' @param years Vector of years, such as `2019:2024`. Duplicate values are ignored.
#' @param geo_level Geographic aggregation level: `"municipality"` (default),
#'   `"province"`, `"region"`, or `"national"`.
#' @param region,province,municipality Optional filters. Each accepts ISTAT
#'   codes (numeric), as in [regions], [provinces] and [municipalities], or names
#'   (character). Provinces can also be specified by two-letter abbreviation, such
#'   as `"MI"` or `"NA"` for Napoli. Bilingual names match in full or by either
#'   language, such as `"Bolzano/Bozen"`, `"Bolzano"` or `"Bozen"`. Unknown values
#'   raise an error. The filters work at every `geo_level`: for example,
#'   `geo_level = "region"` with `province = "MI"` returns the data of the province
#'   of Milano under its region.
#' @param include_names Logical flag. When `TRUE` (default), the names of areas and
#'   countries are added next to their codes.
#' @param download What to do when files are missing from the cache or outdated:
#'   `TRUE` downloads them, `FALSE` does not, and `NULL` (default) asks in
#'   interactive sessions and does not download in the others.
#' @param as_data_frame Logical flag. When `TRUE` (default), the output is a
#'   `data.frame`; when `FALSE`, it remains a `data.table`.
#'
#' @return A `data.frame` (or a `data.table` when `as_data_frame = FALSE`) with one
#'   row for each combination of year, area and breakdown. Its columns are `year`,
#'   the area codes and names, the breakdowns of the dataset and its values. A sum
#'   is `NA` only when every value in the group is `NA`. When some years cannot be
#'   loaded, a warning lists them; when none can, `get_itapop()` returns `NULL`.
#' @seealso [download_itapop()] to download files in advance.
#' @importFrom data.table .SD .N := setorderv setcolorder fifelse
#' @export
#'
#' @examples
#' \dontrun{
#' # Residents of every municipality in 2026
#' get_itapop(istat_population(), years = 2026)
#'
#' # Italy by year, sex and age
#' get_itapop(istat_population(by = c("sex", "age")), years = 2002:2026, geo_level = "national")
#'
#' # Broad age groups in the province of Napoli ("NA" is its abbreviation)
#' get_itapop(istat_population(by = "age", age_breaks = c(0, 15, 65)),
#'            years = 2026, geo_level = "province", province = "NA")
#'
#' # Demographic balance of Italian and foreign residents by region
#' get_itapop(istat_balance(by = "citizenship"), years = 2019:2025, geo_level = "region")
#'
#' # Residents born in Romania or Morocco, by municipality of Sicilia
#' get_itapop(istat_origin(type = "birth", countries = c("Romania", "Marocco")),
#'            years = 2026, region = "Sicilia")
#' }
get_itapop <- function(
  dataset,
  years,
  geo_level = c("municipality", "province", "region", "national"),
  region = NULL,
  province = NULL,
  municipality = NULL,
  include_names = TRUE,
  download = NULL,
  as_data_frame = TRUE
) {
  dataset <- as_dataset(dataset)
  spec <- dataset_spec(dataset)
  if (missing(years)) {
    stop(sprintf("`years` is required. Available years are %d-%d.", min(spec$years), max(spec$years)), call. = FALSE)
  }
  years <- check_years(years, spec$years)
  geo_level <- match.arg(geo_level)
  check_flag(include_names, "include_names")
  check_flag(as_data_frame, "as_data_frame")
  check_download(download)
  keep_codes <- resolve_geo_filter(region, province, municipality)

  geo_cols <- switch(geo_level,
    municipality = c("region_code", "province_code", "municipality_code"),
    province = c("region_code", "province_code"),
    region = "region_code",
    national = character()
  )
  area_cols <- c("year", geo_cols)
  group_cols <- file_dims(dataset)

  files <- spec$file(years)
  available <- ensure_files(unique(files), download)
  loaded <- files %in% available
  if (!any(loaded)) {
    message("No data were loaded.")
    return(invisible(NULL))
  }
  if (!all(loaded)) {
    warning("Data could not be loaded for year(s): ", paste(years[!loaded], collapse = ", "),
            ". Output includes only ", paste(years[loaded], collapse = ", "), ".", call. = FALSE)
  }

  # Each file is loaded and summed on its own, so memory use stays at about one
  # file of detailed data however many years are requested.
  agg <- data.table::rbindlist(lapply(available, function(f) {
    dt <- read_cached_file(f)
    dt <- dt[year %in% years]
    if (!is.null(keep_codes)) dt <- dt[municipality_code %in% keep_codes]
    sum_groups(prepare_data(dataset, dt), c(area_cols, group_cols), spec$values, spec$flag)
  }))

  # Special cases move residents between municipalities of the same province, so
  # only municipal figures are marked.
  if (geo_level != "municipality") agg[, (spec$flag) := NULL]
  agg <- finish_data(dataset, agg, area_cols, group_cols)

  dims <- output_dims(dataset)
  setorderv(agg, c(area_cols, dims))
  values <- setdiff(names(agg), c(area_cols, dims, spec$flag))
  setcolorder(agg, c(area_cols, dims, values))
  if (include_names) add_names(agg)

  if (as_data_frame) data.table::setDF(agg)
  agg[]
}

# Sums `values` by `by_cols`. A sum is NA only when every value in the group is
# NA: helper columns count the non-missing values, so that data.table can use its
# fast grouped sum. `flag` is TRUE when it is TRUE for any row of the group.
sum_groups <- function(dt, by_cols, values, flag) {
  n_cols <- paste0(".n_", values)
  dt[, (n_cols) := lapply(.SD, function(x) as.integer(!is.na(x))), .SDcols = values]
  dt[, (flag) := as.integer(get(flag))]
  agg <- dt[, lapply(.SD, sum, na.rm = TRUE), by = by_cols, .SDcols = c(values, n_cols, flag)]
  for (i in seq_along(values)) {
    data.table::set(agg, i = which(agg[[n_cols[i]]] == 0L), j = values[i], value = NA)
  }
  agg[, (n_cols) := NULL]
  agg[, (flag) := get(flag) > 0L]
  agg
}

# Adds the names of regions, provinces, municipalities and countries right after
# the codes in `x`, keeping the order of the rows.
add_names <- function(x) {
  add <- function(table, code, cols) {
    if (!code %in% names(x)) return(invisible())
    tab <- itapop_table(table)
    pos <- match(x[[code]], tab[[code]])
    for (col in cols) data.table::set(x, j = col, value = tab[[col]][pos])
    setcolorder(x, cols, after = code)
  }
  add("regions", "region_code", "region_name")
  add("provinces", "province_code", c("province_name", "province_abbreviation"))
  add("municipalities", "municipality_code", "municipality_name")
  add("countries", "country_code", "country_name")
  invisible(x)
}
