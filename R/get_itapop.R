#' Retrieve data for Italian municipalities
#'
#' Loads a requested dataset for the given years, downloads missing or
#' outdated files when permitted, and aggregates counts to municipal,
#' provincial, regional or national level. The dataset and its breakdowns are
#' configured through a constructor, `istat_*()`, `mef_income()` or `eligendo_elections()`:
#'
#' - [istat_population()]: residents by sex, citizenship and age, 2002-2026;
#' - [istat_balance()]: births, deaths, moves and other balance items, 2002-2025;
#' - [istat_origin()]: residents by country of citizenship or birth, 2002-2026;
#' - [istat_marital_status()]: residents by marital status, sex and age, 2019-2026;
#' - [istat_households()]: households and institutional households, 2019-2025;
#' - [istat_education()]: residents by educational attainment, sex and age group, 2018-2025;
#' - [istat_employment()]: residents by activity status, sex and age group, 2018-2025 except 2020;
#' - [istat_fragility()]: residents by class of the municipal fragility index, 2021-2023, or 2018-2019 and
#'   2021-2022 in the earlier series;
#' - [mef_income()]: taxpayers and income by income class or source, 2002-2024;
#' - [eligendo_elections()]: electors, voters and votes by party or list in the general,
#'   European and regional elections, 1995-2025.
#'
#' All years are aligned to the municipal boundaries in force on 1 January 2026
#' so that counts remain comparable over time. Each constructor's help page
#' details its columns, sources and municipal caveats.
#'
#' The `region`, `province` and `municipality` filters subset municipalities
#' according to 2026 boundaries, provinces and regions in every year. Multiple
#' values within one argument take their union; combining different arguments
#' takes their intersection. Thus `province = c("MI", "TO")` retains both
#' provinces, while `region = "Lombardia", province = c("MI", "TO")` retains
#' only Milano. Names must be complete, but case, accents, hyphens and apostrophes
#' do not matter: `"Forli Cesena"` stands for Forlì-Cesena. A few common variants, such as
#' `"Reggio Emilia"` for Reggio nell'Emilia, are also accepted. Six municipality names are
#' shared across provinces: Castro, Corvara, Livo, Peglio, Samone and San Teodoro. They
#' raise an error listing the candidate codes, unless `province` or `region` leaves only one
#' of them, as in `municipality = "Castro", province = "LE"`.
#'
#' Sardinian municipalities may also be filtered with the codes adopted by ISTAT
#' SITUAS from 1 January 2026 (such as 112050 for Sassari), while the output
#' retains the codes of the 2026 population files (90064 for Sassari);
#' [harmonize_codes()] converts the new codes in external tables before merging.
#' Supplying the new Sardinian province codes (112 to 119) to `province` raises
#' an error because most of those provinces differ in boundaries from the
#' provinces in the population files.
#'
#' Baranzate, Mappano and Misiliscemi were split off from other municipalities after 2002.
#' In the years before the split, [istat_population()] estimates their residents, while the
#' other datasets count them in the municipalities of origin; the election files treat
#' earlier splits in the same way. At municipality level the columns `estimated` and
#' `before_split` mark these rows. Above it the columns are absent, because the totals of
#' whole provinces, regions and Italy are not affected. When a filter on `municipality`
#' selects only some of the municipalities of a split, a message gives their names and
#' the years concerned; [suppressMessages()] hides it.
#'
#' Results by municipality and age can be very large: `istat_population(by = c("sex", "age"))`
#' for 2002-2026 has about 40 million rows and takes 2.7 GB of memory. Age groups, area
#' filters or a higher `geo_level` make them smaller.
#'
#' @param dataset Dataset specification created by an `istat_*()` constructor, [mef_income()] or
#'   [eligendo_elections()], such as `istat_population(by = "sex")`.
#' @param years Numeric vector of years, such as `2019:2024`. Duplicate entries
#'   are ignored.
#' @param geo_level Geographic aggregation level: `"municipality"` (default),
#'   `"province"`, `"region"` or `"national"`.
#' @param region,province,municipality Optional geographic filters accepting
#'   ISTAT codes (as in [regions], [provinces] and [municipalities]), as numbers or as
#'   strings such as `"015146"`, or character names. `province` also accepts two-letter abbreviations such as
#'   `"MI"` or `"NA"` (Napoli). Bilingual names match either in full or by one
#'   language alone, such as `"Bolzano/Bozen"`, `"Bolzano"` or `"Bozen"`.
#'   Unknown values raise an error. Filters apply before aggregation at every
#'   `geo_level`: for example, `geo_level = "region"` with `province = "MI"`
#'   aggregates only the province of Milano and labels it under its region.
#' @param include_names Logical flag. When `TRUE` (default), area, country and
#'   party names, and province abbreviations, are inserted alongside their codes.
#' @param download Controls downloading of missing or outdated cache files:
#'   `TRUE` downloads them, `FALSE` skips downloading, and `NULL` (default)
#'   prompts in interactive sessions and skips downloading in non-interactive
#'   ones.
#' @param as_data_frame Logical flag. When `TRUE` (default), returns a
#'   `data.frame`; when `FALSE`, returns a `data.table`.
#'
#' @return A `data.frame` (or `data.table` if `as_data_frame = FALSE`) with one
#'   row per combination of year, geographic unit and breakdown. Columns are
#'   ordered as `year`, area codes and names, dataset breakdowns and value
#'   columns. Grouped sums evaluate to `NA` only when every constituent value is
#'   `NA`. If some requested years cannot be loaded, a warning lists them; if no
#'   years can be loaded, `get_itapop()` returns `NULL`.
#' @seealso [download_itapop()] to download files in advance.
#' @importFrom data.table .SD .N := setorderv setcolorder fifelse
#' @export
#'
#' @examples
#' # Residents of every region in 2026. With download = FALSE, only the files already in
#' # the cache are used; without them, the result is NULL.
#' residents <- get_itapop(istat_population(), years = 2026, geo_level = "region", download = FALSE)
#' head(residents)
#'
#' \donttest{
#' # The other examples also need the files in the cache, or download = TRUE.
#' # Residents of every municipality in 2026
#' get_itapop(istat_population(), years = 2026)
#'
#' # Italy by year, sex and age
#' get_itapop(istat_population(by = c("sex", "age")), years = 2022:2026, geo_level = "national")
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
#'
#' # Residents by educational attainment and taxpayers by income class, by region
#' get_itapop(istat_education(), years = 2025, geo_level = "region")
#' get_itapop(mef_income(by = "income_class"), years = 2024, geo_level = "region")
#'
#' # Votes by party in the 2024 European elections, by province
#' get_itapop(eligendo_elections("europee"), years = 2024, geo_level = "province")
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
    stop(sprintf("`years` is required. Available years are %s.", format_years(spec$years)), call. = FALSE)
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
  partial <- list()
  agg <- data.table::rbindlist(lapply(available, function(f) {
    dt <- read_cached_file(f)
    dt <- dt[year %in% years]
    if (!is.null(keep_codes)) {
      if (geo_level != "municipality") partial[[f]] <<- partial_splits(dt, keep_codes, spec$flag)
      dt <- dt[municipality_code %in% keep_codes]
    }
    sum_groups(prepare_data(dataset, dt), c(area_cols, group_cols), spec$values, c(spec$flag, spec$marks))
  }))

  # Special cases move residents between municipalities of the same province, so
  # only municipal figures are marked. A filter that separates these municipalities
  # gives a message instead.
  if (geo_level != "municipality") agg[, (spec$flag) := NULL]
  report_partial_splits(data.table::rbindlist(partial), dataset, spec$flag)
  agg <- finish_data(dataset, agg, area_cols, group_cols)

  dims <- output_dims(dataset)
  setorderv(agg, c(area_cols, dims))
  values <- setdiff(names(agg), c(area_cols, dims, spec$flag, spec$marks))
  setcolorder(agg, c(area_cols, dims, values))
  if (include_names) add_names(agg)

  # Only regional elections have years without data for some areas.
  if (!nrow(agg)) message("The chosen areas have no data in the chosen years.")
  if (as_data_frame) data.table::setDF(agg)
  agg[]
}

# Rows of `dt` marked by `flag` and selected by `keep_codes`, one for each year and
# municipality, when other municipalities of the same split are not selected. Each
# province has at most one split in a year, so the marked municipalities of a province
# belong to the same one. Leini is marked in the population like the other
# municipalities of origin of Mappano, but its estimate is equal to the published figure.
partial_splits <- function(dt, keep_codes, flag) {
  marked <- dt[dt[[flag]], c("year", "province_code", "municipality_code"), with = FALSE]
  marked <- unique(marked)
  if (flag == "estimated") marked <- marked[municipality_code != 1130L]
  split <- paste(marked$year, marked$province_code)
  kept <- marked$municipality_code %in% keep_codes
  marked[kept & split %in% split[!kept]]
}

# One message for the whole call, whatever the number of years and areas.
report_partial_splits <- function(partial, dataset, flag) {
  if (!nrow(partial)) return(invisible())
  mun <- itapop_table("municipalities")
  names <- mun$municipality_name[match(sort(unique(partial$municipality_code)), mun$municipality_code)]
  message(if (flag == "estimated") "Some figures are estimated" else "Some figures refer to the boundaries before a split",
          ": the chosen areas include ", paste(names, collapse = ", "),
          " but not all the municipalities of the same split, in ", format_years(sort(unique(partial$year))),
          ". See ?", sub("^.*::", "", class(dataset)[1]), ".")
}

# Sums `values` by `by_cols`. A sum is NA only when every value in the group is
# NA: helper columns count the non-missing values, so that data.table can use its
# fast grouped sum. Each of `flags` is TRUE when it is TRUE for any row of the group.
sum_groups <- function(dt, by_cols, values, flags) {
  n_cols <- paste0(".n_", values)
  dt[, (n_cols) := lapply(.SD, function(x) as.integer(!is.na(x))), .SDcols = values]
  dt[, (flags) := lapply(.SD, as.integer), .SDcols = flags]
  agg <- dt[, lapply(.SD, sum, na.rm = TRUE), by = by_cols, .SDcols = c(values, n_cols, flags)]
  for (i in seq_along(values)) {
    data.table::set(agg, i = which(agg[[n_cols[i]]] == 0L), j = values[i], value = NA)
  }
  agg[, (n_cols) := NULL]
  agg[, (flags) := lapply(.SD, function(x) x > 0L), .SDcols = flags]
  agg
}

# Adds the names of regions, provinces, municipalities, countries and parties right after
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
  add("parties", "party", "party_name")
  invisible(x)
}
