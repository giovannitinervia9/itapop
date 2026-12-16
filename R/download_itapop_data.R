#' Download and load `{itapop}` data for one year
#'
#' Fetches or loads from the local cache the harmonized resident population of
#' Italian municipalities for a single year. Every year uses the municipal
#' boundaries in force on 1 January 2026 (see [municipality_code]).
#'
#' Yearly files are saved in the user cache directory returned by
#' `tools::R_user_dir("itapop", "cache")` and downloaded once. Interactive
#' sessions prompt for confirmation before downloading. Non-interactive
#' sessions skip downloads unless `force_download = TRUE` or
#' `overwrite = TRUE`. When a download fails, such as without an internet
#' connection, `download_itapop_data()` emits a message and returns `NULL`
#' instead of raising an error.
#'
#' @param year Single reference year between 2002 and 2026.
#' @param force_download Logical flag. When `TRUE`, missing files are
#'   downloaded without confirmation.
#' @param overwrite Logical flag. When `TRUE`, the file is downloaded again
#'   without confirmation even if a cached copy exists.
#'
#' @return A `data.table` with one row per municipality, citizenship, sex, and
#'   age, or `NULL` when the requested year is not cached and is not
#'   downloaded. Columns:
#' \describe{
#'   \item{year}{Reference year (integer).}
#'   \item{region_code}{ISTAT region code (integer).}
#'   \item{province_code}{ISTAT code of the province or other supramunicipal unit (integer).}
#'   \item{municipality_code}{ISTAT municipality code in the 2026 configuration (integer).}
#'   \item{citizenship}{Citizenship group, `"italian"` or `"foreign"` (factor).}
#'   \item{sex}{Sex, `"female"` or `"male"` (factor).}
#'   \item{age}{Completed age in years from 0 to 100, with 100 standing for 100 and over (integer).}
#'   \item{resident_population_jan_1}{Resident count on 1 January (integer).}
#'   \item{average_population}{Mean of the resident counts on 1 January of the
#'     reference year and 1 January of the following year (numeric). Values are
#'     `NA` in 2026, the last available year.}
#'   \item{estimated}{`TRUE` for estimated counts (logical). Baranzate, Mappano and Misiliscemi were
#'     split off from other municipalities in 2004, 2017 and 2021. Before their first
#'     year with data, their population is estimated and subtracted from the
#'     municipalities they came from. In those years, every row for all of these
#'     municipalities is marked, even for cells the estimate did not change.}
#' }
#'
#' @source ISTAT intercensal population reconstruction for 2002-2018
#'   (<https://demo.istat.it/app/?i=RIC>), and resident population (POSAS)
#'   plus foreign resident population (STRASA) from 2019 onward
#'   (<https://demo.istat.it/>). The 2026 figures are provisional ISTAT estimates
#'   and are not marked in `estimated`.
#' @seealso [get_itapop()] for loading multiple years and aggregating results.
#' @export
#'
#' @examples
#' \dontrun{
#' # Prompts before downloading when the year is not cached
#' pop_2024 <- download_itapop_data(2024)
#'
#' # Downloads without prompting in non-interactive scripts
#' pop_2024 <- download_itapop_data(2024, force_download = TRUE)
#'
#' # Replaces an existing cached file
#' pop_2024 <- download_itapop_data(2024, overwrite = TRUE)
#' }
download_itapop_data <- function(year, force_download = FALSE, overwrite = FALSE) {
  if (length(year) != 1) stop("`year` must specify a single year.", call. = FALSE)
  year <- check_years(year)
  check_flag(force_download, "force_download")
  check_flag(overwrite, "overwrite")

  file_name <- sprintf("respop_%d.qs2", year)
  dest_file <- file.path(itapop_cache_dir(), file_name)
  cached <- file.exists(dest_file)

  if (!cached || overwrite) {
    allowed <- force_download || overwrite
    if (!allowed && interactive()) {
      ans <- utils::menu(c("Yes", "No"), title = sprintf(
        "Population data for %d (up to 3.5 MB) are not in the cache. Download now?", year
      ))
      allowed <- ans == 1
    } else if (!allowed) {
      message(sprintf("Population data for %d are not in the cache. Setting force_download = TRUE downloads them.", year))
    }

    if (allowed) {
      ok <- fetch_release_file(file_name, dest_file)
      if (!ok && !cached) return(invisible(NULL))
      if (!ok) message("Using the copy already in the cache.")
    } else if (!cached) {
      return(invisible(NULL))
    }
  }

  read_cached_file(dest_file, year)
}

# Writes the download to a temporary file and copies it into the cache only
# after a successful transfer, preventing partial files in the cache.
fetch_release_file <- function(file_name, dest_file) {
  dir.create(dirname(dest_file), recursive = TRUE, showWarnings = FALSE)
  url <- paste(itapop_release_url, file_name, sep = "/")
  tmp <- tempfile(fileext = ".qs2", tmpdir = dirname(dest_file))
  on.exit(unlink(tmp), add = TRUE)
  message("Downloading ", file_name, "...")
  ok <- tryCatch({
    status <- utils::download.file(url, destfile = tmp, mode = "wb", quiet = TRUE)
    status == 0 && file.exists(tmp) && file.size(tmp) > 0
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok) {
    message("Failed to download ", url, ". The server could not be reached or the connection failed.")
    return(FALSE)
  }
  if (!isTRUE(file.copy(tmp, dest_file, overwrite = TRUE))) {
    message("Downloaded ", file_name, " but could not save it to ", dest_file, ".")
    return(FALSE)
  }
  TRUE
}

read_cached_file <- function(path, year) {
  x <- tryCatch(qs2::qs_read(path), error = function(e) NULL)
  if (!is.data.frame(x) || !identical(names(x), itapop_columns) || nrow(x) == 0 ||
      !isTRUE(all(x$year == year))) {
    stop(sprintf("Cached file for %d is corrupted or outdated. Calling download_itapop_data(%d, overwrite = TRUE) replaces it.",
                 year, year), call. = FALSE)
  }
  data.table::setDT(x)
  x[]
}
