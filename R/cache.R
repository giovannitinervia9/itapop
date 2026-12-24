# Release files and cache ---------------------------------------------------------
# The data files are assets of a GitHub release. `release_files`, stored in
# R/sysdata.rda by data-raw/13_release_files.R, lists their size and MD5 sum: a
# cached file with a different sum is outdated or damaged and is downloaded again.

itapop_release_url <- "https://github.com/giovannitinervia9/itapop/releases/download/v0.2.0-data"

itapop_cache_dir <- function() {
  tools::R_user_dir("itapop", which = "cache")
}

release_table <- function() release_files

# TRUE for the files whose copy in the cache is the one of the current release.
is_cached <- function(files) {
  tab <- release_table()
  expected <- tab$md5[match(files, tab$file)]
  found <- unname(tools::md5sum(file.path(itapop_cache_dir(), files)))
  !is.na(expected) & !is.na(found) & found == expected
}

# Makes the files available in the cache, downloading those missing when `download`
# allows it, and returns the names of the available ones.
ensure_files <- function(files, download = NULL) {
  cached <- is_cached(files)
  todo <- files[!cached]
  if (!length(todo)) return(files)
  tab <- release_table()
  size <- sum(tab$bytes[match(todo, tab$file)]) / 2^20
  many <- length(todo) > 1
  what <- sprintf("%d data file%s (%.1f MB) %s missing from the cache or outdated.",
                  length(todo), if (many) "s" else "", size, if (many) "are" else "is")
  if (is.null(download) && interactive()) {
    download <- utils::menu(c("Yes", "No"), title = paste(what, "Download now?")) == 1
  } else if (!isTRUE(download)) {
    message(what, " Setting download = TRUE downloads ", if (many) "them." else "it.")
    download <- FALSE
  }
  if (download) cached[!cached] <- vapply(todo, fetch_file, logical(1))
  files[cached]
}

# Downloads one file. The copy enters the cache only when it is complete, so a
# failed transfer never leaves a partial file. Failures give a message, not an error.
fetch_file <- function(file) {
  dir <- itapop_cache_dir()
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  url <- paste(itapop_release_url, file, sep = "/")
  tmp <- tempfile(fileext = ".qs2", tmpdir = dir)
  old <- options(timeout = max(300, getOption("timeout")))
  on.exit({
    unlink(tmp)
    options(old)
  }, add = TRUE)
  message("Downloading ", file, "...")
  ok <- tryCatch(utils::download.file(url, destfile = tmp, mode = "wb", quiet = TRUE) == 0,
                 error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok || !file.exists(tmp)) {
    message("Failed to download ", url, ". The server could not be reached or the connection failed.")
    return(FALSE)
  }
  tab <- release_table()
  if (!identical(unname(tools::md5sum(tmp)), tab$md5[match(file, tab$file)])) {
    message("The downloaded copy of ", file, " is incomplete or does not match this version of itapop.")
    return(FALSE)
  }
  if (!isTRUE(file.copy(tmp, file.path(dir, file), overwrite = TRUE))) {
    message("Downloaded ", file, " but could not save it to ", dir, ".")
    return(FALSE)
  }
  TRUE
}

read_cached_file <- function(file) {
  dt <- qs2::qs_read(file.path(itapop_cache_dir(), file))
  data.table::setDT(dt)
  dt[]
}

#' Pre-download dataset files into the local cache
#'
#' Fetches the files of a dataset into the local cache so that [get_itapop()]
#' can run without an internet connection. Cached files are downloaded again
#' only if they are outdated or damaged.
#'
#' Files are stored in `tools::R_user_dir("itapop", "cache")`. Calling
#' `download_itapop()` implies consent to download and never prompts for
#' confirmation. Download failures emit a message rather than an error.
#'
#' @param dataset Dataset specification created by an `istat_*()` constructor, [mef_income()] or
#'   [eligendo_elections()], such as [istat_population()]. Breakdown options matter only for
#'   [mef_income()] and [eligendo_elections()], where they choose the file; the other
#'   files always contain the full detail.
#' @param years Numeric vector of years to download. The default `NULL`
#'   downloads every available year for the dataset.
#'
#' @return Character vector of paths to the available cached files, invisibly.
#' @seealso [clear_itapop_cache()] to remove cached files.
#' @export
#'
#' @examplesIf interactive()
#' download_itapop(istat_households())
#' download_itapop(istat_population(), years = 2025:2026)
download_itapop <- function(dataset, years = NULL) {
  spec <- dataset_spec(as_dataset(dataset))
  years <- if (is.null(years)) spec$years else check_years(years, spec$years)
  files <- ensure_files(unique(spec$file(years)), download = TRUE)
  invisible(file.path(itapop_cache_dir(), files))
}

#' Remove cached data files
#'
#' Deletes all cached `{itapop}` data files on disk, including any left behind
#' by earlier package versions. Removed files can be fetched again via
#' [get_itapop()] or [download_itapop()].
#'
#' @return The number of deleted files, invisibly.
#' @export
#'
#' @examples
#' # A temporary cache, so that the example does not delete any downloaded file
#' old <- Sys.getenv("R_USER_CACHE_DIR", unset = NA)
#' Sys.setenv(R_USER_CACHE_DIR = tempfile())
#' clear_itapop_cache()
#' if (is.na(old)) Sys.unsetenv("R_USER_CACHE_DIR") else Sys.setenv(R_USER_CACHE_DIR = old)
clear_itapop_cache <- function() {
  files <- list.files(itapop_cache_dir(), pattern = "\\.qs2$", full.names = TRUE)
  size <- sum(file.size(files)) / 2^20
  deleted <- sum(file.remove(files))
  message(sprintf("Deleted %d file%s (%.1f MB) from the cache.", deleted, if (deleted == 1) "" else "s", size))
  invisible(deleted)
}
