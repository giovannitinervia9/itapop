# Internal constants and helper functions --------------------------------------

# Release URL for yearly population files and supported year range.
itapop_release_url <- "https://github.com/giovannitinervia9/itapop/releases/download/v0.1.0-data"
itapop_years <- 2002:2026

itapop_columns <- c(
  "year", "region_code", "province_code", "municipality_code", "citizenship",
  "sex", "age", "resident_population_jan_1", "average_population", "estimated"
)

itapop_cache_dir <- function() {
  tools::R_user_dir("itapop", which = "cache")
}

# Loads a built-in `{itapop}` dataset without requiring the package to be attached.
itapop_dataset <- function(name) {
  env <- new.env(parent = emptyenv())
  utils::data(list = name, package = "itapop", envir = env)
  data.table::as.data.table(env[[name]])
}

check_years <- function(years) {
  if (!is.numeric(years) || length(years) == 0 || anyNA(years) || any(years != round(years))) {
    stop("`years` must be a non-empty numeric vector of whole years.", call. = FALSE)
  }
  bad <- setdiff(years, itapop_years)
  if (length(bad)) {
    stop(sprintf("No data available for year(s) %s. Supported years are %d-%d.",
                 paste(bad, collapse = ", "), min(itapop_years), max(itapop_years)), call. = FALSE)
  }
  as.integer(sort(unique(years)))
}

check_flag <- function(x, name) {
  if (!is.logical(x) || length(x) != 1 || is.na(x)) {
    stop(sprintf("`%s` must be a single logical value (TRUE or FALSE).", name), call. = FALSE)
  }
  invisible(x)
}

# Variables referenced through data.table non-standard evaluation.
utils::globalVariables(c(
  "resident_population_jan_1", "region_name", "i.region_name", "province_name", "i.province_name",
  "province_abbreviation", "i.province_abbreviation", "municipality_name", "i.municipality_name",
  "from_year", "to_year", "x.municipality_code", ".", "estimated", ".n_estimated"
))
