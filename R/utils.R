# Internal helper functions -------------------------------------------------------

# Loads a built-in `{itapop}` table without requiring the package to be attached.
itapop_table <- function(name) {
  env <- new.env(parent = emptyenv())
  utils::data(list = name, package = "itapop", envir = env)
  data.table::as.data.table(env[[name]])
}

check_years <- function(years, available) {
  if (!is.numeric(years) || length(years) == 0 || anyNA(years) || any(years != round(years))) {
    stop("`years` must be a non-empty numeric vector of whole years.", call. = FALSE)
  }
  bad <- setdiff(years, available)
  if (length(bad)) {
    stop(sprintf("No data available for year(s) %s. Available years are %s.",
                 paste(bad, collapse = ", "), format_years(available)), call. = FALSE)
  }
  as.integer(sort(unique(years)))
}

# Text with the ranges of consecutive years in `years`: "2018-2019, 2021-2025".
format_years <- function(years) {
  runs <- split(years, cumsum(c(1L, diff(years) != 1L)))
  paste(vapply(runs, function(r) paste(unique(range(r)), collapse = "-"), ""), collapse = ", ")
}

check_download <- function(download) {
  if (!is.null(download) && (!is.logical(download) || length(download) != 1 || is.na(download))) {
    stop("`download` must be TRUE, FALSE or NULL.", call. = FALSE)
  }
  invisible(download)
}

quote_all <- function(x) paste0("\"", x, "\"", collapse = ", ")

# Returns the breakdowns in `by`, checked against those of the constructor `fun`.
check_by <- function(by, dims, fun) {
  if (is.null(by)) return(character())
  if (!is.character(by) || anyNA(by)) {
    stop(sprintf("`by` in %s() must be NULL or a character vector without missing values.", fun), call. = FALSE)
  }
  bad <- setdiff(by, dims)
  if (length(bad)) {
    stop(sprintf("`by` in %s() accepts %s, not %s.", fun, quote_all(dims), quote_all(bad)), call. = FALSE)
  }
  unique(by)
}

check_flag <- function(x, name) {
  if (!is.logical(x) || length(x) != 1 || is.na(x)) {
    stop(sprintf("`%s` must be a single logical value (TRUE or FALSE).", name), call. = FALSE)
  }
  invisible(x)
}

# Checks that `x` is one of the strings in `choices`.
check_choice <- function(x, choices, name) {
  if (!is.character(x) || length(x) != 1 || !x %in% choices) {
    stop(sprintf("`%s` must be one of %s.", name, quote_all(choices)), call. = FALSE)
  }
  invisible(x)
}

origin_types <- c("citizenship", "birth")

# Codes of the countries chosen by code or name.
check_countries <- function(countries) {
  if (is.null(countries)) return(NULL)
  tab <- itapop_table("countries")
  match_values(countries, "countries", "country", tab$country_code, list(tab$country_name))
}

check_base <- function(base) {
  if (!is.numeric(base) || length(base) != 1 || !base %in% c(2021, 2018)) {
    stop("`base` must be 2021 or 2018.", call. = FALSE)
  }
  as.integer(base)
}

# Variables referenced through data.table non-standard evaluation.
utils::globalVariables(c(
  ".", "from_year", "to_year", "x.municipality_code", "year", "municipality_code", "country_code", "age",
  "age_group", "population_jan_1", "households", "household_population", "average_household_size", ".empty", ".only_empty",
  "fragility_index", "index_weight", "population_dec_31",
  "electors", "voters", "turnout", "turnout_base", "votes", "vote_share",
  "release_files"
))

check_age_breaks <- function(age_breaks, by) {
  if (is.null(age_breaks)) return(NULL)
  if (!"age" %in% by) {
    stop("`age_breaks` requires \"age\" in `by`.", call. = FALSE)
  }
  if (!is.numeric(age_breaks) || length(age_breaks) == 0 || anyNA(age_breaks) ||
      any(age_breaks != round(age_breaks))) {
    stop("`age_breaks` must be a numeric vector of whole ages without missing values.", call. = FALSE)
  }
  if (age_breaks[1] != 0) {
    stop("`age_breaks` must start at 0.", call. = FALSE)
  }
  if (any(diff(age_breaks) <= 0)) {
    stop("`age_breaks` must be strictly increasing.", call. = FALSE)
  }
  if (any(age_breaks > 100)) {
    stop("`age_breaks` must lie between 0 and 100.", call. = FALSE)
  }
  as.integer(age_breaks)
}

# Labels of the age groups that start at `age_breaks`: "0-14", "15-64", "65+".
# A group of a single age is labelled with that age alone, such as "0".
age_group_labels <- function(age_breaks) {
  upper <- c(age_breaks[-1] - 1L, NA)
  labels <- ifelse(upper == age_breaks, as.character(age_breaks), paste0(age_breaks, "-", upper))
  labels[length(labels)] <- paste0(age_breaks[length(age_breaks)], "+")
  labels
}

# Ordered factor with the age group of each single age.
age_to_group <- function(age, age_breaks) {
  idx <- findInterval(age, age_breaks)
  factor(age_group_labels(age_breaks)[idx], levels = age_group_labels(age_breaks), ordered = TRUE)
}
