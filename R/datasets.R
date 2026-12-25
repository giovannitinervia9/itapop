# Datasets -----------------------------------------------------------------------
# Each dataset is an S7 class derived from `itapop_dataset`. An object holds
# the options chosen by the user; dataset_spec() describes the files behind it.
# get_itapop() works with any class that has a dataset_spec() method, so a new
# dataset needs a class, a constructor (R/constructors.R), that method and, only
# when its data need special treatment, prepare_data() and finish_data() methods.

# The validator also covers options changed after creation, such as `x@by <- "foo"`.
itapop_dataset <- S7::new_class("itapop_dataset",
  package = "itapop", abstract = TRUE,
  properties = list(by = S7::class_character),
  validator = function(self) {
    spec <- dataset_spec(self)
    dims <- spec$dims
    if (anyDuplicated(self@by) || !all(self@by %in% dims)) {
      if (length(dims)) paste("@by must contain only", quote_all(dims), "without repetitions") else "@by must be empty"
    } else if (isTRUE(spec$one_dim) && length(self@by) > 1) {
      "@by must contain at most one breakdown"
    }
  }
)

# The options of a class are checked with the functions used by its constructor, also
# when they are changed after creation. A check on a single property also runs before
# the validator above, which needs valid properties to describe the dataset.
error_text <- function(expr) {
  tryCatch({
    expr
    NULL
  }, error = conditionMessage)
}

optional_integer <- S7::new_union(NULL, S7::class_integer)

age_validator <- function(self) error_text(check_age_breaks(self@age_breaks, self@by))

population_class <- S7::new_class("istat_population", package = "itapop", parent = itapop_dataset,
                                  properties = list(age_breaks = optional_integer), validator = age_validator)
balance_class <- S7::new_class("istat_balance", package = "itapop", parent = itapop_dataset)
origin_class <- S7::new_class("istat_origin", package = "itapop", parent = itapop_dataset,
                              properties = list(
                                type = S7::new_property(S7::class_character, validator = function(value) {
                                  error_text(check_choice(value, origin_types, "type"))
                                }),
                                countries = S7::new_property(optional_integer, validator = function(value) {
                                  error_text(check_countries(value))
                                })
                              ))
marital_class <- S7::new_class("istat_marital_status", package = "itapop", parent = itapop_dataset,
                               properties = list(age_breaks = optional_integer), validator = age_validator)
households_class <- S7::new_class("istat_households", package = "itapop", parent = itapop_dataset)
education_class <- S7::new_class("istat_education", package = "itapop", parent = itapop_dataset)
employment_class <- S7::new_class("istat_employment", package = "itapop", parent = itapop_dataset)
fragility_class <- S7::new_class("istat_fragility", package = "itapop", parent = itapop_dataset,
                                 properties = list(base = S7::new_property(S7::class_integer, validator = function(value) {
                                   error_text(check_base(value))
                                 })))
income_class <- S7::new_class("mef_income", package = "itapop", parent = itapop_dataset)
election_class <- S7::new_class("eligendo_elections", package = "itapop", parent = itapop_dataset,
                                properties = list(election = S7::new_property(S7::class_character, validator = function(value) {
                                  error_text(check_choice(value, names(election_years), "election"))
                                })))

# Descriptions ---------------------------------------------------------------------

# Describes a dataset with a list of:
#   title  short description;
#   years  available years;
#   dims   breakdowns accepted by `by`;
#   values columns summed over areas and breakdowns;
#   flag   column marking municipalities with special treatment;
#   file   function giving the name of the file with the data of each year;
#   wide   optional breakdown stored with one column per category, a list with its
#          name (`dim`) and the name of the column of counts (`value`);
#   marks  optional logical columns that are also kept above the municipal level;
#   one_dim  TRUE when `by` accepts a single breakdown.
dataset_spec <- S7::new_generic("dataset_spec", "x")

S7::method(dataset_spec, population_class) <- function(x) {
  list(title = "Resident population on 1 January", years = 2002:2026, dims = c("sex", "citizenship", "age"),
       values = c("population_jan_1", "average_population"), flag = "estimated",
       file = function(year) sprintf("population_%d.qs2", year))
}

S7::method(dataset_spec, balance_class) <- function(x) {
  list(title = "Demographic balance", years = 2002:2025, dims = c("sex", "citizenship"),
       values = c("population_jan_1", "births", "deaths", "internal_in", "internal_out", "foreign_in", "foreign_out",
                  "citizenship_change", "territorial_change", "statistical_adjustment", "population_dec_31"),
       flag = "before_split", file = function(year) rep("balance.qs2", length(year)))
}

S7::method(dataset_spec, origin_class) <- function(x) {
  type <- x@type
  list(title = sprintf("Resident population on 1 January by country of %s", type), years = 2002:2026,
       dims = c("country", "sex"), values = "population_jan_1", flag = "before_split", marks = "incomplete",
       file = function(year) sprintf("origin_%s_%d.qs2", type, year))
}

marital_statuses <- c("single", "married", "divorced", "widowed")

S7::method(dataset_spec, marital_class) <- function(x) {
  list(title = "Resident population on 1 January by marital status", years = 2019:2026,
       dims = c("marital_status", "sex", "age"), values = marital_statuses, flag = "before_split",
       wide = list(dim = "marital_status", value = "population_jan_1"),
       file = function(year) sprintf("marital_status_%d.qs2", year))
}

S7::method(dataset_spec, households_class) <- function(x) {
  list(title = "Households on 31 December", years = 2019:2025, dims = character(),
       values = c("households", "household_population", "institutional_households", "institutional_population"),
       flag = "before_split", file = function(year) rep("households.qs2", length(year)))
}

education_levels <- c("none", "primary", "lower_secondary", "upper_secondary", "bachelor", "master_or_phd")

S7::method(dataset_spec, education_class) <- function(x) {
  list(title = "Residents aged 9 and over by educational attainment on 31 December", years = 2018:2025,
       dims = c("education", "sex", "age"), values = education_levels, flag = "before_split",
       wide = list(dim = "education", value = "population_dec_31"),
       file = function(year) rep("education.qs2", length(year)))
}

activity_statuses <- c("employed", "unemployed", "retired", "student", "homemaker", "other")

S7::method(dataset_spec, employment_class) <- function(x) {
  list(title = "Residents aged 15 and over by activity status on 31 December", years = c(2018:2019, 2021:2025),
       dims = c("activity_status", "sex", "age"), values = activity_statuses, flag = "before_split",
       wide = list(dim = "activity_status", value = "population_dec_31"),
       file = function(year) rep("employment.qs2", length(year)))
}

# The series of the two reference years are not comparable, so each has its own file.
S7::method(dataset_spec, fragility_class) <- function(x) {
  base <- x@base
  list(title = sprintf("Residents on 31 December and municipal fragility index (Italy in %d is about 100)", base),
       years = if (base == 2021L) 2021:2023 else c(2018:2019, 2021:2022),
       dims = "fragility_class", values = c("population_dec_31", "fragility_index", "index_weight"), flag = "before_split",
       file = function(year) rep(sprintf("fragility_%d.qs2", base), length(year)))
}

# Classes and sources of income are separate tables of the same taxpayers, so each
# has its own file and they cannot be combined.
S7::method(dataset_spec, income_class) <- function(x) {
  dims <- c("income_class", "income_source")
  by <- intersect(x@by, dims)
  detail <- length(by) > 0
  list(title = "Income tax returns", years = 2002:2024, dims = dims, one_dim = TRUE,
       values = if (detail) c("taxpayers", "income") else c("taxpayers", "total_income", "total_income_taxpayers", "taxable_income",
                                                            "taxable_income_taxpayers", "net_tax", "net_tax_taxpayers"),
       flag = "before_split", marks = if (detail) "incomplete",
       file = function(year) rep(paste0(if (detail) by[1] else "income_total", ".qs2"), length(year)))
}

election_years <- list(
  camera = c(2006L, 2008L, 2013L, 2018L, 2022L),
  senato = c(2006L, 2008L, 2013L, 2018L, 2022L),
  europee = c(2004L, 2009L, 2014L, 2019L, 2024L),
  regionali = c(1995L, 2000L, 2001L, 2005L, 2006L, 2008L, 2010:2015, 2017:2021, 2023:2025)
)

# Votes and turnout are in separate files: electors and voters belong to no list.
# `turnout_base` is only used to calculate the turnout.
S7::method(dataset_spec, election_class) <- function(x) {
  election <- x@election
  detail <- length(x@by) > 0
  what <- c(camera = "elections of the Chamber of Deputies", senato = "elections of the Senate",
            europee = "European elections", regionali = "regional elections")[[election]]
  list(title = paste(if (detail) "Votes in the" else "Electors and voters in the", what), years = election_years[[election]],
       dims = c("party", "list", if (election == "regionali") "candidate"),
       values = if (detail) "votes" else c("electors", "electors_male", "voters", "voters_male", "turnout", "turnout_base",
                                           "blank_ballots", "valid_votes", "list_votes"),
       flag = "before_split", marks = if (!detail) "incomplete",
       file = function(year) rep(sprintf("election_%s_%s.qs2", if (detail) "votes" else "turnout", election), length(year)))
}

# Special treatment ------------------------------------------------------------------

# Changes the detailed data of one file before they are summed.
prepare_data <- S7::new_generic("prepare_data", "x", function(x, dt) S7::S7_dispatch())
S7::method(prepare_data, itapop_dataset) <- function(x, dt) dt

add_age_groups <- function(x, dt) {
  if (!is.null(x@age_breaks)) dt[, age_group := age_to_group(age, x@age_breaks)]
  dt
}
S7::method(prepare_data, population_class) <- add_age_groups
S7::method(prepare_data, marital_class) <- add_age_groups

# Rows with a missing country stand for municipalities without data and are kept.
# Without a breakdown by country, the other countries count as zero instead of
# being dropped, so that areas without residents from the chosen ones are returned.
# With it, the other countries of the municipalities marked as incomplete get code 0,
# so that finish_data() can mark their areas before dropping them.
S7::method(prepare_data, origin_class) <- function(x, dt) {
  if (is.null(x@countries)) return(dt)
  if ("country" %in% x@by) {
    dt <- dt[is.na(country_code) | country_code %in% x@countries | dt$incomplete]
    return(dt[!is.na(country_code) & !country_code %in% x@countries, country_code := 0L])
  }
  dt[!is.na(country_code) & !country_code %in% x@countries, population_jan_1 := 0L]
}

# Completes the summed data. `area_cols` are the year and area columns, `group_cols`
# the breakdowns.
finish_data <- S7::new_generic("finish_data", "x", function(x, agg, area_cols, group_cols) S7::S7_dispatch())
S7::method(finish_data, itapop_dataset) <- function(x, agg, area_cols, group_cols) agg

# A municipality without data or with wrong data affects every country and sex, so all
# the rows of its area are marked. In an area, the row without a country is needed only
# when it is the only one.
S7::method(finish_data, origin_class) <- function(x, agg, area_cols, group_cols) {
  agg[, "incomplete" := lapply(.SD, any), by = area_cols, .SDcols = "incomplete"]
  if (!"country_code" %in% group_cols) return(agg)
  agg <- agg[is.na(country_code) | country_code != 0L]
  drop_empty(agg, is.na(agg$country_code), area_cols)
}

# The index is averaged with the residents who have one as weights.
S7::method(prepare_data, fragility_class) <- function(x, dt) {
  dt[, index_weight := fifelse(is.na(fragility_index), NA_integer_, population_dec_31)]
  dt[, fragility_index := fragility_index * population_dec_31]
}

# Residents without a class are kept, but not the rows without residents.
S7::method(finish_data, fragility_class) <- function(x, agg, area_cols, group_cols) {
  agg[, fragility_index := fragility_index / index_weight]
  agg[, index_weight := NULL]
  drop_empty(agg, is.na(agg$population_dec_31), area_cols)
}

# Percentage of a total, `NA` instead of `NaN` when the total is zero.
percent <- function(x, total) 100 * x / fifelse(total > 0, as.numeric(total), NA_real_)

# The turnout of an area leaves out municipalities without electors or voters.
S7::method(prepare_data, election_class) <- function(x, dt) {
  if (length(x@by)) return(dt)
  dt[, turnout := fifelse(is.na(electors), NA_integer_, voters)]
  dt[, turnout_base := fifelse(is.na(voters), NA_integer_, electors)]
}

S7::method(finish_data, election_class) <- function(x, agg, area_cols, group_cols) {
  if (!length(x@by)) {
    agg[, turnout := percent(turnout, turnout_base)]
    agg[, turnout_base := NULL]
    return(agg)
  }
  agg <- drop_empty(agg, is.na(agg$votes), area_cols)
  agg[, vote_share := percent(votes, sum(votes)), by = area_cols]
  agg
}

# Drops the rows marked as `empty`, unless an area has no others.
drop_empty <- function(agg, empty, area_cols) {
  agg[, .empty := empty]
  agg[, .only_empty := all(.empty), by = area_cols]
  agg <- agg[!.empty | .only_empty]
  agg[, c(".empty", ".only_empty") := NULL]
  agg
}

S7::method(finish_data, households_class) <- function(x, agg, area_cols, group_cols) {
  agg[, average_household_size := fifelse(households > 0L, household_population / households, NA_real_)]
  setcolorder(agg, "average_household_size", after = "household_population")
  agg
}

# Turns the columns of a `wide` breakdown into rows, or into their total when the
# breakdown is not in `by`.
finish_wide <- function(x, agg, area_cols, group_cols) {
  spec <- dataset_spec(x)
  if (!spec$wide$dim %in% x@by) {
    m <- as.matrix(agg[, spec$values, with = FALSE])
    # Estimates with decimals add up to a whole number of residents.
    total <- as.integer(round(rowSums(m, na.rm = TRUE)))
    total[rowSums(!is.na(m)) == 0] <- NA
    agg[, (spec$values) := NULL]
    agg[, (spec$wide$value) := total]
    return(agg)
  }
  data.table::melt(agg, measure.vars = spec$values, variable.name = spec$wide$dim,
                   value.name = spec$wide$value, variable.factor = TRUE)
}
S7::method(finish_data, marital_class) <- finish_wide
S7::method(finish_data, education_class) <- finish_wide
S7::method(finish_data, employment_class) <- finish_wide

# Columns of the result for the breakdowns in `by`, in the same order. Datasets
# without `age_breaks` are published by age group only.
output_dims <- function(x) {
  dims <- x@by
  dims[dims == "country"] <- "country_code"
  if (has_age_groups(x) || !"age_breaks" %in% S7::prop_names(x)) dims[dims == "age"] <- "age_group"
  dims
}

# Columns of the files used for the breakdowns in `by`. A `wide` breakdown has
# separate columns, turned into rows by finish_data().
file_dims <- function(x) setdiff(output_dims(x), dataset_spec(x)$wide$dim)

has_age_groups <- function(x) {
  "age_breaks" %in% S7::prop_names(x) && !is.null(x@age_breaks) && "age" %in% x@by
}

# Printing ----------------------------------------------------------------------------

S7::method(print, itapop_dataset) <- function(x, ...) {
  spec <- dataset_spec(x)
  cat("<", sub("^.*::", "", class(x)[1]), "> ", spec$title, "\n", sep = "")
  cat("Years:      ", format_years(spec$years), "\n", sep = "")
  if (length(spec$dims)) {
    cat("Breakdowns: ", if (length(x@by)) paste(x@by, collapse = ", ") else "none (totals)", "\n", sep = "")
  }
  if (has_age_groups(x)) cat("Age groups: ", paste(age_group_labels(x@age_breaks), collapse = ", "), "\n", sep = "")
  if ("countries" %in% S7::prop_names(x) && !is.null(x@countries)) {
    tab <- itapop_table("countries")
    cat("Countries:  ", paste(tab$country_name[match(x@countries, tab$country_code)], collapse = ", "), "\n", sep = "")
  }
  invisible(x)
}

# Returns a dataset object. A constructor without parentheses, such as
# `istat_balance`, is called with its default options.
as_dataset <- function(x) {
  if (is.function(x)) {
    constructors <- list(istat_population, istat_balance, istat_origin, istat_marital_status, istat_households,
                         istat_education, istat_employment, istat_fragility, mef_income, eligendo_elections)
    if (any(vapply(constructors, identical, logical(1), x))) x <- x()
  }
  if (!S7::S7_inherits(x, itapop_dataset)) {
    stop("`dataset` must be created by an istat_*() function, mef_income() or eligendo_elections(), such as istat_population().",
         call. = FALSE)
  }
  S7::validate(x)
  x
}
