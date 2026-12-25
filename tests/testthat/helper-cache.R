# Puts small fake data files in a temporary cache and in the list of release files,
# so the tests never touch the network. The municipalities are Milano (15146) and
# Baranzate (15250), estimated before 2004 as in the real data; with `napoli = TRUE`,
# also Napoli (63049), in another province and region. `years` gives the population
# files; `other` is a named list with the data of further files.
local_fake_cache <- function(years = integer(), napoli = FALSE, other = list(), env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(R_USER_CACHE_DIR = root, .local_envir = env)
  dir <- tools::R_user_dir("itapop", which = "cache")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  data <- c(stats::setNames(lapply(years, fake_year, napoli = napoli), sprintf("population_%d.qs2", years)), other)
  for (f in names(data)) qs2::qs_save(data[[f]], file.path(dir, f))
  # Files of the release that are not in the cache keep a sum that never matches.
  tab <- data.frame(file = release_files$file, bytes = 2^20, md5 = "none")
  pos <- match(names(data), tab$file)
  tab$md5[pos] <- unname(tools::md5sum(file.path(dir, names(data))))
  testthat::local_mocked_bindings(release_table = function() tab, .package = "itapop", .env = env)
  dir
}

fake_areas <- function(code) {
  list(region_code = ifelse(code == 63049L, 15L, 3L), province_code = ifelse(code == 63049L, 263L, 215L))
}

fake_year <- function(y, napoli = FALSE) {
  codes <- c(15146L, 15250L, if (napoli) 63049L)
  g <- expand.grid(age = 0:100, sex = c("female", "male"), citizenship = c("italian", "foreign"),
                   municipality_code = codes, stringsAsFactors = FALSE)
  # Values differ by municipality, citizenship, sex and age, so that a dimension
  # dropped by mistake or a mean taken instead of a sum changes the results.
  base <- c(`15146` = 100L, `15250` = 10L, `63049` = 50L)
  pop <- unname(base[as.character(g$municipality_code)]) - ifelse(g$citizenship == "foreign", 5L, 0L) +
    ifelse(g$sex == "male", 2L, 0L) + g$age %% 7L
  avg <- if (y == 2026) rep(NA_real_, length(pop)) else pop + 0.5
  data.table::data.table(
    year = as.integer(y),
    region_code = fake_areas(g$municipality_code)$region_code,
    province_code = fake_areas(g$municipality_code)$province_code,
    municipality_code = g$municipality_code,
    citizenship = factor(g$citizenship, levels = c("italian", "foreign")),
    sex = factor(g$sex, levels = c("female", "male")),
    age = as.integer(g$age),
    population_jan_1 = as.integer(pop),
    average_population = avg,
    estimated = y < 2004 & g$municipality_code != 63049L
  )
}

# Two years of balance: Baranzate has no values in 2003, and the last two items are
# missing in both years, as in the real data before 2019.
fake_balance <- function() {
  g <- expand.grid(sex = c("female", "male"), citizenship = c("italian", "foreign"),
                   municipality_code = c(15146L, 15250L), year = 2003:2004, stringsAsFactors = FALSE)
  items <- dataset_spec(istat_balance())$values
  out <- data.table::data.table(
    year = g$year, region_code = 3L, province_code = 215L, municipality_code = g$municipality_code,
    citizenship = factor(g$citizenship, levels = c("italian", "foreign")), sex = factor(g$sex, levels = c("female", "male"))
  )
  for (i in seq_along(items)) out[[items[i]]] <- seq_len(nrow(g)) * 10L + i
  out$territorial_change <- out$statistical_adjustment <- NA_integer_
  out$before_split <- g$year == 2003
  for (v in items) out[[v]][g$year == 2003 & g$municipality_code == 15250L] <- NA_integer_
  out
}

# Milano has residents from three countries, Napoli from Italy only, and Baranzate
# no data.
fake_origin <- function(y = 2003L) {
  out <- data.table::data.table(
    municipality_code = rep(c(15146L, 15250L, 63049L), c(5, 2, 2)),
    country_code = c(100L, 100L, 235L, 235L, 436L, NA, NA, 100L, 100L),
    sex = factor(c("female", "male")[c(1, 2, 1, 2, 2, 1, 2, 1, 2)], levels = c("female", "male")),
    population_jan_1 = c(50L, 40L, 7L, 5L, 3L, NA, NA, 30L, 20L)
  )
  data.table::data.table(year = y, region_code = fake_areas(out$municipality_code)$region_code,
                         province_code = fake_areas(out$municipality_code)$province_code, out,
                         incomplete = FALSE, before_split = out$municipality_code != 63049L)
}

fake_marital <- function(y = 2020L) {
  g <- expand.grid(age = 0:100, sex = c("female", "male"), municipality_code = c(15146L, 15250L), stringsAsFactors = FALSE)
  adult <- as.integer(g$age >= 18)
  out <- data.table::data.table(year = y, region_code = 3L, province_code = 215L, municipality_code = g$municipality_code,
                                sex = factor(g$sex, levels = c("female", "male")), age = g$age, single = 10L + g$age %% 3L,
                                married = 4L * adult, divorced = 2L * adult, widowed = 1L * adult, before_split = FALSE)
  miss <- g$municipality_code == 15250L
  for (v in marital_statuses) out[[v]][miss] <- NA_integer_
  out$before_split <- miss
  out
}

fake_households <- function() {
  data.table::data.table(year = rep(2019:2020, each = 2), region_code = 3L, province_code = 215L,
                         municipality_code = rep(c(15146L, 15250L), 2), households = c(100L, 10L, 100L, NA),
                         household_population = c(200L, 40L, 210L, NA), institutional_households = c(2L, 0L, 2L, NA),
                         institutional_population = c(30L, 0L, 25L, NA), before_split = c(FALSE, FALSE, TRUE, TRUE))
}

# All the breakdowns of the population.
full_detail <- function(...) istat_population(by = c("citizenship", "sex", "age"), ...)

# Two years of education and employment: Baranzate has no data in the first one.
fake_census <- function(categories, ages, years) {
  g <- expand.grid(age_group = ages, sex = c("female", "male"), municipality_code = c(15146L, 15250L), year = years,
                   stringsAsFactors = FALSE)
  out <- data.table::data.table(year = g$year, region_code = 3L, province_code = 215L, municipality_code = g$municipality_code,
                                sex = factor(g$sex, levels = c("female", "male")),
                                age_group = factor(g$age_group, levels = ages, ordered = TRUE))
  miss <- g$year == years[1] & g$municipality_code == 15250L
  for (i in seq_along(categories)) {
    out[[categories[i]]] <- ifelse(miss, NA_integer_, seq_len(nrow(g)) * 10L + i)
  }
  out$before_split <- g$year == years[1]
  out
}

# Napoli has a hidden value in the second class.
fake_income_class <- function(y = 2024L) {
  code <- rep(c(15146L, 63049L), each = 2)
  data.table::data.table(year = y, region_code = fake_areas(code)$region_code, province_code = fake_areas(code)$province_code,
                         municipality_code = code,
                         income_class = factor(rep(c("0-10000", "120000+"), 2), levels = c("0-10000", "120000+"), ordered = TRUE),
                         taxpayers = c(10L, 5L, 20L, NA), income = c(5e4, 3e9, 1e5, NA),
                         incomplete = c(FALSE, FALSE, FALSE, TRUE), before_split = FALSE)
}

fake_income_total <- function() {
  data.table::data.table(year = 2022:2023, region_code = 3L, province_code = 215L, municipality_code = 15146L,
                         taxpayers = c(15L, 16L), total_income = c(NA, 4e9), total_income_taxpayers = c(NA, 14L),
                         taxable_income = c(2e9, 3e9), taxable_income_taxpayers = c(12L, 13L), net_tax = c(5e8, 6e8),
                         net_tax_taxpayers = c(10L, 11L),
                         before_split = FALSE)
}

# Milano is made of municipalities of two classes in 2021. Baranzate has no data in 2021
# and residents without a class in 2022.
fake_fragility <- function() {
  code <- c(15146L, 15146L, 15250L, 63049L, 15146L, 15250L, 63049L)
  data.table::data.table(year = rep(2021:2022, c(4, 3)), region_code = fake_areas(code)$region_code,
                         province_code = fake_areas(code)$province_code, municipality_code = code,
                         fragility_class = c(1L, 9L, NA, 9L, 1L, NA, 1L),
                         population_dec_31 = c(100L, 20L, NA, 50L, 120L, 7L, 60L),
                         fragility_index = c(95, 110, NA, 117, 96, NA, 99),
                         before_split = c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE))
}

# Two lists of the same party in Milano, no votes in Baranzate, and a list without a
# candidate in Napoli.
fake_votes <- function(y = 2023L) {
  code <- c(15146L, 15146L, 15146L, 15250L, 63049L)
  data.table::data.table(year = y, region_code = fake_areas(code)$region_code, province_code = fake_areas(code)$province_code,
                         municipality_code = code, party = c("PD", "PD", "FDI", NA, "PD"),
                         list = c("PD", "PD - ALTRI", "FRATELLI D'ITALIA", NA, "PD"),
                         candidate = c("ROSSI", "ROSSI", "BIANCHI", NA, NA), votes = c(30L, 10L, 60L, NA, 100L),
                         before_split = code != 63049L)
}

# Napoli has no voters.
fake_turnout <- function(y = 2023L) {
  code <- c(15146L, 15250L, 63049L)
  data.table::data.table(year = y, region_code = fake_areas(code)$region_code, province_code = fake_areas(code)$province_code,
                         municipality_code = code, electors = c(200L, NA, 300L), electors_male = c(90L, NA, 140L),
                         voters = c(120L, NA, NA), voters_male = c(50L, NA, NA), blank_ballots = c(5L, NA, 4L),
                         valid_votes = c(110L, NA, 105L), list_votes = c(100L, NA, 100L),
                         incomplete = c(FALSE, FALSE, TRUE), before_split = code != 63049L)
}
