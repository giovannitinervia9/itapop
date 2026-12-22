test_that("constructors check their options", {
  expect_identical(istat_population(by = c("age", "sex", "age"))@by, c("age", "sex"))
  expect_identical(istat_population()@by, character())
  expect_error(istat_population(by = "gender"), "accepts \"sex\", \"citizenship\", \"age\", not \"gender\"")
  expect_error(istat_balance(by = "age"), "istat_balance\\(\\) accepts \"sex\", \"citizenship\", not \"age\"")
  expect_error(istat_population(by = 1), "character vector")
  expect_error(istat_population(by = NA_character_), "without missing values")
  expect_error(istat_origin(type = "residence"))
  expect_error(istat_origin(countries = "Atlantide"), "Unknown country name\\(s\\) in `countries`")
  expect_error(istat_origin(countries = 1), "Unknown country code\\(s\\) in `countries`: 1")
  expect_identical(istat_origin(countries = c("romania", "Marocco", "ROMANIA"))@countries, c(235L, 436L))
  expect_identical(istat_origin(countries = 235)@countries, 235L)
})

test_that("changed objects are validated again", {
  x <- istat_balance()
  expect_error(x@by <- "age", "must contain only")
  y <- istat_households()
  expect_error(y@by <- "sex", "must be empty")
})

test_that("printing describes the request", {
  expect_output(print(istat_population()), "<istat_population> .*2002-2026.*none \\(totals\\)")
  expect_output(print(istat_population(by = "age", age_breaks = c(0, 65))), "Age groups: 0-64, 65\\+")
  expect_output(print(istat_origin(type = "birth", countries = "Romania")), "country of birth.*Countries:  Romania")
  expect_output(print(istat_households()), "2019-2025")
})

test_that("get_itapop accepts only dataset objects", {
  local_fake_cache(2024)
  expect_error(get_itapop(2024), "istat_\\*\\(\\) function")
  expect_error(get_itapop("population", 2024), "istat_\\*\\(\\) function")
  expect_error(get_itapop(mean, 2024), "istat_\\*\\(\\) function")
  expect_error(get_itapop(istat_population()), "`years` is required. Available years are 2002-2026")
  expect_identical(get_itapop(istat_population, 2024), get_itapop(istat_population(), 2024))
})

test_that("each dataset has its own years", {
  expect_error(get_itapop(istat_balance(), 2026), "year\\(s\\) 2026. Available years are 2002-2025")
  expect_error(get_itapop(istat_marital_status(), 2018), "2019-2026")
  expect_error(download_itapop(istat_households(), 2018), "2019-2025")
})

test_that("the balance is summed by area and breakdown", {
  bal <- fake_balance()
  local_fake_cache(other = list(balance.qs2 = bal))
  res <- get_itapop(istat_balance(), 2003:2004)
  expect_identical(names(res), c("year", "region_code", "region_name", "province_code", "province_name", "province_abbreviation",
                                 "municipality_code", "municipality_name", dataset_spec(istat_balance())$values, "before_split"))
  expect_identical(res$births, c(sum(bal$births[1:4]), NA, sum(bal$births[9:12]), sum(bal$births[13:16])))
  expect_identical(res$before_split, c(TRUE, TRUE, FALSE, FALSE))
  expect_true(all(is.na(res$territorial_change)))
  nat <- get_itapop(istat_balance(by = "citizenship"), 2003, geo_level = "national")
  expect_identical(as.character(nat$citizenship), c("italian", "foreign"))
  expect_identical(nat$deaths, c(sum(bal$deaths[1:2]), sum(bal$deaths[3:4])))
  expect_identical(unique(get_itapop(istat_balance(), 2004)$year), 2004L)
})

test_that("countries are summed, filtered and named", {
  local_fake_cache(other = list(origin_citizenship_2003.qs2 = fake_origin()))
  res <- get_itapop(istat_origin(), 2003)
  expect_identical(res$country_code, c(100L, 235L, 436L, NA, 100L))
  expect_identical(res$country_name, c("Italia", "Romania", "Marocco", NA, "Italia"))
  expect_identical(res$population_jan_1, c(90L, 12L, 3L, NA, 50L))
  nat <- get_itapop(istat_origin(by = c("sex", "country")), 2003, geo_level = "national")
  expect_identical(names(nat), c("year", "sex", "country_code", "country_name", "population_jan_1"))
  expect_identical(nat$population_jan_1, c(80L, 7L, 60L, 5L, 3L))
  ro <- get_itapop(istat_origin(countries = "Romania"), 2003)
  expect_identical(ro$municipality_code, c(15146L, 15250L))
  expect_identical(ro$population_jan_1, c(12L, NA))
  # Without a breakdown by country, areas without the chosen countries have zero.
  tot <- get_itapop(istat_origin(by = NULL, countries = c("Romania", "Marocco")), 2003)
  expect_identical(tot$population_jan_1, c(15L, NA, 0L))
  expect_message(expect_null(get_itapop(istat_origin(type = "birth"), 2003)), "missing from the cache")
})

test_that("marital statuses become rows and sum to the total", {
  raw <- fake_marital()
  local_fake_cache(other = list(marital_status_2020.qs2 = raw))
  res <- get_itapop(istat_marital_status(), 2020)
  expect_identical(as.character(res$marital_status), rep(c("single", "married", "divorced", "widowed"), 2))
  expect_identical(res$population_jan_1[1:4], c(sum(raw$single, na.rm = TRUE), 166L * 4L, 166L * 2L, 166L))
  expect_true(all(is.na(res$population_jan_1[5:8])) && all(res$before_split[5:8]))
  tot <- get_itapop(istat_marital_status(by = NULL), 2020)
  expect_identical(tot$population_jan_1, c(sum(res$population_jan_1[1:4]), NA))
  grp <- get_itapop(istat_marital_status(by = c("sex", "age", "marital_status"), age_breaks = c(0, 18)), 2020, "province")
  expect_identical(names(grp)[7:10], c("sex", "age_group", "marital_status", "population_jan_1"))
  expect_identical(nrow(grp), 16L)
  expect_identical(grp$population_jan_1[grp$sex == "male" & grp$marital_status == "married"], c(0L, 83L * 4L))
  by_age <- get_itapop(istat_marital_status(by = "age", age_breaks = c(0, 18)), 2020, "national")
  expect_identical(sum(by_age$population_jan_1), tot$population_jan_1[1])
})

test_that("average household size is computed after summing", {
  local_fake_cache(other = list(households.qs2 = fake_households()))
  prov <- get_itapop(istat_households(), 2019:2020, geo_level = "province")
  expect_equal(prov$average_household_size, c(240 / 110, 210 / 100))
  expect_identical(tail(names(prov), 5), c("households", "household_population", "average_household_size",
                                           "institutional_households", "institutional_population"))
  mun <- get_itapop(istat_households(), 2020)
  expect_identical(mun$average_household_size, c(2.1, NA))
})
