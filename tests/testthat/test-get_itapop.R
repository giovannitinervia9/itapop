test_that("totals are the same at every geographic level and breakdown", {
  local_fake_cache(2024)
  full <- get_itapop(full_detail(), 2024)
  expected <- sum(full$population_jan_1)
  for (lvl in c("municipality", "province", "region", "national")) {
    for (b in list(c("citizenship", "sex", "age"), NULL, c("sex", "age"))) {
      res <- get_itapop(istat_population(by = b), 2024, geo_level = lvl)
      expect_equal(sum(res$population_jan_1), expected)
      expect_false(anyDuplicated(res[setdiff(names(res), c("population_jan_1", "average_population"))]) > 0)
    }
  }
})

test_that("the last year keeps average_population as NA instead of 0", {
  local_fake_cache(c(2025, 2026))
  res <- get_itapop(istat_population(), 2025:2026, geo_level = "national")
  expect_equal(res$year, c(2025L, 2026L))
  expect_false(is.na(res$average_population[1]))
  expect_true(is.na(res$average_population[2]))
})

test_that("estimated rows are flagged at municipality level only", {
  local_fake_cache(c(2003, 2004))
  mun <- get_itapop(istat_population(), 2003:2004)
  expect_identical(mun$estimated, c(TRUE, TRUE, FALSE, FALSE))
  expect_false(anyNA(mun$population_jan_1))
  prov <- get_itapop(istat_population(), 2003, geo_level = "province")
  expect_false("estimated" %in% names(prov))
  expect_false(any(grepl("^\\.n_", names(mun))))
})

test_that("duplicated years are not counted twice", {
  local_fake_cache(2024)
  once <- get_itapop(istat_population(), 2024, geo_level = "national")
  twice <- get_itapop(istat_population(), c(2024, 2024), geo_level = "national")
  expect_identical(once, twice)
})

test_that("names are added next to their codes", {
  local_fake_cache(2024)
  res <- get_itapop(istat_population(), 2024)
  expect_identical(tail(names(res), 3), c("population_jan_1", "average_population", "estimated"))
  expect_identical(names(res)[1:8], c("year", "region_code", "region_name", "province_code", "province_name",
                                      "province_abbreviation", "municipality_code", "municipality_name"))
  expect_identical(res$municipality_name, c("Milano", "Baranzate"))
  expect_identical(unique(res$region_name), "Lombardia")
})

test_that("as_data_frame controls the class", {
  local_fake_cache(2024)
  expect_s3_class(get_itapop(full_detail(), 2024, geo_level = "national"), "data.frame")
  expect_false(inherits(get_itapop(full_detail(), 2024, geo_level = "national"), "data.table"))
  expect_s3_class(get_itapop(full_detail(), 2024, geo_level = "national", as_data_frame = FALSE), "data.table")
})

test_that("missing years give a warning, and no data gives NULL", {
  local_fake_cache(2024)
  expect_warning(res <- suppressMessages(get_itapop(full_detail(), 2023:2024, geo_level = "national")), "2023")
  expect_setequal(unique(res$year), 2024L)
  expect_null(suppressMessages(get_itapop(full_detail(), 2023)))
})

test_that("invalid arguments are rejected", {
  expect_error(get_itapop(full_detail(), 2001), "No data available for year")
  expect_error(get_itapop(full_detail(), "2024"), "whole years")
  expect_error(get_itapop(istat_population(), 2024, include_names = NA), "TRUE or FALSE")
  expect_error(get_itapop(istat_population(), 2024, download = "yes"), "TRUE, FALSE or NULL")
  expect_error(get_itapop(full_detail(), 2024, geo_level = "city"))
})

test_that("`by` keeps exactly the requested columns, in the same order", {
  local_fake_cache(2024)
  size <- c(sex = 2, citizenship = 2, age = 101)
  for (by in list(NULL, "sex", "citizenship", "age", c("age", "sex"), c("citizenship", "age"), c("sex", "citizenship", "age"))) {
    res <- get_itapop(istat_population(by = by), 2024, geo_level = "national")
    expect_identical(names(res), c("year", by, "population_jan_1", "average_population"))
    expect_equal(nrow(res), prod(size[by]))
  }
  res <- get_itapop(istat_population(by = c("age", "sex")), 2024, geo_level = "national")
  expect_identical(res$age[1:4], c(0L, 0L, 1L, 1L))
})

test_that("aggregated values equal the sums of the detailed data", {
  local_fake_cache(2024)
  raw <- fake_year(2024)
  nat <- get_itapop(istat_population(), 2024, geo_level = "national")
  expect_equal(nat$population_jan_1, sum(raw$population_jan_1))
  expect_equal(nat$average_population, sum(raw$average_population))
  by_sex <- get_itapop(istat_population(by = "sex"), 2024, geo_level = "region")
  expect_equal(by_sex$population_jan_1[by_sex$sex == "male"], sum(raw$population_jan_1[raw$sex == "male"]))
  cell <- get_itapop(full_detail(), 2024)
  pick <- cell$municipality_code == 15146 & cell$citizenship == "foreign" & cell$sex == "male" & cell$age == 10
  expect_identical(cell$population_jan_1[pick], 100L - 5L + 2L + 3L)
})

test_that("several years give the same result as each year on its own", {
  local_fake_cache(c(2023, 2024))
  both <- get_itapop(istat_population(by = c("citizenship", "sex")), 2023:2024, geo_level = "province")
  one <- rbind(get_itapop(istat_population(by = c("citizenship", "sex")), 2023, geo_level = "province"),
               get_itapop(istat_population(by = c("citizenship", "sex")), 2024, geo_level = "province"))
  expect_equal(both, one)
})

test_that("names match the geographic level", {
  local_fake_cache(2024)
  prov <- get_itapop(istat_population(), 2024, geo_level = "province")
  expect_identical(names(prov)[1:6], c("year", "region_code", "region_name", "province_code", "province_name",
                                       "province_abbreviation"))
  expect_identical(prov$province_name, "Milano")
  reg <- get_itapop(istat_population(), 2024, geo_level = "region")
  expect_identical(names(reg)[1:3], c("year", "region_code", "region_name"))
  expect_false(any(grepl("^province|^municipality", names(reg))))
  nat <- get_itapop(istat_population(), 2024, geo_level = "national")
  expect_identical(names(nat), c("year", "population_jan_1", "average_population"))
  bare <- get_itapop(istat_population(), 2024, include_names = FALSE)
  expect_false(any(grepl("_name$", names(bare))))
})
