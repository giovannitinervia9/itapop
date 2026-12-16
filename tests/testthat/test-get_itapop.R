test_that("totals are the same at every geographic level and breakdown", {
  local_fake_cache(2024)
  full <- get_itapop(2024)
  expected <- sum(full$resident_population_jan_1)
  for (lvl in c("municipality", "province", "region", "national")) {
    for (b in list(c(TRUE, TRUE, TRUE), c(FALSE, FALSE, FALSE), c(TRUE, FALSE, TRUE))) {
      res <- get_itapop(2024, geo_level = lvl, by_sex = b[1], by_citizenship = b[2], by_age = b[3])
      expect_equal(sum(res$resident_population_jan_1), expected)
      expect_false(anyDuplicated(res[setdiff(names(res), c("resident_population_jan_1", "average_population"))]) > 0)
    }
  }
})

test_that("the last year keeps average_population as NA instead of 0", {
  local_fake_cache(c(2025, 2026))
  res <- get_itapop(2025:2026, geo_level = "national", by_sex = FALSE, by_citizenship = FALSE, by_age = FALSE)
  expect_equal(res$year, c(2025L, 2026L))
  expect_false(is.na(res$average_population[1]))
  expect_true(is.na(res$average_population[2]))
})

test_that("estimated rows are flagged at municipality level only", {
  local_fake_cache(c(2003, 2004))
  mun <- get_itapop(2003:2004, by_sex = FALSE, by_citizenship = FALSE, by_age = FALSE)
  expect_identical(mun$estimated, c(TRUE, TRUE, FALSE, FALSE))
  expect_false(anyNA(mun$resident_population_jan_1))
  prov <- get_itapop(2003, geo_level = "province", by_sex = FALSE, by_citizenship = FALSE, by_age = FALSE)
  expect_false("estimated" %in% names(prov))
  expect_false(any(grepl("^\\.n_", names(mun))))
})

test_that("duplicated years are not counted twice", {
  local_fake_cache(2024)
  once <- get_itapop(2024, geo_level = "national", by_sex = FALSE, by_citizenship = FALSE, by_age = FALSE)
  twice <- get_itapop(c(2024, 2024), geo_level = "national", by_sex = FALSE, by_citizenship = FALSE, by_age = FALSE)
  expect_identical(once, twice)
})

test_that("names are added next to their codes", {
  local_fake_cache(2024)
  res <- get_itapop(2024, by_sex = FALSE, by_citizenship = FALSE, by_age = FALSE)
  expect_identical(tail(names(res), 3), c("resident_population_jan_1", "average_population", "estimated"))
  expect_identical(names(res)[1:8], c("year", "region_code", "region_name", "province_code", "province_name",
                                      "province_abbreviation", "municipality_code", "municipality_name"))
  expect_identical(res$municipality_name, c("Milano", "Baranzate"))
  expect_identical(unique(res$region_name), "Lombardia")
})

test_that("as_data_frame controls the class", {
  local_fake_cache(2024)
  expect_s3_class(get_itapop(2024, geo_level = "national"), "data.frame")
  expect_false(inherits(get_itapop(2024, geo_level = "national"), "data.table"))
  expect_s3_class(get_itapop(2024, geo_level = "national", as_data_frame = FALSE), "data.table")
})

test_that("missing years give a warning, and no data gives NULL", {
  local_fake_cache(2024)
  expect_warning(res <- suppressMessages(get_itapop(2023:2024, geo_level = "national")), "2023")
  expect_setequal(unique(res$year), 2024L)
  expect_null(suppressMessages(get_itapop(2023)))
})

test_that("invalid arguments are rejected", {
  expect_error(get_itapop(2001), "No data available for year")
  expect_error(get_itapop("2024"), "whole years")
  expect_error(get_itapop(2024, by_sex = NA), "TRUE or FALSE")
  expect_error(get_itapop(2024, geo_level = "city"))
})

test_that("each by_* flag keeps or drops exactly its own column", {
  local_fake_cache(2024)
  for (sx in c(TRUE, FALSE)) for (ct in c(TRUE, FALSE)) for (ag in c(TRUE, FALSE)) {
    res <- get_itapop(2024, geo_level = "national", by_sex = sx, by_citizenship = ct, by_age = ag)
    expect_identical(intersect(c("sex", "citizenship", "age"), names(res)), c("sex", "citizenship", "age")[c(sx, ct, ag)])
    expect_equal(nrow(res), 2^sx * 2^ct * 101^ag)
  }
})

test_that("aggregated values equal the sums of the detailed data", {
  local_fake_cache(2024)
  raw <- fake_year(2024)
  nat <- get_itapop(2024, geo_level = "national", by_sex = FALSE, by_citizenship = FALSE, by_age = FALSE)
  expect_equal(nat$resident_population_jan_1, sum(raw$resident_population_jan_1))
  expect_equal(nat$average_population, sum(raw$average_population))
  by_sex <- get_itapop(2024, geo_level = "region", by_citizenship = FALSE, by_age = FALSE)
  expect_equal(by_sex$resident_population_jan_1[by_sex$sex == "male"], sum(raw$resident_population_jan_1[raw$sex == "male"]))
  cell <- get_itapop(2024)
  pick <- cell$municipality_code == 15146 & cell$citizenship == "foreign" & cell$sex == "male" & cell$age == 10
  expect_identical(cell$resident_population_jan_1[pick], 100L - 5L + 2L + 3L)
})

test_that("several years give the same result as each year on its own", {
  local_fake_cache(c(2023, 2024))
  both <- get_itapop(2023:2024, geo_level = "province", by_age = FALSE)
  one <- rbind(get_itapop(2023, geo_level = "province", by_age = FALSE),
               get_itapop(2024, geo_level = "province", by_age = FALSE))
  expect_equal(both, one)
})

test_that("names match the geographic level", {
  local_fake_cache(2024)
  prov <- get_itapop(2024, geo_level = "province", by_sex = FALSE, by_citizenship = FALSE, by_age = FALSE)
  expect_identical(names(prov)[1:6], c("year", "region_code", "region_name", "province_code", "province_name",
                                       "province_abbreviation"))
  expect_identical(prov$province_name, "Milano")
  reg <- get_itapop(2024, geo_level = "region", by_sex = FALSE, by_citizenship = FALSE, by_age = FALSE)
  expect_identical(names(reg)[1:3], c("year", "region_code", "region_name"))
  expect_false(any(grepl("^province|^municipality", names(reg))))
  nat <- get_itapop(2024, geo_level = "national", by_sex = FALSE, by_citizenship = FALSE, by_age = FALSE)
  expect_identical(names(nat), c("year", "resident_population_jan_1", "average_population"))
  bare <- get_itapop(2024, by_sex = FALSE, by_citizenship = FALSE, by_age = FALSE, include_names = FALSE)
  expect_false(any(grepl("_name$", names(bare))))
})
