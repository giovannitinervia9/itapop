# Milano (15146) has wrong data and only Italian residents, Baranzate (15250) has no data,
# and Napoli (63049) has no problems.
fake_incomplete <- function() {
  code <- rep(c(15146L, 15250L, 63049L), c(1, 1, 2))
  data.table::data.table(year = 2019L, region_code = fake_areas(code)$region_code,
                         province_code = fake_areas(code)$province_code, municipality_code = code,
                         country_code = c(100L, NA, 100L, 235L), sex = factor("female", levels = c("female", "male")),
                         population_jan_1 = c(50L, NA, 30L, 7L), incomplete = code != 63049L, before_split = FALSE)
}

test_that("incomplete marks every row of the areas with a marked municipality", {
  data <- fake_incomplete()
  local_fake_cache(other = list(origin_citizenship_2019.qs2 = data, origin_birth_2019.qs2 = data))
  for (type in c("citizenship", "birth")) {
    mun <- get_itapop(istat_origin(type = type), 2019)
    expect_identical(tail(names(mun), 3), c("population_jan_1", "before_split", "incomplete"))
    expect_identical(mun$population_jan_1, c(50L, NA, 30L, 7L))
    expect_identical(mun$incomplete, c(TRUE, TRUE, FALSE, FALSE))
    for (by in list(NULL, "country", "sex", c("country", "sex"))) {
      prov <- get_itapop(istat_origin(by = by, type = type), 2019, geo_level = "province")
      expect_identical(prov$incomplete, prov$province_code == 215L)
      nat <- get_itapop(istat_origin(by = by, type = type), 2019, geo_level = "national")
      expect_true(all(nat$incomplete))
      expect_identical(sum(nat$population_jan_1), 87L)
    }
  }
})

test_that("incomplete does not depend on the chosen countries", {
  local_fake_cache(other = list(origin_citizenship_2019.qs2 = fake_incomplete()))
  # Only Napoli has residents from Romania.
  nat <- get_itapop(istat_origin(countries = "Romania"), 2019, geo_level = "national")
  expect_identical(nat$country_code, 235L)
  expect_identical(nat$population_jan_1, 7L)
  expect_true(nat$incomplete)
  mun <- get_itapop(istat_origin(countries = "Romania"), 2019)
  expect_identical(mun$municipality_code, c(15250L, 63049L))
  expect_identical(mun$incomplete, c(TRUE, FALSE))
  tot <- get_itapop(istat_origin(by = NULL, countries = "Romania"), 2019, geo_level = "region")
  expect_identical(tot$population_jan_1, c(0L, 7L))
  expect_identical(tot$incomplete, c(TRUE, FALSE))
  expect_message(none <- get_itapop(istat_origin(countries = "Romania"), 2019, geo_level = "province", municipality = "Milano"),
                 "no data")
  expect_identical(nrow(none), 0L)
})

test_that("a filter that separates the municipalities of a split gives one message", {
  local_fake_cache(c(2002:2004), napoli = TRUE)
  for (lvl in c("province", "region", "national")) {
    msg <- testthat::capture_messages(
      res <- get_itapop(istat_population(), 2002:2004, geo_level = lvl, municipality = c("Milano", "Napoli"))
    )
    expect_length(msg, 1)
    expect_match(msg, "^Some figures are estimated: .* Milano but .* in 2002-2003\\. See \\?istat_population\\.\n$")
    expect_false("estimated" %in% names(res))
  }
  expect_silent(suppressMessages(get_itapop(istat_population(), 2003, geo_level = "province", municipality = "Milano")))
})

test_that("there is no message when the figures do not depend on the split", {
  local_fake_cache(c(2003, 2004), napoli = TRUE)
  pop <- istat_population()
  expect_silent(get_itapop(pop, 2003, municipality = "Milano"))
  expect_silent(get_itapop(pop, 2004, geo_level = "province", municipality = "Milano"))
  expect_silent(get_itapop(pop, 2003, geo_level = "province", municipality = "Napoli"))
  expect_silent(get_itapop(pop, 2003, geo_level = "province", municipality = c("Milano", "Baranzate")))
  expect_silent(get_itapop(pop, 2003, geo_level = "province", province = "MI"))
  for (lvl in c("province", "region", "national")) expect_silent(get_itapop(pop, 2003, geo_level = lvl))
})

test_that("the datasets that are not estimated give their own message", {
  local_fake_cache(other = list(balance.qs2 = fake_balance()))
  expect_message(get_itapop(istat_balance(), 2003:2004, geo_level = "province", municipality = "Baranzate"),
                 "boundaries before a split: .* Baranzate but .* in 2003\\. See \\?istat_balance\\.")
  expect_silent(get_itapop(istat_balance(), 2003:2004, geo_level = "province"))
  expect_silent(get_itapop(istat_balance(), 2003:2004, municipality = "Baranzate"))
})

test_that("the published figures of Leini need no message in the population", {
  codes <- c(1130L, 1063L, 1316L)
  dt <- data.table::data.table(year = 2016L, province_code = 201L, municipality_code = codes, estimated = TRUE, before_split = TRUE)
  expect_identical(nrow(partial_splits(dt, 1130L, "estimated")), 0L)
  expect_identical(nrow(partial_splits(dt, codes[-1], "estimated")), 0L)
  expect_identical(partial_splits(dt, codes[1:2], "estimated")$municipality_code, 1063L)
  expect_identical(partial_splits(dt, 1130L, "before_split")$municipality_code, 1130L)
})
