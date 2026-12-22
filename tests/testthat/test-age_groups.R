test_that("invalid age_breaks are rejected", {
  local_fake_cache(2024)
  expect_error(get_itapop(full_detail(age_breaks = c(5, 15)), 2024), "start at 0")
  expect_error(get_itapop(full_detail(age_breaks = c(0, 15, 15)), 2024), "strictly increasing")
  expect_error(get_itapop(full_detail(age_breaks = c(0, 65, 15)), 2024), "strictly increasing")
  expect_error(get_itapop(full_detail(age_breaks = c(0, 101)), 2024), "between 0 and 100")
  expect_error(get_itapop(full_detail(age_breaks = c(0, 14.5)), 2024), "whole ages")
  expect_error(get_itapop(full_detail(age_breaks = c(0, NA)), 2024), "whole ages")
  expect_error(get_itapop(full_detail(age_breaks = "0"), 2024), "whole ages")
  expect_error(get_itapop(full_detail(age_breaks = numeric()), 2024), "whole ages")
  expect_error(get_itapop(istat_population(by = c("citizenship", "sex"), age_breaks = c(0, 15)), 2024), "requires \"age\"")
})

test_that("age group labels follow the breaks", {
  expect_identical(age_group_labels(c(0L, 15L, 65L)), c("0-14", "15-64", "65+"))
  expect_identical(age_group_labels(c(0L, 1L, 5L, 100L)), c("0", "1-4", "5-99", "100+"))
  expect_identical(age_group_labels(0L), "0+")
  expect_identical(age_group_labels(seq(0L, 100L, 5L))[c(1, 20, 21)], c("0-4", "95-99", "100+"))
  g <- age_to_group(c(0L, 14L, 15L, 64L, 65L, 100L), c(0L, 15L, 65L))
  expect_identical(as.character(g), c("0-14", "0-14", "15-64", "15-64", "65+", "65+"))
  expect_true(is.ordered(g))
})

test_that("age groups replace age in the same position with exact sums", {
  local_fake_cache(2024)
  raw <- fake_year(2024)
  res <- get_itapop(full_detail(age_breaks = c(0, 15, 65)), 2024)
  ref <- get_itapop(full_detail(), 2024)
  expect_identical(names(res), sub("^age$", "age_group", names(ref)))
  expect_true(is.ordered(res$age_group))
  expect_identical(levels(res$age_group), c("0-14", "15-64", "65+"))
  expect_equal(nrow(res), nrow(ref) / 101 * 3)

  pick <- res$municipality_code == 15146 & res$citizenship == "foreign" & res$sex == "male" & res$age_group == "15-64"
  sel <- raw$municipality_code == 15146 & raw$citizenship == "foreign" & raw$sex == "male" & raw$age %in% 15:64
  expect_identical(res$population_jan_1[pick], sum(raw$population_jan_1[sel]))
  expect_equal(res$average_population[pick], sum(raw$average_population[sel]))
  old <- raw$municipality_code == 15250 & raw$citizenship == "italian" & raw$sex == "female" & raw$age >= 65
  pick_old <- res$municipality_code == 15250 & res$citizenship == "italian" & res$sex == "female" & res$age_group == "65+"
  expect_identical(res$population_jan_1[pick_old], sum(raw$population_jan_1[old]))
})

test_that("a last break of 100 gives a 100+ group of one age", {
  local_fake_cache(2024)
  raw <- fake_year(2024)
  res <- get_itapop(istat_population(by = "age", age_breaks = seq(0, 100, 5)), 2024, geo_level = "national")
  expect_identical(nrow(res), 21L)
  expect_identical(as.character(res$age_group[21]), "100+")
  expect_identical(res$population_jan_1[21], sum(raw$population_jan_1[raw$age == 100]))
  expect_identical(res$population_jan_1[1], sum(raw$population_jan_1[raw$age <= 4]))
  expect_identical(as.character(res$age_group), age_group_labels(seq(0L, 100L, 5L)))
})

test_that("age groups work with every geographic level and keep totals", {
  local_fake_cache(c(2003, 2026))
  raw <- fake_year(2026)
  for (lvl in c("municipality", "province", "region", "national")) {
    res <- get_itapop(full_detail(age_breaks = c(0, 18, 65)), c(2003, 2026), geo_level = lvl)
    expect_false("age" %in% names(res))
    expect_identical(sum(res$population_jan_1[res$year == 2026]), sum(raw$population_jan_1))
    expect_true(all(is.na(res$average_population[res$year == 2026])))
    expect_false(anyNA(res$average_population[res$year == 2003]))
    expect_identical("estimated" %in% names(res), lvl == "municipality")
    if (lvl == "municipality") {
      expect_identical(res$estimated, res$year == 2003)
    }
  }
})

test_that("age groups give the same result as summing single ages", {
  local_fake_cache(2024)
  ages <- get_itapop(istat_population(by = c("sex", "age")), 2024, geo_level = "province", as_data_frame = FALSE)
  ages[, age_group := age_to_group(age, c(0L, 30L, 60L, 90L))]
  manual <- ages[, .(population_jan_1 = sum(population_jan_1),
                     average_population = sum(average_population)),
                 by = .(year, region_code, region_name, province_code, province_name, province_abbreviation, sex, age_group)]
  res <- get_itapop(istat_population(by = c("sex", "age"), age_breaks = c(0, 30, 60, 90)), 2024,
                    geo_level = "province", as_data_frame = FALSE)
  expect_equal(res, manual, ignore_attr = TRUE)
})
