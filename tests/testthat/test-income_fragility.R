# Milano and Baranzate in 2005, when Baranzate has no data of its own, 2006, when the
# class "0 or less" is not published, and 2008.
fake_income_class <- function() {
  g <- expand.grid(income_class = c("0 or less", "0-10000"), municipality_code = c(15146L, 15250L), year = c(2005L, 2006L, 2008L),
                   stringsAsFactors = FALSE)
  low <- g$income_class == "0 or less"
  split <- g$year == 2005L & g$municipality_code == 15250L
  missing <- split | (low & g$year == 2006L)
  data.table::data.table(
    year = g$year, region_code = 3L, province_code = 215L, municipality_code = g$municipality_code,
    income_class = factor(g$income_class, levels = c("0 or less", "0-10000"), ordered = TRUE),
    taxpayers = ifelse(missing, NA_integer_, ifelse(low, 10L, 100L)),
    income = ifelse(missing, NA_real_, ifelse(low, -5000, 600000)),
    incomplete = missing & !split,
    before_split = g$year == 2005L
  )
}

test_that("an income class that is not published is missing at every level, not zero", {
  local_fake_cache(other = list(income_class.qs2 = fake_income_class()))
  for (lvl in c("municipality", "province", "region", "national")) {
    res <- get_itapop(mef_income(by = "income_class"), 2006, geo_level = lvl)
    low <- res[res$income_class == "0 or less", ]
    expect_true(all(is.na(low$taxpayers)) && all(is.na(low$income)) && all(low$incomplete))
    expect_false(any(res$incomplete[res$income_class != "0 or less"]))
  }
})

test_that("losses keep their sign and lower the sum of the classes", {
  local_fake_cache(other = list(income_class.qs2 = fake_income_class()))
  res <- get_itapop(mef_income(by = "income_class"), 2008, geo_level = "national")
  expect_identical(as.character(res$income_class), c("0 or less", "0-10000"))
  expect_equal(res$income, c(-10000, 1200000))
  expect_equal(res$taxpayers, c(20, 200))
})

test_that("each fragility series has its own years", {
  expect_error(get_itapop(istat_fragility(), 2018:2023), "2021-2023")
  expect_error(get_itapop(istat_fragility(base = 2018), 2020), "2018")
  expect_output(print(istat_fragility()), "Italy in 2021 is about 100.*2021-2023")
  expect_output(print(istat_fragility(base = 2018)), "Italy in 2018 is about 100")
})
