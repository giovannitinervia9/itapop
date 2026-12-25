# Milano and Baranzate, in the same province, and Napoli, in 2022 and 2023. The source
# hides the class "120000+" of Baranzate in both years: in 2023, when total income is
# published, its income is in the category "undisclosed", which has no rows in 2022.
fake_residual_class <- function() {
  lev <- c("0-10000", "120000+", "undisclosed")
  g <- expand.grid(income_class = lev, municipality_code = c(15146L, 15250L, 63049L), year = 2022:2023, stringsAsFactors = FALSE)
  g <- g[g$income_class != "undisclosed" | g$year == 2023L, ]
  hidden <- g$municipality_code == 15250L & g$income_class == "120000+"
  rest <- g$income_class == "undisclosed"
  here <- g$municipality_code == 15250L
  data.table::data.table(
    year = g$year, region_code = fake_areas(g$municipality_code)$region_code,
    province_code = fake_areas(g$municipality_code)$province_code, municipality_code = g$municipality_code,
    income_class = factor(g$income_class, levels = lev, ordered = TRUE),
    taxpayers = ifelse(hidden, NA_integer_, ifelse(rest, ifelse(here, 3L, 0L), ifelse(g$income_class == "120000+", 4L, 50L))),
    income = ifelse(hidden, NA_real_, ifelse(rest, ifelse(here, 6e5, 0), ifelse(g$income_class == "120000+", 9e5, 4e5))),
    incomplete = hidden, before_split = FALSE
  )
}

fake_residual_total <- function() {
  code <- rep(c(15146L, 15250L, 63049L), 2)
  year <- rep(2022:2023, each = 3)
  late <- year == 2023L
  data.table::data.table(
    year = year, region_code = fake_areas(code)$region_code, province_code = fake_areas(code)$province_code, municipality_code = code,
    taxpayers = 60L, total_income = ifelse(late, rep(c(1.3e6, 1e6, 1.3e6), 2), NA),
    total_income_taxpayers = ifelse(late, rep(c(54L, 53L, 54L), 2), NA_integer_),
    taxable_income = 9e5, taxable_income_taxpayers = 45L, net_tax = 2e5, net_tax_taxpayers = 40L, before_split = FALSE
  )
}

test_that("the income classes add up to total income with the undisclosed category", {
  local_fake_cache(other = list(income_class.qs2 = fake_residual_class(), income_total.qs2 = fake_residual_total()))
  for (lvl in c("municipality", "province", "region", "national")) {
    class <- get_itapop(mef_income(by = "income_class"), 2023, geo_level = lvl)
    total <- get_itapop(mef_income(), 2023, geo_level = lvl)
    area <- if (lvl == "national") rep(1, nrow(class)) else class[[paste0(lvl, "_code")]]
    expect_equal(as.vector(tapply(class$income, area, sum, na.rm = TRUE)), total$total_income)
    expect_equal(as.vector(tapply(class$taxpayers, area, sum, na.rm = TRUE)), total$total_income_taxpayers)
  }
})

test_that("the undisclosed category is the last one, complete, and only from 2023", {
  local_fake_cache(other = list(income_class.qs2 = fake_residual_class()))
  res <- get_itapop(mef_income(by = "income_class"), 2022:2023, geo_level = "national")
  expect_identical(as.character(res$income_class), c("0-10000", "120000+", "0-10000", "120000+", "undisclosed"))
  expect_identical(res$year, rep(2022:2023, 2:3))
  expect_identical(res$incomplete, c(FALSE, TRUE, FALSE, TRUE, FALSE))
  expect_identical(res$income[5], 6e5)
  mun <- get_itapop(mef_income(by = "income_class"), 2023, municipality = "Milano")
  expect_identical(mun$taxpayers[mun$income_class == "undisclosed"], 0L)
})

test_that("the taxpayers of each item are summed and give the average of the item", {
  local_fake_cache(other = list(income_total.qs2 = fake_residual_total()))
  res <- get_itapop(mef_income(), 2022:2023, geo_level = "national")
  expect_identical(res$total_income_taxpayers, c(NA, 161L))
  expect_identical(res$taxable_income_taxpayers, c(135L, 135L))
  expect_identical(res$net_tax_taxpayers, c(120L, 120L))
  expect_equal(res$net_tax / res$net_tax_taxpayers, c(5000, 5000))
  expect_equal(res$total_income / res$total_income_taxpayers, c(NA, 3.6e6 / 161))
})
