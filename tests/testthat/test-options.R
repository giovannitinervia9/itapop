test_that("options changed after creation give the errors of the constructors", {
  p <- istat_population(by = "age")
  expect_error(p@age_breaks <- c(5L, 10L), "`age_breaks` must start at 0")
  expect_error(p@age_breaks <- c(0L, 10L, 10L), "strictly increasing")
  p@age_breaks <- c(0L, 65L)
  expect_error(p@by <- "sex", "`age_breaks` requires \"age\" in `by`")
  m <- istat_marital_status()
  expect_error(m@age_breaks <- c(0L, 65L), "`age_breaks` requires \"age\" in `by`")
  o <- istat_origin()
  expect_error(o@type <- "foo", "`type` must be one of \"citizenship\", \"birth\"")
  expect_error(o@countries <- 1L, "Unknown country code\\(s\\) in `countries`: 1")
  e <- eligendo_elections()
  expect_error(e@election <- "foo", "`election` must be one of \"camera\"")
  expect_error(e@election <- character(), "`election` must be one of")
  f <- istat_fragility()
  expect_error(f@base <- 2000L, "`base` must be 2021 or 2018")
  # A breakdown that the new election does not have.
  r <- eligendo_elections("regionali", by = "candidate")
  expect_error(r@election <- "camera", "@by must contain only")
})

test_that("valid options can be changed after creation", {
  p <- istat_population(by = "age")
  p@age_breaks <- c(0L, 65L)
  expect_identical(p@age_breaks, istat_population(by = "age", age_breaks = c(0, 65))@age_breaks)
  o <- istat_origin()
  o@type <- "birth"
  o@countries <- 235L
  expect_identical(o@countries, istat_origin(countries = "Romania")@countries)
  f <- istat_fragility()
  f@base <- 2018L
  expect_identical(dataset_spec(f)$years, dataset_spec(istat_fragility(base = 2018))$years)
  e <- eligendo_elections()
  e@election <- "europee"
  expect_identical(dataset_spec(e), dataset_spec(eligendo_elections("europee")))
})
