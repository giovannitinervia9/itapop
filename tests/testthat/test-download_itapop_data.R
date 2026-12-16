test_that("cached files are read without downloading", {
  local_fake_cache(2024)
  x <- download_itapop_data(2024)
  expect_s3_class(x, "data.table")
  expect_identical(names(x), c("year", "region_code", "province_code", "municipality_code", "citizenship",
                               "sex", "age", "resident_population_jan_1", "average_population", "estimated"))
})

test_that("nothing is downloaded or created without consent in non-interactive sessions", {
  dir <- local_fake_cache()
  unlink(dir, recursive = TRUE)
  expect_message(res <- download_itapop_data(2020), "force_download")
  expect_null(res)
  expect_false(dir.exists(dir))
})

test_that("a damaged cache file gives a clear error", {
  dir <- local_fake_cache()
  writeLines("not a qs2 file", file.path(dir, "respop_2024.qs2"))
  expect_error(download_itapop_data(2024), "overwrite = TRUE")
})

test_that("year must be a single available year", {
  expect_error(download_itapop_data(c(2024, 2025)), "single year")
  expect_error(download_itapop_data(1999), "No data available for year")
  expect_error(download_itapop_data(NA), "whole years")
})

test_that("readable cache files with wrong content give a clear error", {
  dir <- local_fake_cache()
  f <- file.path(dir, "respop_2024.qs2")
  bad_year <- fake_year(2024)[1:3]
  bad_year$year <- NA_integer_
  qs2::qs_save(bad_year, f)
  expect_error(download_itapop_data(2024), "overwrite = TRUE")
  qs2::qs_save(fake_year(2024)[0], f)
  expect_error(download_itapop_data(2024), "overwrite = TRUE")
  qs2::qs_save(fake_year(2023), f)
  expect_error(download_itapop_data(2024), "overwrite = TRUE")
  qs2::qs_save(fake_year(2024)[, -"estimated"], f)
  expect_error(download_itapop_data(2024), "overwrite = TRUE")
})
