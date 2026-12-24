test_that("nothing is downloaded or created without consent in non-interactive sessions", {
  dir <- local_fake_cache()
  unlink(dir, recursive = TRUE)
  expect_message(res <- get_itapop(istat_population(), 2020), "1 data file \\(1.0 MB\\) is missing .*download = TRUE")
  expect_null(res)
  expect_message(get_itapop(istat_population(), 2020:2021, download = FALSE), "2 data files \\(2.0 MB\\) are missing")
  expect_false(dir.exists(dir))
})

test_that("outdated and damaged files are not used", {
  dir <- local_fake_cache(2024)
  expect_false(is.null(get_itapop(istat_population(), 2024)))
  f <- file.path(dir, "population_2024.qs2")
  qs2::qs_save(fake_year(2023), f)
  expect_message(expect_null(get_itapop(istat_population(), 2024)), "outdated")
  writeLines("not a qs2 file", f)
  expect_message(expect_null(get_itapop(istat_population(), 2024)), "outdated")
})

test_that("downloads are checked before entering the cache", {
  dir <- local_fake_cache(2024)
  release <- withr::local_tempdir()
  file.rename(file.path(dir, "population_2024.qs2"), file.path(release, "population_2024.qs2"))
  writeLines("wrong content", file.path(release, "population_2023.qs2"))
  local_mocked_bindings(itapop_release_url = paste0("file:///", normalizePath(release, winslash = "/")))
  expect_message(path <- download_itapop(istat_population(), 2024), "Downloading population_2024.qs2")
  expect_identical(basename(path), "population_2024.qs2")
  expect_true(file.exists(path))
  expect_silent(download_itapop(istat_population(), 2024))
  expect_message(download_itapop(istat_population(), 2023), "does not match this version")
  expect_message(download_itapop(istat_population(), 2022), "Failed to download")
  expect_identical(list.files(dir), "population_2024.qs2")
})

test_that("get_itapop downloads the missing files with download = TRUE", {
  dir <- local_fake_cache(2024)
  release <- withr::local_tempdir()
  file.rename(file.path(dir, "population_2024.qs2"), file.path(release, "population_2024.qs2"))
  local_mocked_bindings(itapop_release_url = paste0("file:///", normalizePath(release, winslash = "/")))
  res <- suppressMessages(get_itapop(istat_population(), 2024, geo_level = "national", download = TRUE))
  expect_identical(res$population_jan_1, sum(fake_year(2024)$population_jan_1))
})

test_that("clear_itapop_cache deletes only the data files", {
  dir <- local_fake_cache(2023:2024)
  writeLines("x", file.path(dir, "note.txt"))
  expect_message(n <- clear_itapop_cache(), "Deleted 2 files")
  expect_identical(n, 2L)
  expect_identical(list.files(dir), "note.txt")
  expect_message(clear_itapop_cache(), "Deleted 0 files")
})

test_that("the list of release files covers every dataset", {
  objects <- list(istat_population(), istat_balance(), istat_origin(), istat_origin(type = "birth"),
                  istat_marital_status(), istat_households(), istat_education(), istat_employment(),
                  istat_fragility(), istat_fragility(base = 2018),
                  mef_income(), mef_income(by = "income_class"), mef_income(by = "income_source"))
  for (e in names(election_years)) objects <- c(objects, eligendo_elections(e), eligendo_elections(e, by = NULL))
  files <- unlist(lapply(objects, function(x) unique(dataset_spec(x)$file(dataset_spec(x)$years))))
  expect_setequal(files, release_files$file)
  expect_false(anyDuplicated(release_files$file) > 0)
  expect_true(all(grepl("^[0-9a-f]{32}$", release_files$md5)) && all(release_files$bytes > 0))
})
