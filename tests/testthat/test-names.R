test_that("municipality names are those of 1 January 2026", {
  mun <- itapop_table("municipalities")
  name_of <- function(code, column = "municipality_name") mun[[column]][mun$municipality_code == code]
  expect_identical(name_of(6113), "Murisengo Monferrato")
  expect_identical(name_of(83100), "Tripi - Abakainon")
  expect_identical(name_of(102017), "Jonadi")
  expect_identical(name_of(31022), "Savogna d'Isonzo")
  expect_identical(name_of(31022, "municipality_name_full"), "Savogna d'Isonzo-Sovodnje ob So\u010di")
})

test_that("municipality names have no lost characters and full names start with the Italian name", {
  mun <- itapop_table("municipalities")
  names <- c(mun$municipality_name, mun$municipality_name_full)
  expect_false(any(grepl("[?[:cntrl:]]", names)))
  expect_identical(names, trimws(names))
  expect_true(all(startsWith(mun$municipality_name_full, mun$municipality_name)))
})

test_that("codes of municipalities that lost territory to a new one map only to themselves", {
  # Documented in ?harmonize_codes: the residents of the new municipality stay with them.
  x <- data.frame(code = c(58091, 27042, 73027, 81021), year = c(1991, 1995, 1992, 2010))
  expect_identical(harmonize_codes(x, "code", "year")$harmonized_code, as.integer(x$code))
})
