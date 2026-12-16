test_that("lookup tables are consistent", {
  expect_equal(nrow(municipality_code), 7896)
  expect_false(anyDuplicated(municipality_code$municipality_code) > 0)
  expect_true(all(municipality_code$province_code %in% province_code$province_code))
  expect_true(all(province_code$region_code %in% region_code$region_code))
  expect_true(all(municipality_crosswalk$municipality_code %in% municipality_code$municipality_code))
  # well-known official codes
  name_of <- function(code) municipality_code$municipality_name[municipality_code$municipality_code == code]
  expect_identical(name_of(15146), "Milano")
  expect_identical(name_of(58091), "Roma")
  expect_identical(name_of(27042), "Venezia")
  expect_identical(name_of(58120), "Fiumicino")
  expect_identical(province_code$province_abbreviation[province_code$province_code == 263], "NA")  # Napoli
  expect_false(anyNA(province_code))
})

test_that("harmonize_codes follows mergers, province changes and reused codes", {
  x <- data.frame(
    code = c(2114, 97080, 16215, 41044, 41032, 104001, 90001, 15146),
    year = c(2018, 2010, 2020, 2019, 2019, 2010, 2020, 2024)
  )
  res <- harmonize_codes(x, code = "code", year = "year")
  expect_identical(res$harmonized_code, c(
    2002L,   # Riva Valdobbia -> Alagna Valsesia (2019)
    16215L,  # Torre de' Busi, Lecco code -> back to Bergamo (2018)
    16215L,  # Torre de' Busi, current code
    41044L,  # Pesaro
    41044L,  # Monteciccardo -> Pesaro (2020)
    90001L,  # Sardinian code of the 2006-2015 provinces -> current code
    90001L,
    15146L   # Milano
  ))
})

test_that("harmonize_codes maps the 2026 codes of the new Sardinian provinces", {
  x <- data.frame(code = c("112050", "113017", "118006", "090064"), year = 2026)
  res <- harmonize_codes(x, code = "code", year = "year")
  expect_identical(res$harmonized_code, c(90064L, 90047L, 92009L, 90064L))  # Sassari, Olbia, Cagliari
  sard <- municipality_crosswalk[municipality_crosswalk$code %/% 1000L %in% 112:119, ]
  expect_identical(nrow(sard), 377L)
  expect_false(anyDuplicated(sard$municipality_code) > 0)
  expect_true(all(sard$municipality_code %in%
                    municipality_code$municipality_code[municipality_code$region_code == 20L]))
})

test_that("harmonize_codes accepts character codes, a single year and a custom column", {
  x <- data.frame(id = c("002114", "015146"))
  res <- harmonize_codes(x, code = "id", year = 2018, to = "mun2026")
  expect_identical(res$mun2026, c(2002L, 15146L))
})

test_that("unknown codes become NA with a warning", {
  x <- data.frame(code = c(15146, 999999))
  expect_warning(res <- harmonize_codes(x, code = "code", year = 2024), "1 code")
  expect_identical(res$harmonized_code, c(15146L, NA))
})

test_that("harmonize_codes validates its arguments", {
  x <- data.frame(code = 15146)
  expect_error(harmonize_codes(list(code = 1), "code", 2024), "data frame")
  expect_error(harmonize_codes(x, "nope", 2024), "column")
  expect_error(harmonize_codes(x, "code", c(2020, 2021)), "single year")
})

test_that("harmonize_codes handles factors, strings, decimals and missing values", {
  x <- data.frame(code = factor(c("15146", "2114")), year = factor(c("2024", "2018")))
  expect_identical(harmonize_codes(x, "code", "year")$harmonized_code, c(15146L, 2002L))
  y <- data.frame(code = c(" 015146 ", "abc", "15146.5", NA))
  expect_warning(res <- harmonize_codes(y, "code", 2024), "2 invalid code")
  expect_identical(res$harmonized_code, c(15146L, NA, NA, NA))
  expect_warning(res <- harmonize_codes(data.frame(code = 15146, year = NA), "code", "year"), "missing or invalid year")
  expect_identical(res$harmonized_code, NA_integer_)
  expect_warning(harmonize_codes(data.frame(code = 15146), "code", 2024.5), "missing or invalid year")
})

test_that("harmonize_codes explains codes that are no longer in use", {
  x <- data.frame(code = c(97080, 2114, 2114), year = c(2024, 2019, 2020))
  expect_warning(res <- harmonize_codes(x, "code", "year"), "2 code not in use")
  # A code can still be converted in the year of the change that retires it.
  expect_identical(res$harmonized_code, c(NA, 2002L, NA))
})

test_that("harmonize_codes protects existing columns and rejects dates", {
  x <- data.frame(code = 15146, year = 2024, harmonized_code = "old")
  expect_error(harmonize_codes(x, "code", "year", to = "code"), "differ")
  expect_error(harmonize_codes(x, "code", "year", to = "year"), "differ")
  expect_warning(res <- harmonize_codes(x, "code", "year"), "already exists")
  expect_identical(res$harmonized_code, 15146L)
  expect_error(harmonize_codes(data.frame(code = 15146, d = as.Date("2020-01-01")), "code", "d"), "date")
})

test_that("harmonize_codes works on zero rows and does not modify a data.table input", {
  expect_identical(harmonize_codes(data.frame(code = numeric()), "code", 2024)$harmonized_code, integer())
  dt <- data.table::data.table(code = c(2114, 15146))
  res <- harmonize_codes(dt, "code", 2018)
  expect_false("harmonized_code" %in% names(dt))
  expect_identical(res$harmonized_code, c(2002L, 15146L))
})
