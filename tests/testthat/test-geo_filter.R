test_that("filters accept codes, names and abbreviations", {
  expect_null(resolve_geo_filter())
  mun <- itapop_dataset("municipality_code")
  napoli_prov <- mun$municipality_code[mun$province_code == 263L]
  expect_setequal(resolve_geo_filter(province = "NA"), napoli_prov)
  expect_setequal(resolve_geo_filter(province = "na"), napoli_prov)
  expect_setequal(resolve_geo_filter(province = "Napoli"), napoli_prov)
  expect_setequal(resolve_geo_filter(province = 263), napoli_prov)
  expect_identical(resolve_geo_filter(municipality = "NAPOLI"), 63049L)
  expect_identical(resolve_geo_filter(municipality = 63049), 63049L)
  expect_setequal(resolve_geo_filter(region = "campania"), mun$municipality_code[mun$region_code == 15L])
  expect_setequal(resolve_geo_filter(region = 15), mun$municipality_code[mun$region_code == 15L])
  expect_setequal(resolve_geo_filter(province = "Bozen"), mun$municipality_code[mun$province_code == 21L])
  expect_setequal(resolve_geo_filter(province = "Bolzano/Bozen"), mun$municipality_code[mun$province_code == 21L])
  expect_setequal(resolve_geo_filter(region = "Valle d'Aosta"), mun$municipality_code[mun$region_code == 2L])
  expect_identical(resolve_geo_filter(municipality = "Eppan an der Weinstraße"), 21004L)
  expect_identical(resolve_geo_filter(municipality = factor("Milano")), 15146L)
})

test_that("values in one argument are a union, arguments an intersection", {
  mun <- itapop_dataset("municipality_code")
  expect_setequal(resolve_geo_filter(province = c("MI", "TO")),
                  mun$municipality_code[mun$province_code %in% c(215L, 201L)])
  expect_setequal(resolve_geo_filter(province = c("MI", "Milano", "milano")),
                  mun$municipality_code[mun$province_code == 215L])
  expect_setequal(resolve_geo_filter(region = "Lombardia", province = c("MI", "TO")),
                  mun$municipality_code[mun$province_code == 215L])
  expect_identical(resolve_geo_filter(region = "Lombardia", province = "MI", municipality = c("Milano", "Napoli")), 15146L)
  expect_error(resolve_geo_filter(region = "Piemonte", municipality = "Milano"), "No municipality matches")
})

test_that("unknown and ambiguous values give clear errors", {
  expect_error(resolve_geo_filter(region = c("Lombardia", "Padania", "Atlantide")), "\"Padania\", \"Atlantide\"")
  expect_error(resolve_geo_filter(province = c(215, 999)), "Unknown province code\\(s\\) in `province`: 999")
  expect_error(resolve_geo_filter(municipality = 15000), "Unknown municipality code")
  expect_error(resolve_geo_filter(municipality = "Mila"), "Unknown municipality name")
  expect_error(resolve_geo_filter(province = NA), "without missing values")
  expect_error(resolve_geo_filter(province = NA_character_), "without missing values")
  expect_error(resolve_geo_filter(region = character()), "non-empty")
  expect_error(resolve_geo_filter(region = TRUE), "codes \\(numeric\\) or names")
  expect_error(resolve_geo_filter(municipality = "Samone"), "1235 \\(TO\\), 22165 \\(TN\\)")
  expect_error(resolve_geo_filter(municipality = c("Milano", "castro")), "16065 \\(BG\\), 75096 \\(LE\\)")
  expect_error(resolve_geo_filter(province = "TO", municipality = "Samone"), "use the code")
  expect_identical(resolve_geo_filter(province = "TO", municipality = 1235), 1235L)
})

test_that("new Sardinian codes select municipalities but not provinces", {
  expect_identical(resolve_geo_filter(municipality = 112050), 90064L)              # Sassari
  expect_identical(resolve_geo_filter(municipality = c(112050, 90064)), 90064L)
  expect_setequal(resolve_geo_filter(municipality = c(118006, 15146)), c(92009L, 15146L))
  expect_identical(resolve_geo_filter(region = "Sardegna", municipality = 112050), 90064L)
  cw <- itapop_dataset("municipality_crosswalk")
  mun <- itapop_dataset("municipality_code")
  expect_setequal(resolve_geo_filter(municipality = cw$code[cw$code %/% 1000L %in% 112:119]),
                  mun$municipality_code[mun$region_code == 20L])
  expect_error(resolve_geo_filter(municipality = c(112050, 112999)), "Unknown municipality code\\(s\\) in `municipality`: 112999")
  # Retired codes are still refused.
  expect_error(resolve_geo_filter(municipality = 2114), "Unknown municipality code")
  expect_error(resolve_geo_filter(province = c(215, 112, 119)), "code\\(s\\) 112, 119 .*new Sardinian provinces")
  expect_error(resolve_geo_filter(province = 112), "90 Sassari")
  expect_error(resolve_geo_filter(municipality = c(112050, NA)), "without missing values")
})

test_that("filters select the right rows of the data", {
  local_fake_cache(2024, napoli = TRUE)
  raw <- fake_year(2024, napoli = TRUE)
  res <- get_itapop(2024, province = "NA")
  expect_identical(unique(res$municipality_code), 63049L)
  expect_identical(unique(res$province_abbreviation), "NA")
  expect_identical(sum(res$resident_population_jan_1), sum(raw$resident_population_jan_1[raw$municipality_code == 63049L]))
  two <- get_itapop(2024, municipality = c("Milano", "Baranzate"), by_sex = FALSE, by_citizenship = FALSE, by_age = FALSE)
  expect_identical(two$municipality_code, c(15146L, 15250L))
  expect_identical(two$resident_population_jan_1, vapply(c(15146L, 15250L), function(m)
    sum(raw$resident_population_jan_1[raw$municipality_code == m]), integer(1)))
  # Filters are checked before any data are loaded.
  expect_error(get_itapop(2023, municipality = "Samone"), "use the code")
})

test_that("filters work with every geographic level", {
  local_fake_cache(c(2003, 2026), napoli = TRUE)
  raw <- fake_year(2026, napoli = TRUE)
  lomb <- sum(raw$resident_population_jan_1[raw$region_code == 3L])
  for (lvl in c("municipality", "province", "region", "national")) {
    res <- get_itapop(c(2003, 2026), geo_level = lvl, region = "Lombardia", by_sex = FALSE, by_citizenship = FALSE,
                      by_age = FALSE)
    expect_identical(nrow(res), if (lvl == "municipality") 4L else 2L)
    expect_identical(sum(res$resident_population_jan_1[res$year == 2026]), lomb)
    if (lvl != "national") expect_identical(unique(res$region_code), 3L)
    only_baranzate <- get_itapop(2026, geo_level = lvl, municipality = 15250, by_sex = FALSE, by_citizenship = FALSE,
                                 by_age = FALSE)
    expect_identical(only_baranzate$resident_population_jan_1,
                     sum(raw$resident_population_jan_1[raw$municipality_code == 15250L]))
  }
  est <- get_itapop(2003, municipality = "Napoli", by_sex = FALSE, by_citizenship = FALSE, by_age = FALSE)
  expect_false(est$estimated)
})

test_that("filters and age groups work together", {
  local_fake_cache(2024, napoli = TRUE)
  raw <- fake_year(2024, napoli = TRUE)
  for (lvl in c("municipality", "province", "region", "national")) {
    res <- get_itapop(2024, geo_level = lvl, province = c("NA", "MI"), municipality = c("Napoli", "Baranzate"),
                      by_citizenship = FALSE, age_breaks = c(0, 15, 65))
    sel <- raw$municipality_code %in% c(63049L, 15250L) & raw$sex == "male" & raw$age >= 65
    pick <- res$sex == "male" & res$age_group == "65+"
    expect_identical(sum(res$resident_population_jan_1[pick]), sum(raw$resident_population_jan_1[sel]))
    expect_equal(sum(res$average_population[pick]), sum(raw$average_population[sel]))
    expect_identical(nrow(res), c(municipality = 12L, province = 12L, region = 12L, national = 6L)[[lvl]])
  }
})
