test_that("the shared municipality names are those listed in the documentation", {
  mun <- itapop_table("municipalities")
  lookup <- name_lookup(mun$municipality_code, list(mun$municipality_name, mun$municipality_name_full))
  shared <- unique(lookup$key[duplicated(lookup$key)])
  expect_setequal(shared, c("castro", "corvara", "livo", "peglio", "samone", "san teodoro"))
  for (name in shared) expect_error(resolve_geo_filter(municipality = name), "use the code or add `province`")
  # Every other name selects its own municipality.
  other <- mun[!tolower(mun$municipality_name) %in% shared, ]
  expect_setequal(resolve_geo_filter(municipality = other$municipality_name), other$municipality_code)
})

test_that("province and region resolve shared names", {
  expect_identical(resolve_geo_filter(municipality = "Castro", province = "LE"), 75096L)
  expect_identical(resolve_geo_filter(municipality = "Castro", region = "Lombardia"), 16065L)
  expect_identical(resolve_geo_filter(municipality = "Corvara", province = "PE"), 68016L)
  expect_identical(resolve_geo_filter(municipality = "Corvara", province = "Bozen"), 21026L)
  expect_setequal(resolve_geo_filter(municipality = c("Milano", "Samone"), province = c("MI", "TO")), c(15146L, 1235L))
  # Still shared among the chosen provinces, or in none of them.
  expect_error(resolve_geo_filter(municipality = "Samone", province = c("TO", "TN")), "1235 \\(TO\\), 22165 \\(TN\\)")
  expect_error(resolve_geo_filter(municipality = "Samone", province = "MI"), "No municipality matches")
  expect_identical(resolve_geo_filter(municipality = c("Milano", "Samone"), province = "MI"), 15146L)
})

test_that("names are accepted without accents, hyphens and apostrophes", {
  region <- function(x) unique(resolve_geo_filter(region = x))
  expect_setequal(region("Emilia Romagna"), region(8))
  expect_setequal(region("Friuli Venezia Giulia"), region(6))
  expect_setequal(region("Valle d\u2019Aosta"), region(2))
  province <- function(x) resolve_geo_filter(province = x)
  for (x in c("Forli-Cesena", "FORLI' CESENA", "Forli\u0300-Cesena")) expect_setequal(province(x), province("FC"))
  expect_setequal(province("Reggio Emilia"), province("RE"))
  expect_setequal(province("Reggio di Calabria"), province("RC"))
  expect_setequal(province("Monza e Brianza"), province("MB"))
  expect_setequal(province("L\u2019Aquila"), province("AQ"))
  mun <- function(x) resolve_geo_filter(municipality = x)
  expect_identical(mun("Lein\u00ec"), mun("Leini"))
  expect_identical(mun("Reggio Emilia"), mun("Reggio nell'Emilia"))
  expect_identical(mun("Reggio Calabria"), mun("Reggio di Calabria"))
  expect_identical(mun("Torre de\u2019 Busi"), 16215L)
  expect_identical(mun("SAN DONA' DI PIAVE"), mun("San Don\u00e0 di Piave"))
  for (x in c("Mila", "-", "")) expect_error(mun(x), "Unknown municipality name")
})

test_that("an exact name is preferred to a simplified one", {
  tab <- itapop_table("municipalities")
  code <- function(name) tab$municipality_code[tab$municipality_name == name]
  expect_identical(resolve_geo_filter(municipality = "Paterno"), code("Paterno"))
  expect_identical(resolve_geo_filter(municipality = "Patern\u00f2"), code("Patern\u00f2"))
  expect_error(resolve_geo_filter(municipality = "PATERNO'"), "use the code")
  expect_identical(resolve_geo_filter(municipality = "PATERNO'", province = "CT"), code("Patern\u00f2"))
  # The simplified names contain only plain letters, so no accent is left out.
  for (x in list(tab$municipality_name_full, itapop_table("provinces")$province_name, itapop_table("countries")$country_name)) {
    expect_match(simplify_name(x), "^[a-z0-9 ]+$")
  }
})

test_that("codes are accepted as strings", {
  expect_identical(resolve_geo_filter(municipality = "015146"), 15146L)
  expect_identical(resolve_geo_filter(municipality = c("Napoli", "015146", "112050")), c(15146L, 63049L, 90064L))
  expect_identical(resolve_geo_filter(region = "03"), resolve_geo_filter(region = 3))
  expect_error(resolve_geo_filter(municipality = "015000"), "Unknown municipality code\\(s\\) in `municipality`: 15000")
  expect_error(resolve_geo_filter(province = "112"), "new Sardinian provinces")
  expect_identical(istat_origin(countries = c("235", "Marocco"))@countries, c(235L, 436L))
})
