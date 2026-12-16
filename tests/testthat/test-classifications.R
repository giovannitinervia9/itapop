test_that("municipality_code has the classification columns after the lookup columns", {
  mc <- itapop_dataset("municipality_code")
  expect_identical(names(mc), c("municipality_code", "istat_code", "municipality_name", "municipality_name_full",
                                "province_code", "region_code", "altitude_zone", "altitude", "area_km2", "coastal",
                                "island", "degurba", "inner_area"))
  expect_identical(nrow(mc), 7896L)
  expect_false(anyNA(mc))
  expect_identical(levels(mc$altitude_zone), c("Montagna interna", "Montagna litoranea", "Collina interna", "Collina litoranea",
                                              "Pianura"))
  expect_identical(levels(mc$degurba), c("Citt\u00e0", "Piccole citt\u00e0 e sobborghi", "Zone rurali"))
  expect_identical(levels(mc$inner_area), c("Polo", "Polo intercomunale", "Cintura", "Intermedio", "Periferico",
                                            "Ultraperiferico"))
  expect_type(mc$coastal, "logical")
  expect_type(mc$island, "logical")
  expect_type(mc$altitude, "integer")
  expect_type(mc$area_km2, "double")
})

test_that("known municipalities have the expected classes", {
  mc <- itapop_dataset("municipality_code")
  get <- function(code, col) as.character(mc[[col]][mc$municipality_code == code])
  expect_identical(get(58091L, "coastal"), "TRUE")              # Roma
  expect_identical(get(15146L, "altitude_zone"), "Pianura")     # Milano
  expect_identical(get(15146L, "coastal"), "FALSE")
  expect_identical(get(7022L, "altitude_zone"), "Montagna interna") # Courmayeur
  expect_identical(get(84020L, "island"), "TRUE")               # Lampedusa e Linosa
  expect_identical(get(63049L, "degurba"), "Citt\u00e0")          # Napoli
  expect_identical(get(63049L, "inner_area"), "Polo")
  expect_identical(mc$municipality_name[mc$island & !mc$coastal], "Monte Isola") # on Lake Iseo
})

test_that("population can be aggregated by a classification", {
  local_fake_cache(2024, napoli = TRUE)
  raw <- fake_year(2024, napoli = TRUE)
  pop <- get_itapop(2024, by_sex = FALSE, by_citizenship = FALSE, by_age = FALSE)
  mc <- itapop_dataset("municipality_code")
  pop <- merge(pop, mc[, c("municipality_code", "coastal")], by = "municipality_code")
  by_coast <- aggregate(resident_population_jan_1 ~ coastal, data = pop, FUN = sum)
  expect_identical(by_coast$resident_population_jan_1[by_coast$coastal],
                   sum(raw$resident_population_jan_1[raw$municipality_code == 63049L]))
  expect_identical(sum(by_coast$resident_population_jan_1), sum(raw$resident_population_jan_1))
})
