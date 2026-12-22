# 07_households.R -------------------------------------------------------------------
# Households and institutional households (convivenze) of every municipality on
# 31 December, 2019-2025, from the P2 files already used for the demographic
# balance. Writes data-raw/output/households.qs2.
#
# The average household size is not stored: the package computes it from the counts,
# so that it is also correct for provinces, regions and Italy. The published value,
# rounded by ISTAT, is only checked here. Misiliscemi has data from 31 December 2021.

source("data-raw/config.R")

items <- c(households = "Numero di famiglie al 31 dicembre",
           household_population = "Popolazione censita al 31 dicembre residente in famiglia - Totale",
           institutional_households = "Numero di convivenze al 31 dicembre",
           institutional_population = "Popolazione censita al 31 dicembre residente in convivenza - Totale",
           population = "Popolazione censita al 31 dicembre - Totale")
size_col <- "Numero medio di componenti per famiglia al 31 dicembre"

crosswalk <- read_crosswalk()
fam <- split_families()

hh <- rbindlist(lapply(household_years, function(y) {
  tmp <- file.path(tempdir(), "itapop_households")
  unlink(tmp, recursive = TRUE)
  f <- utils::unzip(file.path(raw_dir, sprintf("balance_total_%d.zip", y)), exdir = tmp)
  x <- fread(f, skip = 1, sep = ";", dec = ",", encoding = "UTF-8", colClasses = list(character = 1))
  unlink(tmp, recursive = TRUE)
  stopifnot(all(c(items, size_col) %in% names(x)))
  out <- x[, c("Codice comune", items, size_col), with = FALSE]
  setnames(out, c("code", names(items), "size"))
  stopifnot(!anyNA(out), out[, all(household_population + institutional_population == population)])
  # The published size has one decimal. In 2019-2021 it was rounded twice, which can
  # add 0.005, and in 2019 it is less precise in some small municipalities.
  gap <- out[households > 0, .(gap = abs(household_population / households - size), households)]
  message(sprintf("%d: published household size differs from the computed one by at most %.3f", y, max(gap$gap)))
  stopifnot(all(gap$gap < if (y == 2019) 0.15 else 0.0551))
  out[, `:=`(year = y, size = NULL, population = NULL)]
}))
values <- setdiff(names(items), "population")
hh[, (values) := lapply(.SD, as.integer), .SDcols = values]
hh[crosswalk, on = "code", municipality_code := as.integer(i.target_code)]
stopifnot(!anyNA(hh$municipality_code))
hh <- hh[, lapply(.SD, sum), by = .(year, municipality_code), .SDcols = values]
hh <- hh[CJ(year = household_years, municipality_code = as.integer(sort(unique(crosswalk$target_code)))),
         on = c("year", "municipality_code")]
# 31 December of year y is the same moment as 1 January of year y + 1.
hh[, before_split := FALSE]
for (i in seq_len(nrow(fam))) {
  hh[municipality_code == fam$municipality_code[i] & year + 1L < fam$first[i], before_split := TRUE]
}
stopifnot(hh[is.na(households), all(before_split & municipality_code %in% fam$new)])
hh[, year := as.integer(year)]
add_areas(hh, c(values, "before_split"))
setkey(hh, year, municipality_code)
out <- file.path(out_dir, "households.qs2")
qs_save(hh, out, compress_level = qs2_level, nthreads = qs2_threads)
message(sprintf("%s: %d rows, %.1f MB", out, nrow(hh), file.size(out) / 2^20))
