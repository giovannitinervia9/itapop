# 03_harmonize.R --------------------------------------------------------------
# Applies the crosswalk to every year and builds a balanced panel on the target
# municipal boundaries. Writes one yearly file (data-raw/output/population_YYYY.qs2)
# for the GitHub release, along with the lookup tables data/regions.rda,
# data/provinces.rda, and data/municipalities.rda.
#
# Counts for 2002-2018 come from the intercensal reconstruction, and counts
# from 2019 onward come from POSAS/STRASA. The reconstruction also publishes
# 2019. That series is not used here, but 12_validate.R checks that it matches
# POSAS 2019 after harmonization.

source("data-raw/config.R")

sources <- read_sources()
sources <- sources[(source == "RIC" & year %in% ric_years) | (source == "POSAS" & year %in% census_years)]
crosswalk <- fread("data-raw/crosswalk.csv", colClasses = list(character = c("code", "target_code")))

# --- Aggregate source codes into target municipalities ---------------------------
sources[crosswalk, on = "code", target_code := i.target_code]
stopifnot(sources[is.na(target_code), .N] == 0)
harm <- sources[, .(pop = sum(pop)), by = .(year, code = target_code, citizenship, sex, age)]
rm(sources)

# --- Build balanced panel grid ---------------------------------------------------
target <- sort(unique(crosswalk$target_code))
grid <- CJ(year = all_years, code = target, citizenship = c("italian", "foreign"),
           sex = c("female", "male"), age = 0:100)
harm <- harm[grid, on = .(year, code, citizenship, sex, age)]

# Municipalities split off from existing ones (Baranzate, Mappano, Misiliscemi)
# have no data before their creation: their residents were counted in the
# parent municipalities. For those years their population is estimated and
# moved out of the parents, so that every year has the 2026 boundaries.
#
# In each cell (citizenship, sex, age) the new municipality's share of the
# parent is taken from the first year with data and applied to earlier years.
# With several parents, the new municipality is split among them in proportion
# to the population each parent lost between the year before the first year with
# data and the year after it. A single year is not enough for Mappano: ISTAT took
# its residents of 1 January 2017 only from Borgaro, Caselle and Leini, and
# apparently corrected this during 2017 with internal moves that lowered Settimo
# Torinese by 1,233 residents and raised the other three. The published figures of
# 2017 are kept. Estimates are whole numbers taken from the parent, so all other totals do
# not change.
# Estimated rows (new municipality and parents) are flagged in `estimated`.
new_mun <- fread(file.path(out_dir, "new_municipalities.csv"), colClasses = list(character = c("parent_code", "new_code")))
# A cell without a row in the sources has no residents, but a municipality without
# any row in a year is an error, except for the new ones before their creation
# (which have no rows, or only zeros in the reconstruction).
absent <- harm[, .(absent = all(is.na(pop))), by = .(year, code)][absent == TRUE]
if (nrow(absent[!code %in% new_mun$new_code])) {
  print(absent[!code %in% new_mun$new_code])
  stop("Municipalities without data in the sources")
}
harm[is.na(pop), pop := 0]
harm[, estimated := FALSE]
tot <- harm[, .(p = sum(pop)), by = .(year, code)]
cells <- c("citizenship", "sex", "age")

for (nc in unique(new_mun$new_code)) {
  parents <- new_mun[new_code == nc, parent_code]
  first <- tot[code == nc & p > 0, min(year)]
  before <- all_years[all_years < first]
  if (!length(before)) next
  stopifnot(tot[code == nc & year >= first, all(p > 0)], first < max(all_years))

  lost <- vapply(parents, function(pc) tot[code == pc & year == first - 1L, p] - tot[code == pc & year == first + 1L, p], 1)
  w <- pmax(lost, 0)
  w <- if (sum(w) > 0) w / sum(w) else rep(1 / length(parents), length(parents))

  n_first <- harm[code == nc & year == first, c(cells, "pop"), with = FALSE]
  setnames(n_first, "pop", "n")
  est_new <- NULL
  for (i in seq_along(parents)) {
    sh <- harm[code == parents[i] & year == first, c(cells, "pop"), with = FALSE][n_first, on = cells]
    sh[, share := fifelse(w[i] * n + pop > 0, w[i] * n / (w[i] * n + pop), 0)]
    par <- harm[code == parents[i] & year %in% before, c("year", "code", cells, "pop"), with = FALSE]
    par[sh, on = cells, share := i.share]
    par[, est := pmin(round(share * pop), pop)]
    harm[par, on = c("year", "code", cells), `:=`(pop = pop - i.est, estimated = TRUE)]
    est_new <- rbind(est_new, par[, c("year", cells, "est"), with = FALSE])
  }
  est_new <- est_new[, .(est = sum(est)), by = c("year", cells)][, code := nc]
  harm[est_new, on = c("year", "code", cells), `:=`(pop = i.est, estimated = TRUE)]
  message(sprintf("%s: estimated %d-%d from %s (weights %s)", nc, min(before), max(before),
                  paste(parents, collapse = ", "), paste(round(w, 3), collapse = ", ")))
}
stopifnot(!anyNA(harm$pop), harm[pop < 0, .N] == 0)

# --- Average population from 1 January in years t and t+1 on the same boundaries -
setkey(harm, code, citizenship, sex, age, year)
harm[, pop_next := shift(pop, type = "lead"), by = .(code, citizenship, sex, age)]
harm[, average_population := (pop + pop_next) / 2]
harm[year == max(all_years), average_population := NA_real_]
harm[, pop_next := NULL]

# --- Build lookup tables from the official municipality list ---------------------
# Set na.strings = "" because "NA" is the province abbreviation for Napoli.
el <- fread(file.path(raw_dir, "elenco_comuni.csv"), encoding = "Latin-1", colClasses = "character", na.strings = "")
# The names of these two columns contain a line break and an accented letter.
one_column <- function(pattern) {
  hit <- grep(pattern, names(el))
  if (length(hit) != 1) stop("Expected one column matching ", pattern, " in elenco_comuni.csv, found ", length(hit))
  el[[hit]]
}
el <- el[, .(
  istat_code = `Codice Comune formato alfanumerico`,
  province_code = as.integer(one_column("^Codice dell'Unit. territoriale sovracomunale")),
  province_name = one_column("^Denominazione dell'Unit. territoriale sovracomunale"),
  province_abbreviation = `Sigla automobilistica`,
  region_code = as.integer(`Codice Regione`),
  region_name = `Denominazione Regione`,
  macro_region = `Ripartizione geografica`
)]
el[, (names(el)) := lapply(.SD, function(x) if (is.character(x)) trimws(enc2utf8(x)) else x)]
stopifnot(setequal(el$istat_code, target), !anyDuplicated(el$istat_code))
el[, macro_region := c("Nord-ovest" = "North-West", "Nord-est" = "North-East", "Centro" = "Center",
                       "Sud" = "South", "Isole" = "Islands")[macro_region]]
stopifnot(!anyNA(el$macro_region))
# Names come from SITUAS on 1 January of the target year: the list above is not
# updated with the names adopted in 2025, and its encoding has no letter "\u010d".
situas <- as.data.table(jsonlite::fromJSON(file.path(raw_dir, sprintf("situas_61_%d.json", target_year)))$resultset)
situas[situas_code_map(), on = "PRO_COM", municipality_code := i.municipality_code]
situas[, istat_code := sprintf("%06d", municipality_code)]
el[situas, on = "istat_code", `:=`(municipality_name = trimws(enc2utf8(i.COMUNE_IT)),
                                   municipality_name_full = trimws(enc2utf8(i.COMUNE)))]
stopifnot(!anyNA(el))

municipalities <- el[, .(municipality_code = as.integer(istat_code), istat_code, municipality_name,
                            municipality_name_full, province_code, region_code)]
setorder(municipalities, municipality_code)
provinces <- unique(el[, .(province_code, province_name, province_abbreviation, region_code)])
setorder(provinces, province_code)
regions <- unique(el[, .(region_code, region_name, macro_region)])
setorder(regions, region_code)
stopifnot(!anyDuplicated(provinces$province_code), !anyDuplicated(regions$region_code))

municipalities <- as.data.frame(municipalities)
provinces <- as.data.frame(provinces)
regions <- as.data.frame(regions)
save(municipalities, file = "data/municipalities.rda", compress = "xz")
save(provinces, file = "data/provinces.rda", compress = "xz")
save(regions, file = "data/regions.rda", compress = "xz")

# --- Write yearly release files --------------------------------------------------
harm[el, on = .(code = istat_code), `:=`(region_code = i.region_code, province_code = i.province_code)]
out <- harm[, .(
  year = as.integer(year),
  region_code, province_code,
  municipality_code = as.integer(code),
  citizenship = factor(citizenship, levels = c("italian", "foreign")),
  sex = factor(sex, levels = c("female", "male")),
  age = as.integer(age),
  population_jan_1 = as.integer(pop),
  average_population,
  estimated
)]
setkey(out, year, municipality_code, citizenship, sex, age)

for (y in all_years) {
  f <- file.path(out_dir, sprintf("population_%d.qs2", y))
  qs_save(out[year == y], f, compress_level = qs2_level, nthreads = qs2_threads)
  message(sprintf("%s  %.1f MB", f, file.size(f) / 2^20))
}
