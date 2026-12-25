# 12_validate.R -----------------------------------------------------------------
# Checks the yearly release files before upload and stops with an error if any
# check fails. Also writes data-raw/output/large_changes.csv, listing
# municipality-years whose total population changed by more than 15%, for manual
# review.

source("data-raw/config.R")

ok <- function(cond, msg) {
  if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE)
  message("ok   ", msg)
}

files <- file.path(out_dir, sprintf("population_%d.qs2", all_years))
ok(all(file.exists(files)), "one release file exists for each year")
d <- rbindlist(lapply(files, qs_read, nthreads = qs2_threads))

load("data/municipalities.rda"); load("data/provinces.rda"); load("data/regions.rda")
src <- read_sources()
new_mun <- fread(file.path(out_dir, "new_municipalities.csv"), colClasses = list(character = "new_code"))

# Table structure ---------------------------------------------------------------
n_mun <- nrow(municipalities)
ok(identical(names(d), c("year", "region_code", "province_code", "municipality_code", "citizenship",
                         "sex", "age", "population_jan_1", "average_population", "estimated")), "expected column names")
ok(all(d[, .N, by = year]$N == n_mun * 2 * 2 * 101), "balanced grid covers every municipality, citizenship, sex, and age each year")
ok(identical(sort(unique(d$age)), 0:100) && identical(levels(d$sex), c("female", "male")) &&
     identical(levels(d$citizenship), c("italian", "foreign")) && setequal(d$year, all_years),
   "ages are 0-100, sex and citizenship have the expected levels, and all years are present")
ok(!anyDuplicated(d, by = c("year", "municipality_code", "citizenship", "sex", "age")), "no duplicate rows by year, municipality, citizenship, sex, and age")
ok(all(d[, uniqueN(municipality_code), by = year]$V1 == n_mun), "same number of municipalities in every year")
ok(setequal(d$municipality_code, municipalities$municipality_code), "release data and lookup table contain the same municipalities")
ok(d[population_jan_1 < 0, .N] == 0 && d[average_population < 0, .N] == 0, "no negative population counts")

# Missing values and estimates --------------------------------------------------
ok(!anyNA(d$population_jan_1), "population_jan_1 has no missing values")
ok(d[year == max(all_years), all(is.na(average_population))], "average_population is NA in the final year")
ok(d[year < max(all_years), !anyNA(average_population)], "average_population is present in all earlier years")
# For each split-off municipality and its parents, the estimated years must be
# exactly 2002 to the year before the split-off's first published year.
est <- unique(d[, .(municipality_code, year, estimated)])
ok(est[, all(.N == length(all_years)), by = municipality_code]$V1 |> all(), "estimated flag is constant within each municipality and year")
first_year <- est[municipality_code %in% as.integer(new_mun$new_code) & !estimated, .(first = min(year)), by = municipality_code]
ok(nrow(first_year) == uniqueN(new_mun$new_code), "every split-off municipality has published data")
fam <- unique(new_mun[, .(municipality_code = as.integer(c(new_code, parent_code)), new = as.integer(new_code)), by = new_code])[, new_code := NULL]
fam <- unique(fam[first_year, on = .(new = municipality_code)])
ok(!anyDuplicated(fam$municipality_code), "each estimated municipality belongs to one split-off family")
est_check <- est[fam, on = "municipality_code"][, .(ok = all(estimated == (year < first))), by = municipality_code]
ok(nrow(est_check) == nrow(fam) && all(est_check$ok), "estimated is TRUE exactly in 2002 to the year before each split-off existed, for the new municipality and its parents")
ok(est[estimated == TRUE, all(municipality_code %in% fam$municipality_code)], "no estimated rows outside split-off families")
# Estimates for the year before the split should be close to the first published year.
jump <- d[municipality_code %in% fam$municipality_code, .(p = sum(population_jan_1)), by = .(municipality_code, year)]
jump <- jump[fam, on = "municipality_code"][year == first - 1L | year == first][order(municipality_code, year)]
jump <- jump[, .(rows = .N, first = first[1], ratio = p[2] / p[1]), by = municipality_code]
print(jump)
ok(nrow(jump) == nrow(fam) && all(jump$rows == 2L) && jump[, all(abs(ratio - 1) < 0.1)],
   "split-off municipalities and their parents change by less than 10% between the last estimated and first published year")

# Territorial hierarchy ---------------------------------------------------------
m <- unique(d[, .(municipality_code, province_code, region_code)])
ok(nrow(m) == n_mun, "each municipality maps to one province and one region")
ok(nrow(merge(m, municipalities, by = c("municipality_code", "province_code", "region_code"))) == n_mun,
   "data hierarchy matches municipalities")
ok(all(municipalities$province_code %in% provinces$province_code), "every municipality province appears in provinces")
ok(!anyNA(provinces) && !anyNA(regions) && !anyNA(municipalities[, c("municipality_code", "municipality_name", "province_code", "region_code")]), "lookup tables contain no missing values")
ok(all(provinces$region_code %in% regions$region_code), "every province region appears in regions")
ok(!anyDuplicated(municipalities[, c("province_code", "municipality_name")]), "municipality names are unique within each province")

# National totals preserved by harmonization ------------------------------------
src_tot <- src[(source == "RIC" & year %in% ric_years) | (source == "POSAS" & year %in% census_years),
               .(src = sum(pop)), by = .(year, citizenship, sex)]
out_tot <- d[, .(out = sum(population_jan_1, na.rm = TRUE)), by = .(year, citizenship = as.character(citizenship), sex = as.character(sex))]
cmp <- merge(src_tot, out_tot, by = c("year", "citizenship", "sex"))
ok(nrow(cmp) == length(all_years) * 4 && cmp[src != out, .N] == 0, "national totals by year, citizenship, and sex match the source files")

# Municipal totals: sources summed through the crosswalk must match the output
# for every municipality and year outside the split-off families, and for each
# family as a whole.
cw <- fread("data-raw/crosswalk.csv", colClasses = list(character = c("code", "target_code")))
stopifnot(!anyDuplicated(cw$code))
src_mun <- src[(source == "RIC" & year %in% ric_years) | (source == "POSAS" & year %in% census_years)][
  cw, on = "code", nomatch = 0][, .(src = sum(pop)), by = .(year, municipality_code = as.integer(target_code))]
out_mun <- d[, .(out = sum(population_jan_1)), by = .(year, municipality_code)]
mun_cmp <- merge(out_mun, src_mun, by = c("year", "municipality_code"), all.x = TRUE)
mun_cmp[fam, on = "municipality_code", family := i.new]
ok(mun_cmp[is.na(src), all(municipality_code %in% as.integer(new_mun$new_code))],
   "only split-off municipalities have years without any row in the sources")
mun_cmp[is.na(src), src := 0]
ok(mun_cmp[is.na(family), all(out == src)], "municipal totals match the sources in every year outside split-off families")
ok(mun_cmp[!is.na(family), .(d = sum(out) - sum(src)), by = .(year, family)][, all(d == 0)],
   "split-off families together match the sources in every year")

# Every cell by citizenship, sex and age must match the sources too, one year at a
# time to limit memory. Split-off families are compared as a whole.
cw_new <- cw[, .(code, municipality_code = as.integer(target_code))]
cw_new[fam, on = "municipality_code", municipality_code := i.new]
cell_diff <- vapply(all_years, function(y) {
  s <- src[year == y & source == (if (y %in% ric_years) "RIC" else "POSAS")][cw_new, on = "code", nomatch = 0]
  s <- s[, .(src = sum(pop)), by = .(municipality_code, citizenship, sex, age)]
  o <- d[year == y, .(municipality_code, citizenship = as.character(citizenship), sex = as.character(sex), age, population_jan_1)]
  o[fam, on = "municipality_code", municipality_code := i.new]
  o <- o[, .(out = sum(population_jan_1)), by = .(municipality_code, citizenship, sex, age)]
  m <- merge(o, s, by = c("municipality_code", "citizenship", "sex", "age"), all = TRUE)
  m[, sum(is.na(out) | out != nafill(src, fill = 0))]
}, 1L)
ok(all(cell_diff == 0L), "population by municipality, citizenship, sex and age matches the sources in every year")

# Residents of Italy aged 0-14, 15-64 and 65 or over published by ISTAT on IstatData
# (dataflows 164_164_DF_DCIS_RICPOPRES2011_1 and 22_289_DF_DCIS_POPRES1_1, read in
# December 2026).
age_known <- data.table(year = c(2002L, 2006L, 2010L, 2014L, 2018L, 2022L, 2026L),
                        young = c(8097137, 8234462, 8415305, 8395227, 8002672, 7489795, 6850052),
                        adult = c(38233212, 38497983, 39121223, 38971624, 38369949, 37488934, 37237356),
                        old = c(10662921, 11556551, 12153788, 12979066, 13565148, 14051404, 14819946))
age_out <- d[year %in% age_known$year, .(young = sum(population_jan_1[age < 15]), adult = sum(population_jan_1[age %in% 15:64]),
                                         old = sum(population_jan_1[age >= 65])), keyby = year]
ok(age_out[, all(young == age_known$young & adult == age_known$adult & old == age_known$old)],
   "residents aged 0-14, 15-64 and 65 or over match the figures published by ISTAT")

# Average population check ------------------------------------------------------
setkey(d, municipality_code, citizenship, sex, age, year)
avg_bad <- d[, .(bad = sum(abs(average_population - (population_jan_1 + shift(population_jan_1, type = "lead")) / 2) > 1e-9,
                           na.rm = TRUE)), by = .(municipality_code)][, sum(bad)]
ok(avg_bad == 0, "average_population equals the mean of 1 January t and t+1 in every cell")

# Agreement between reconstruction and POSAS in 2019 ----------------------------
s19 <- src[year == 2019][cw, on = "code", nomatch = 0][, .(pop = sum(pop)), by = .(source, target_code, citizenship, sex, age)]
s19 <- dcast(s19, target_code + citizenship + sex + age ~ source, value.var = "pop", fill = 0)
diff19 <- s19[, .(d = sum(abs(RIC - POSAS))), by = target_code][d > 0]
ok(nrow(diff19) == 0, "2019 reconstruction and POSAS match for every municipality, citizenship, sex, and age")

# Package crosswalk ------------------------------------------------------------
load("data/municipality_crosswalk.rda")
mc <- as.data.table(municipality_crosswalk)
ok(!anyNA(mc) && !anyDuplicated(mc$code) && all(mc$from_year <= mc$to_year) &&
     identical(mc$istat_code, sprintf("%06d", mc$code)) && all(mc$municipality_code %in% municipalities$municipality_code),
   "municipality_crosswalk has one complete row per code and maps only to 2026 municipalities")
ok(all(municipalities$municipality_code %in% mc[to_year == max(all_years), municipality_code[code == municipality_code]]),
   "every 2026 municipality code maps to itself in 2026")
sard_new <- mc[code %/% 1000L %in% 112:119]
ok(nrow(sard_new) == 377L && !anyDuplicated(sard_new$municipality_code) &&
     all(sard_new$municipality_code %in% municipalities$municipality_code[municipalities$region_code == 20L]) &&
     mc[code == 112050L, municipality_code] == 90064L && mc[code == 118006L, municipality_code] == 92009L,
   "the 377 SITUAS 2026 Sardinian codes map one-to-one to Sardinian municipalities (Sassari, Cagliari)")

# Spot checks against official ISTAT codes --------------------------------------
known <- data.table(
  municipality_code = c(15146L, 15209L, 58091L, 58120L, 27042L, 27044L, 16024L, 18110L, 68028L, 1272L, 63049L, 82053L),
  municipality_name = c("Milano", "Sesto San Giovanni", "Roma", "Fiumicino", "Venezia", "Cavallino-Treporti",
                        "Bergamo", "Pavia", "Pescara", "Torino", "Napoli", "Palermo")
)
chk <- merge(known, municipalities, by = "municipality_code", suffixes = c("", ".lk"))
ok(nrow(chk) == nrow(known) && all(chk$municipality_name == chk$municipality_name.lk), "spot check of known municipality codes matches official names")
# The names come from SITUAS. The population file of the target year is another
# source of the same names, apart from the spaces around hyphens.
pos_dir <- file.path(tempdir(), "itapop_names")
pos_file <- utils::unzip(file.path(raw_dir, sprintf("posas_%d.zip", target_year)), exdir = pos_dir)
pos_names <- unique(fread(pos_file, skip = 1, sep = ";", encoding = "UTF-8", colClasses = list(character = 1), select = 1:2))
unlink(pos_dir, recursive = TRUE)
setnames(pos_names, c("istat_code", "published"))
pos_names <- merge(pos_names, municipalities, by = "istat_code", all = TRUE)
no_spaces <- function(x) gsub(" *- *", "-", trimws(x))
diff_names <- pos_names[is.na(published) | is.na(municipality_name_full) | no_spaces(published) != no_spaces(municipality_name_full)]
if (nrow(diff_names)) print(diff_names[, .(istat_code, published, municipality_name_full)])
ok(nrow(pos_names) == n_mun && nrow(diff_names) == 0, "municipality names match those of the last population file")
ok(all(startsWith(municipalities$municipality_name_full, municipalities$municipality_name)) &&
     !any(grepl("[?[:cntrl:]]", municipalities$municipality_name_full)),
   "full names start with the Italian name and have no lost characters")
big <- d[year == max(all_years), .(p = sum(population_jan_1)), by = municipality_code][order(-p)][1:3]
ok(identical(big$municipality_code, c(58091L, 15146L, 63049L)), "largest municipalities are Roma, Milano, and Napoli")

# Municipal classifications (added by 04_classifications.R) ---------------------
mc_cols <- c("municipality_code", "istat_code", "municipality_name", "municipality_name_full", "province_code",
             "region_code", "altitude_zone", "altitude", "area_km2", "coastal", "island", "degurba", "inner_area")
ok(identical(names(municipalities), mc_cols), "municipalities has the 6 lookup columns followed by the 7 classification columns")
cls <- as.data.table(municipalities)
ok(!anyNA(cls), "classification columns have no missing values")
ok(identical(levels(cls$altitude_zone), c("Montagna interna", "Montagna litoranea", "Collina interna", "Collina litoranea", "Pianura")) &&
     identical(levels(cls$degurba), c("Citt\u00e0", "Piccole citt\u00e0 e sobborghi", "Zone rurali")) &&
     identical(levels(cls$inner_area), c("Polo", "Polo intercomunale", "Cintura", "Intermedio", "Periferico",
                                         "Ultraperiferico")) &&
     is.logical(cls$coastal) && is.logical(cls$island) && is.integer(cls$altitude) && is.numeric(cls$area_km2),
   "classification columns have the expected types and levels")
ok(all(table(cls$altitude_zone) > 0) && all(table(cls$degurba) > 0) && all(table(cls$inner_area) > 0),
   "every class of altitude_zone, degurba and inner_area is used")
ok(cls[, all(altitude >= -10 & altitude <= 2100) && all(area_km2 > 0)] && abs(sum(cls$area_km2) - 302070) < 300,
   "altitudes lie between -10 and 2,100 m, areas are positive and sum to about 302,070 km2")
ok(identical(cls[island == TRUE & !coastal, municipality_code], 17111L),
   "every small-island municipality is coastal except Monte Isola, on Lake Iseo")
ok(cls[region_code %in% c(19L, 20L) & island, .N] < cls[island == TRUE, .N] && cls[island == TRUE, .N] > 20 &&
     cls[island == TRUE, .N] < 50, "small-island municipalities are between 20 and 50, and not only in Sicily and Sardinia")
spot <- cls[.(c(58091L, 15146L, 7022L, 84020L, 63049L, 27042L, 22205L)), on = "municipality_code"]
ok(identical(spot$coastal, c(TRUE, FALSE, FALSE, TRUE, TRUE, TRUE, FALSE)) &&
     identical(as.character(spot$altitude_zone), c("Pianura", "Pianura", "Montagna interna", "Pianura", "Collina litoranea",
                                                   "Pianura", "Montagna interna")) &&
     identical(spot$island, c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE)) &&
     identical(as.character(spot$degurba[c(1, 2, 5)]), rep("Citt\u00e0", 3)) &&
     identical(as.character(spot$inner_area[c(1, 2, 5)]), rep("Polo", 3)) &&
     identical(as.character(spot$inner_area[4]), "Ultraperiferico"),
   "spot checks: Roma coastal plain, Milano inland plain, Courmayeur inner mountain, Lampedusa e Linosa island")
merges <- fread(file.path(out_dir, "classification_merges.csv"))
ok(merges[source_field != "ALT", all(same_as_largest)],
   "municipalities merged after the classification date have the classes of their largest component")

# Demographic balance (built by 05_balance.R) -------------------------------------
b <- qs_read(file.path(out_dir, "balance.qs2"), nthreads = qs2_threads)
flow_cols <- c("births", "deaths", "internal_in", "internal_out", "foreign_in", "foreign_out")
bal_items <- c("population_jan_1", flow_cols, "citizenship_change", "territorial_change", "statistical_adjustment",
               "population_dec_31")
ok(identical(names(b), c("year", "region_code", "province_code", "municipality_code", "citizenship", "sex", bal_items,
                         "before_split")), "balance has the expected columns")
ok(setequal(b$year, balance_years) && all(b[, .N, by = year]$N == n_mun * 4L) &&
     !anyDuplicated(b, by = c("year", "municipality_code", "citizenship", "sex")) &&
     setequal(b$municipality_code, municipalities$municipality_code) &&
     nrow(unique(b[, .(municipality_code, province_code, region_code)])) == n_mun,
   "balance has one row for each year, municipality, citizenship and sex")
ok(all(vapply(b[, ..bal_items], is.integer, TRUE)) &&
     all(b[, lapply(.SD, min, na.rm = TRUE), .SDcols = c("population_jan_1", flow_cols, "population_dec_31")] >= 0),
   "balance items are whole numbers, and populations and flows are not negative")
z <- copy(b)[, (bal_items) := lapply(.SD, nafill, fill = 0L), .SDcols = bal_items]
ok(z[, all(population_jan_1 + births - deaths + internal_in - internal_out + foreign_in - foreign_out + citizenship_change +
             territorial_change + statistical_adjustment == population_dec_31)],
   "population on 1 January plus all items equals population on 31 December in every row")
ok(b[, all(is.na(territorial_change) == (year < 2019) | before_split) &&
         all(is.na(statistical_adjustment) == (year < 2019) | before_split)],
   "territorial changes and statistical adjustments are missing only before 2019")
new_codes <- unique(as.integer(new_mun$new_code))
ok(b[, all(is.na(births) == (before_split & municipality_code %in% new_codes))] &&
     b[, all(is.na(births) == is.na(deaths) & is.na(births) == is.na(internal_in) & is.na(births) == is.na(foreign_out) &
               is.na(births) == is.na(citizenship_change))],
   "flows are missing only for split-off municipalities before the split")
ok(nrow(fsetdiff(unique(b[, .(municipality_code, year, before_split)]),
                 unique(d[year %in% balance_years, .(municipality_code, year, before_split = estimated)]))) == 0,
   "before_split marks the same municipalities and years as estimated in the population files")
ok(b[, .(s = sum(internal_in, na.rm = TRUE) - sum(internal_out, na.rm = TRUE),
         c = sum(citizenship_change, na.rm = TRUE), t = sum(territorial_change, na.rm = TRUE)), by = year][, all(s == 0 & c == 0 & t == 0)],
   "internal moves, citizenship changes and territorial changes sum to zero in Italy every year")
# Populations at both ends of each year must equal the 1 January files.
pop <- d[, .(pop = sum(population_jan_1)), by = .(year, municipality_code, citizenship, sex)]
start <- pop[b, on = .(year, municipality_code, citizenship, sex)]
end <- pop[copy(b)[, year := year + 1L], on = .(year, municipality_code, citizenship, sex)]
ok(start[before_split == FALSE, all(pop == population_jan_1)], "population_jan_1 equals the population files")
ok(end[before_split == FALSE, all(pop == population_dec_31)], "population_dec_31 equals the population files of the next year")
fam_pop <- merge(start[before_split == TRUE], fam[, .(municipality_code, new)], by = "municipality_code")
ok(fam_pop[, .(d = sum(pop) - sum(population_jan_1, na.rm = TRUE)), by = .(year, new, citizenship, sex)][, all(d == 0)],
   "before the split, each family as a whole has the same 1 January population as the population files")
nat <- b[, .(births = sum(births, na.rm = TRUE), deaths = sum(deaths, na.rm = TRUE)), by = year]
ok(nat[year == 2002, births == 538198L && deaths == 557393L] && nat[year == 2018, births == 439747L && deaths == 633133L] &&
     nat[year == 2020, births == 404892L && deaths == 740317L], "national births and deaths match the ISTAT figures (2002, 2018, 2020)")

# Marital status, households and countries ----------------------------------------
pop_age <- d[year %in% marital_years, .(pop = sum(population_jan_1)), by = .(year, municipality_code, sex, age)]
m <- rbindlist(lapply(file.path(out_dir, sprintf("marital_status_%d.qs2", marital_years)), qs_read, nthreads = qs2_threads))
statuses <- c("single", "married", "divorced", "widowed")
ok(identical(names(m), c("year", "region_code", "province_code", "municipality_code", "sex", "age", statuses, "before_split")) &&
     nrow(m) == n_mun * 2 * 101 * length(marital_years) && !anyDuplicated(m, by = c("year", "municipality_code", "sex", "age")),
   "marital status has the expected columns and one row per year, municipality, sex and age")
m[, total := rowSums(.SD), .SDcols = statuses]
m <- pop_age[m, on = .(year, municipality_code, sex, age)]
ok(m[before_split == FALSE, all(total == pop)], "marital statuses add up to the population files")
ok(m[before_split == TRUE, .(d = sum(pop) - sum(total, na.rm = TRUE)), by = .(year, sex, age)][, all(d == 0)],
   "before the split, Trapani holds the marital statuses of Misiliscemi")
ok(m[age < 15, all(married + divorced + widowed == 0, na.rm = TRUE)], "nobody under 15 is or was married")

h <- qs_read(file.path(out_dir, "households.qs2"))
ok(nrow(h) == n_mun * length(household_years) && !anyDuplicated(h, by = c("year", "municipality_code")),
   "households have one row per year and municipality")
dec <- b[, .(dec = if (all(is.na(population_dec_31))) NA_integer_ else sum(population_dec_31, na.rm = TRUE)),
         by = .(year, municipality_code)]
h <- dec[h, on = .(year, municipality_code)]
ok(h[!is.na(households), all(household_population + institutional_population == dec)],
   "residents in households and institutional households add up to the balance")
# Households in Italy published by ISTAT on IstatData (dataflow
# 22_315_DF_DCIS_POPORESBIL1_1, item NUMPRHO_CP, read in December 2026).
ok(identical(h[, .(n = sum(households, na.rm = TRUE)), keyby = year]$n,
             c(25847172L, 26205757L, 26206246L, 26400326L, 26562568L, 26670169L, 26789666L)),
   "households in Italy match the figures published by ISTAT")
ok(h[!is.na(households), all(household_population >= households & institutional_population >= institutional_households &
                               household_population / households < 4)],
   "no municipality has fewer residents than households, or an average household of four or more")

load("data/countries.rda")
ok(!anyDuplicated(countries$country_code) && !anyNA(countries$country_name), "countries have unique codes and names")
pop_mun <- d[, .(pop = sum(population_jan_1), foreign = sum(population_jan_1[citizenship == "foreign"])), by = .(year, municipality_code, sex)]
for (type in c("citizenship", "birth")) {
  o <- rbindlist(lapply(file.path(out_dir, sprintf("origin_%s_%d.qs2", type, origin_years)), qs_read, nthreads = qs2_threads))
  ok(all(na.omit(o$country_code) %in% countries$country_code) && all(o[, uniqueN(municipality_code), by = year]$V1 == n_mun) &&
       !anyDuplicated(o, by = c("year", "municipality_code", "country_code", "sex")),
     paste(type, "files cover every municipality and use known countries"))
  ok(identical(names(o), c("year", "region_code", "province_code", "municipality_code", "country_code", "sex",
                           "population_jan_1", "incomplete", "before_split")), paste(type, "files have the expected columns"))
  marked <- unique(o[incomplete == TRUE, .(year, municipality_code)])
  ok(!anyNA(o$incomplete) && setequal(marked[, paste(year, municipality_code)],
                                      c("2019 4023", "2019 4203", "2019 19017", "2019 19107", "2026 24027", "2026 24071")) &&
       nrow(marked[o[incomplete == FALSE], on = .(year, municipality_code), nomatch = NULL]) == 0,
     paste(type, "files mark as incomplete every row of the six known municipalities and years, and no other"))
  s <- o[, .(total = sum(population_jan_1), foreign_o = sum(population_jan_1[country_code != 100L]), split = before_split[1]),
         by = .(year, municipality_code, sex)]
  s <- pop_mun[s, on = .(year, municipality_code, sex)]
  ok(s[is.na(total) & split == FALSE, all(year == 2026 & municipality_code %in% c(24027L, 24071L))],
     paste(type, "files miss only the two known municipalities of 2026"))
  # Published total of Italy for every country and sex, in every year. The 2026 files
  # count Castegnero and Nanto only there.
  it <- rbindlist(lapply(origin_years, function(y) {
    tmp <- file.path(tempdir(), "itapop_origin_check")
    unlink(tmp, recursive = TRUE)
    f <- utils::unzip(file.path(raw_dir, sprintf("origin_%s_%d.zip", type, y)), exdir = tmp)
    x <- fread(f, sep = ";", encoding = "UTF-8", na.strings = "", colClasses = list(character = 2), showProgress = FALSE)
    unlink(tmp, recursive = TRUE)
    setnames(x, c("year", "code", "area", "country_code", "country_name", "country_area", "continent", "male", "female", "total"))
    x[code == "IT" | area == "Italia", .(year, country_name, male, female)]
  }))
  it <- melt(it, id.vars = c("year", "country_name"), variable.name = "sex", value.name = "published", variable.factor = FALSE)
  nat_o <- o[!is.na(country_code), .(n = sum(population_jan_1)), by = .(year, country_code, sex = as.character(sex))]
  nat_o[countries, on = "country_code", country_name := i.country_name]
  it <- merge(it[published > 0], nat_o[n > 0], by = c("year", "country_name", "sex"), all = TRUE)
  ok(it[year < 2026, !anyNA(published) && !anyNA(n) && all(n == published)],
     paste(type, "files have the published national residents of every country and sex before 2026"))
  it[is.na(n), n := 0L]
  ok(it[year == 2026, !anyNA(published) && all(n <= published) && sum(published - n) ==
          pop_mun[year == 2026 & municipality_code %in% c(24027L, 24071L), sum(pop)]],
     paste(type, "files lack only the residents of Castegnero and Nanto in 2026"))
  bad <- s[split == FALSE & !is.na(total) & total != pop]
  # Known differences of the ISTAT files: four municipalities in 2019 (see
  # 08_origin.R), one to three persons between the sexes in 13 municipalities in
  # 2021, and one person in the total of four municipalities in 2022.
  known_2019 <- data.table(municipality_code = c(4023L, 4203L, 19017L, 19107L), known = c(195L, -195L, 387L, -387L))
  bad_mun <- bad[, .(gap = sum(total) - sum(pop)), by = .(year, municipality_code)]
  ok(nrow(bad_mun[year == 2019]) == 4L && bad_mun[year == 2019][known_2019, on = "municipality_code", all(gap == known)] &&
       bad[year != 2019, all(year %in% 2021:2022 & abs(total - pop) <= 3)] &&
       bad_mun[year == 2021, .N == 13L && all(gap == 0)] && bad_mun[year == 2022, .N == 4L && all(abs(gap) == 1)],
     paste(type, "files equal the population files, except for known ISTAT differences"))
  ok(all(s[!(year == 2026 & is.na(total)), .(d = sum(pop) - sum(total, na.rm = TRUE)), by = year]$d == 0),
     paste(type, "files have the national totals of the population files"))
  if (type == "citizenship") {
    f <- s[split == FALSE & !is.na(total) & foreign_o != foreign]
    ok(f[, all((year == 2019 & municipality_code %in% known_2019$municipality_code & abs(foreign_o - foreign) <= 23) |
                 (year %in% 2021:2022 & abs(foreign_o - foreign) <= 3))],
       "foreign residents equal the population files, except for known ISTAT differences")
    # Foreign residents by country published by ISTAT on IstatData (dataflow
    # 29_317_DF_DCIS_POPSTRCIT1_1, read in December 2026).
    main <- data.table(country_name = rep(c("Romania", "Albania", "Marocco", "Cina", "Ucraina"), 2),
                       year = rep(c(2019L, 2025L), each = 5),
                       published = c(1143859, 423212, 406112, 283430, 227867, 1053042, 414622, 412457, 311250, 287187))
    ok(nat_o[, .(n = sum(n)), by = .(country_name, year)][main, on = c("country_name", "year"), !anyNA(n) && all(n == published)],
       "residents of the main foreign citizenships match the figures published by ISTAT")
  }
}

# Education, employment and income -------------------------------------------------
# 31 December of year y is the same moment as 1 January of year y + 1.
# `source_codes` holds the codes of the categories in the source, in the same order.
check_census <- function(name, categories, breaks, labels, years, column, source_codes) {
  x <- qs_read(file.path(out_dir, paste0(name, ".qs2")))
  ok(identical(names(x), c("year", "region_code", "province_code", "municipality_code", "sex", "age_group", categories, "before_split")) &&
       nrow(x) == n_mun * 2 * 4 * length(years) && !anyDuplicated(x, by = c("year", "municipality_code", "sex", "age_group")),
     paste(name, "has the expected columns and one row per year, municipality, sex and age group"))
  # The national rows of the source, by category, sex and age group. The municipal
  # figures of employment are rounded to three decimals.
  files <- list.files(raw_dir, sprintf("^%s_.*\\.csv$", name), full.names = TRUE)
  it <- unique(rbindlist(lapply(files, function(f) {
    fread(f, select = c("REF_AREA", "GENDER", "AGE_NOCLASS", column, "TIME_PERIOD", "OBS_VALUE"),
          colClasses = list(character = c("REF_AREA", column)))[REF_AREA == "IT"]
  })))
  setnames(it, column, "code")
  it <- it[code %in% source_codes & TIME_PERIOD %in% years,
           .(year = TIME_PERIOD, sex = fifelse(GENDER == "F", "female", "male"),
             age_group = labels[match(AGE_NOCLASS, c(paste0("Y", labels[1:3]), "Y_GE65"))],
             category = categories[match(code, source_codes)], published = OBS_VALUE)]
  nat <- melt(x[, lapply(.SD, sum, na.rm = TRUE), by = .(year, sex = as.character(sex), age_group = as.character(age_group)), .SDcols = categories],
              id.vars = c("year", "sex", "age_group"), variable.name = "category", value.name = "n", variable.factor = FALSE)
  nat <- merge(nat, it, by = c("year", "sex", "age_group", "category"), all = TRUE)
  message(sprintf("%s: national figures differ from the source by at most %.3f", name, nat[, max(abs(n - published))]))
  ok(nrow(nat) == length(years) * 2 * 4 * length(categories) && !anyNA(nat$n) && !anyNA(nat$published) &&
       nat[, all(abs(n - published) < 0.5)], paste(name, "has the published national figures of every category, sex and age group"))
  p <- d[year %in% (years + 1L) & age >= breaks[1]]
  p <- p[, .(pop = sum(population_jan_1)), by = .(year = year - 1L, municipality_code, sex, age_group = labels[findInterval(age, breaks)])]
  x[, `:=`(age_group = as.character(age_group), total = rowSums(.SD)), .SDcols = categories]
  x <- p[x, on = .(year, municipality_code, sex, age_group)]
  ok(!anyNA(x$pop), paste(name, "matches the population files by age group"))
  bad <- x[before_split == FALSE & (is.na(total) | abs(total - pop) > 0.01)]
  message(sprintf("%s: %d groups in %d municipalities differ from the population, by at most %s", name, nrow(bad),
                  uniqueN(bad$municipality_code), if (nrow(bad)) max(abs(bad$total - bad$pop)) else 0))
  # Three estimates of Longobardi in 2025 add up to a number of residents with decimals.
  ok(bad[, all(municipality_code == 78067L & year == 2025 & abs(total - pop) < 1)], paste(name, "categories add up to the population of the next 1 January"))
  ok(x[before_split == TRUE, .(d = sum(pop) - sum(total, na.rm = TRUE)), by = .(year, sex, age_group)][, all(abs(d) < 0.01)],
     paste("before the split, Trapani holds the", name, "of Misiliscemi"))
}
check_census("education", c("none", "primary", "lower_secondary", "upper_secondary", "bachelor", "master_or_phd"),
             c(9, 25, 50, 65), c("9-24", "25-49", "50-64", "65+"), education_years,
             "EDU_ATTAIN", c("NED", "PSE", "LSE", "USE_IF", "BL", "ML_RDD"))
check_census("employment", c("employed", "unemployed", "retired", "student", "homemaker", "other"),
             c(15, 25, 50, 65), c("15-24", "25-49", "50-64", "65+"), employment_years,
             "CUR_ACT_STAT", c("1", "12", "24", "5", "4", "7"))

inc <- lapply(c(total = "total", class = "class", source = "source"), function(k) qs_read(file.path(out_dir, sprintf("income_%s.qs2", k))))
rows <- n_mun * length(income_years)
# The category "undisclosed" is only in the years with total income, from 2023.
ok(nrow(inc$total) == rows && nrow(inc$class) == rows * 8 + n_mun * sum(income_years >= 2023) && nrow(inc$source) == rows * 7 &&
     !anyDuplicated(inc$total, by = c("year", "municipality_code")) &&
     !anyDuplicated(inc$class, by = c("year", "municipality_code", "income_class")) &&
     !anyDuplicated(inc$source, by = c("year", "municipality_code", "income_source")),
   "income has one row per year, municipality and class or source")
new_codes <- c(15250L, 1316L, 81025L)
ok(inc$total[is.na(taxpayers) | is.na(taxable_income) | is.na(net_tax), all(before_split & municipality_code %in% new_codes)] &&
     inc$total[year >= 2023, !anyNA(total_income)] && inc$total[year < 2023, all(is.na(total_income))],
   "income totals are missing only before a split, and total income before 2023")
for (k in c("total_income", "taxable_income", "net_tax")) {
  ok(inc$total[, all(is.na(get(k)) == is.na(get(paste0(k, "_taxpayers"))))] &&
       inc$total[!is.na(get(k)), all(get(paste0(k, "_taxpayers")) <= taxpayers)],
     paste("the taxpayers with", k, "are present with the amount and no more than all taxpayers"))
}
# Totals of all the rows of the source files, minus those without a municipality.
ok(inc$total[, .(n = sum(taxpayers, na.rm = TRUE)), by = year][, n[year == 2002] == 39938515 &&
     n[year == 2008] == 41802902 - 207555 && n[year == 2024] == 42837963 - 5305], "taxpayers match the source files (2002, 2008, 2024)")
for (k in c("class", "source")) {
  ok(inc[[k]][, all(is.na(taxpayers) == is.na(income)) && all(incomplete[is.na(taxpayers) & !before_split])],
     paste("hidden values by", k, "are marked as incomplete"))
}
s <- inc$class[income_class != "undisclosed", .(n = sum(taxpayers, na.rm = TRUE), a = sum(income, na.rm = TRUE), incomplete = any(incomplete)), by = .(year, municipality_code)]
s <- inc$total[s, on = .(year, municipality_code)]
# Total income without a published class, recomputed from the two files.
u <- inc$class[income_class == "undisclosed"][s[year >= 2023], on = .(year, municipality_code)]
ok(inc$class[income_class == "undisclosed", all(year >= 2023)] && identical(levels(inc$class$income_class)[9], "undisclosed") &&
     u[, !anyNA(income) && !any(incomplete) && all(income == total_income - a) && all(taxpayers == total_income_taxpayers - n)],
   "undisclosed income is total income minus the published classes, from 2023, for taxpayers and amounts")
ok(u[, all(income >= 0 & taxpayers >= 0) && all((income == 0) == !i.incomplete) && all((taxpayers == 0) == !i.incomplete)],
   "undisclosed income is never negative, and is zero exactly where no class is hidden")
for (k in list("region_code", "province_code", character())) {
  a <- inc$class[year >= 2023, .(a = sum(income, na.rm = TRUE), n = sum(taxpayers, na.rm = TRUE)), by = c("year", k)]
  b <- inc$total[year >= 2023, .(b = sum(total_income), m = sum(total_income_taxpayers)), by = c("year", k)]
  ok(a[b, on = c("year", k)][, all(a == b & n == m)],
     paste("all the income classes add up to total income by", if (length(k)) sub("_code", "", k) else "year"))
}
# Averages of the MEF summary of 2024, rounded to ten euros.
avg <- rbind(inc$total[year == 2024, .(area = "Italy", total_income, total_income_taxpayers, net_tax, net_tax_taxpayers)],
             inc$total[year == 2024 & region_code %in% c(3, 18), .(area = fifelse(region_code == 3, "Lombardia", "Calabria"),
                                                                 total_income, total_income_taxpayers, net_tax, net_tax_taxpayers)])
avg <- avg[, .(income = round(sum(total_income) / sum(total_income_taxpayers), -1),
               tax = round(sum(net_tax) / sum(net_tax_taxpayers), -1)), keyby = area]
ok(identical(avg["Italy", income], 25820) && identical(avg["Italy", tax], 5790) && identical(avg["Lombardia", income], 30200) &&
     identical(avg["Calabria", income], 19020), "average total income and net tax are those published by the MEF for 2024")
# The amounts of the class "0 or less" are losses, and all the others are positive. This
# class was not published in 2006 and 2007.
low <- inc$class$income_class == "0 or less"
ok(inc$class[low, all(income <= 0, na.rm = TRUE)] && inc$class[!low, all(income >= 0, na.rm = TRUE)],
   "income is negative or zero in the class \"0 or less\" and positive in the others")
ok(inc$class[low & year %in% 2006:2007, all(is.na(taxpayers)) && all(incomplete | before_split)] &&
     inc$class[, any(taxpayers > 0, na.rm = TRUE), by = .(year, income_class)][V1 == FALSE, .N] == 2 &&
     inc$source[, any(taxpayers > 0, na.rm = TRUE), by = .(year, income_source)][, all(V1)] &&
     inc$total[, lapply(.SD, function(v) any(v > 0, na.rm = TRUE)), by = year, .SDcols = c("taxpayers", "taxable_income", "net_tax")][, all(taxpayers & taxable_income & net_tax)],
   "no income class, source or total is zero in every municipality of a year")

# Taxpayers and amounts of every year, class and source against the source files, read
# again here. Rows without a municipality are left out, and so are the cells where only
# one of the two values is blank.
raw_income <- function(y) {
  dir <- file.path(tempdir(), paste0("income_", y))
  x <- fread(utils::unzip(file.path(raw_dir, sprintf("income_%d.zip", y)), exdir = dir)[1], sep = ";", encoding = "Latin-1", fill = TRUE)
  unlink(dir, recursive = TRUE)
  head <- tolower(iconv(names(x), "latin1", "ASCII", sub = ""))
  x <- x[!x[[grep("^codice istat( comune)?$", head)]] %in% c(0, NA)]
  key <- c("taxable_income" = "imponibile -", "net_tax" = "imposta netta", "total_income" = "complessivo -",
           "0 or less" = "minore", "0-10000" = "da 0 a", "10000-15000" = "da 10000 ", "15000-26000" = "da 15000 ",
           "26000-55000" = "da 26000 ", "55000-75000" = "da 55000 ", "75000-120000" = "da 75000 ", "120000+" = "oltre",
           "employment" = "dipendente", "pension" = "pensione", "self_employment" = "autonomo", "business_ordinary" = "ordinaria",
           "business_simplified" = "semplificata", "partnership" = "partecipazione", "buildings" = "fabbricati")
  # The number of taxpayers has no amount: it is compared in the column of the amounts.
  all <- data.table(year = y, item = "taxpayers", n = 0, a = sum(x[[grep("^numero contribuenti", head)]]))
  rbind(all, rbindlist(lapply(names(key), function(k) {
    # Section E-II of self-employment, published only until 2003, is not used.
    cols <- setdiff(grep(key[[k]], head, fixed = TRUE), grep("e-ii", head, fixed = TRUE))
    n <- cols[grepl("frequenza", head[cols])]
    a <- cols[grepl("ammontare", head[cols])]
    if (!length(n)) return(NULL)
    use <- lapply(seq_along(n), function(i) !is.na(x[[n[i]]]) & !is.na(x[[a[i]]]))
    data.table(year = y, item = k, n = sum(sapply(seq_along(n), function(i) sum(as.numeric(x[[n[i]]][use[[i]]])))),
               a = sum(sapply(seq_along(n), function(i) sum(as.numeric(x[[a[i]]][use[[i]]])))))
  })))
}
r <- rbindlist(lapply(income_years, raw_income))
r[item == "0 or less" & year == 2008, a := -a]
p <- rbind(inc$class[, .(year, item = as.character(income_class), taxpayers, income)], inc$source[, .(year, item = as.character(income_source), taxpayers, income)],
           rbindlist(lapply(c("taxpayers", "total_income", "taxable_income", "net_tax"), function(k) {
             inc$total[, .(year, item = k, taxpayers = if (k == "taxpayers") NA_integer_ else get(paste0(k, "_taxpayers")), income = get(k))]
           })))
p <- p[, .(n = sum(taxpayers, na.rm = TRUE), a = sum(income, na.rm = TRUE)), by = .(year, item)]
r <- p[r, on = .(year, item)]
ok(nrow(r) == 18 * length(income_years) + 2 && r[, all(a == i.a & n == i.n)],
   "taxpayers and amounts, in total and by class and source, match the source files in every year")

# Billion euros published by the MEF in the yearly reports on tax returns, which include
# hidden values and taxpayers without a municipality: the files may be slightly lower.
mef <- fread("year, item, published
2008, employment, 415.28
2008, 0 or less, -2.33
2012, employment, 422
2012, pension, 239
2012, buildings, 21.17
2017, employment, 449
2017, net_tax, 157.5
2017, buildings, 27.1
2019, employment, 473
2019, net_tax, 165.1
2022, employment, 519.2
2022, net_tax, 174.2
2022, buildings, 25.4
2023, total_income, 1027.7
2023, net_tax, 189.9
2023, employment, 554.3
2023, pension, 308.4
2024, total_income, 1076.3
2024, net_tax, 197.4
2024, buildings, 26.6")
mef <- p[mef, on = .(year, item)]
message(sprintf("Income amounts over the published ones: from %.4f to %.4f", min(mef[, a / 1e9 / published]), max(mef[, a / 1e9 / published])))
ok(mef[, all(abs(a / 1e9 / published - 1) < fifelse(item == "0 or less", 0.02, 0.003))], "income amounts match the MEF reports")

# Taxpayers whose income is not part of total income are in no class.
message(sprintf("Taxpayers in an income class, over all taxpayers: from %.3f to %.3f by year",
                min(s[, sum(n) / sum(taxpayers, na.rm = TRUE), by = year]$V1), max(s[, sum(n) / sum(taxpayers, na.rm = TRUE), by = year]$V1)))
ok(s[!is.na(taxpayers), all(n <= taxpayers)] && all(s[, sum(n) / sum(taxpayers, na.rm = TRUE), by = year]$V1 > 0.96),
   "income classes cover no more than all taxpayers, and at least 96% of them")
ok(s[incomplete == FALSE & year >= 2023, all(a == total_income & n == total_income_taxpayers)], "income classes add up to total income when no value is hidden")
s <- d[, .(pop = sum(population_jan_1)), by = .(year, municipality_code)][s, on = .(year, municipality_code)]
message(sprintf("Taxpayers per resident: from %.2f to %.2f", min(s$taxpayers / s$pop, na.rm = TRUE), max(s$taxpayers / s$pop, na.rm = TRUE)))
ok(s[!is.na(taxpayers) & pop >= 500, all(taxpayers / pop > 0.25 & taxpayers / pop < 1.9)], "taxpayers are plausible compared with residents")

# Fragility -----------------------------------------------------------------------
fr <- lapply(c("2021" = "2021", "2018" = "2018"), function(b) qs_read(file.path(out_dir, sprintf("fragility_%s.qs2", b))))
for (b in names(fr)) {
  x <- fr[[b]]
  ok(setequal(x$year, fragility_years[[b]]) && all(x[, uniqueN(municipality_code), by = year]$V1 == n_mun) &&
       !anyDuplicated(x, by = c("year", "municipality_code", "fragility_class")) && all(x$fragility_class %in% c(1:10, NA)),
     paste("fragility, base", b, "covers every municipality and has classes from 1 to 10"))
  p <- d[, .(pop = sum(population_jan_1)), by = .(year = year - 1L, municipality_code)]
  s <- p[x[, .(total = sum(population_dec_31), before_split = before_split[1]), by = .(year, municipality_code)], on = .(year, municipality_code)]
  ok(s[before_split == FALSE, all(total == pop)] && s[, sum(total, na.rm = TRUE) == sum(pop), by = year][, all(V1)],
     paste("fragility, base", b, "has the residents of the next 1 January"))
  ok(x[, all(is.na(fragility_index) == is.na(fragility_class))] && x[, all(between(fragility_index, 80, 140), na.rm = TRUE)],
     paste("fragility, base", b, "has an index wherever it has a class"))
  # Mergers can mix the values of one class, so only its order is checked.
  ok(x[!is.na(fragility_class), median(fragility_index), keyby = .(year, fragility_class)][, all(diff(V1) > 0), by = year][, all(V1)],
     paste("fragility, base", b, "has a higher index in higher classes"))
  italy <- x[year == as.integer(b), weighted.mean(fragility_index, population_dec_31, na.rm = TRUE)]
  message(sprintf("Mean fragility index of residents in %s: %.2f", b, italy))
  ok(x[is.na(fragility_class), all(municipality_code == 81025L)], paste("fragility, base", b, "misses only Misiliscemi"))
}
# Shares of residents published by ISTAT for 2023 (Stat Focus, 10 December 2026).
sh <- fr[["2021"]][year == 2023, .(high = 100 * sum(population_dec_31[fragility_class >= 9], na.rm = TRUE) / sum(population_dec_31),
                                   low = 100 * sum(population_dec_31[fragility_class <= 2], na.rm = TRUE) / sum(population_dec_31))]
message(sprintf("Residents in classes 9-10 and 1-2 in 2023: %.2f%%, %.2f%%", sh$high, sh$low))
ok(round(sh$high, 1) == 9.2 && round(sh$low, 1) == 41.7, "residents by fragility class match the ISTAT publication")

# Elections -----------------------------------------------------------------------
election_data <- function(what, e) qs_read(file.path(out_dir, sprintf("election_%s_%s.qs2", what, e)))
elections <- c("camera", "senato", "europee", "regionali")
env <- new.env()
for (f in c("parties", "election_lists")) load(sprintf("data/%s.rda", f), envir = env)
parties <- as.data.table(env$parties)
lists <- as.data.table(env$election_lists)
votes <- sapply(elections, election_data, what = "votes", simplify = FALSE)
turnout <- sapply(elections, election_data, what = "turnout", simplify = FALSE)
pop <- d[, .(pop = sum(population_jan_1)), by = .(year, municipality_code)]

# Lookup tables.
codes <- function(x) unique(unlist(strsplit(x[!is.na(x)], ";")))
ok(!anyDuplicated(parties$party) && !any(unlist(lapply(c(parties, lists[, !"election"]), function(x) x %in% ""))), "party tables have NA and no empty strings")
ok(all(codes(c(parties$predecessors, parties$split_from)) %in% parties$party), "predecessors are in the table of parties")
ok(!any(unlist(lapply(c(parties, lists[, !"election"]), grepl, pattern = "[\u0080-\u009f]"))), "names of parties and lists have no control characters")
ok(!anyDuplicated(lists, by = c("election", "year", "area", "list")) &&
     !anyDuplicated(unique(lists[, !"area"]), by = c("election", "year", "party", "list")), "election_lists can be joined by party and list")
ok(lists[, all(is.na(components) | type %in% c("led", "joint"))], "only lists of several parties have components")

for (e in elections) {
  v <- votes[[e]]
  t <- turnout[[e]]
  ok(!anyDuplicated(v, by = c("year", "municipality_code", "list")) && !anyDuplicated(t, by = c("year", "municipality_code")) &&
       (e == "regionali" || all(t[, .N, by = year]$N == n_mun)), paste(e, "elections have every municipality once"))
  ok(all(v$party %in% c(parties$party, NA)) && v[, all(is.na(party) == is.na(votes))], paste(e, "elections have a party for every list"))
  s <- v[, .(votes = sum(votes)), by = .(year, municipality_code)][t, on = .(year, municipality_code)]
  ok(s[, identical(votes, list_votes)], paste("votes and turnout agree in the", e, "elections"))
  ok(t[is.na(list_votes), all(before_split | incomplete)], paste("missing results of the", e, "elections are marked"))
  # A total of zero would give shares of NaN.
  ok(s[!is.na(votes), all(votes > 0)] && t[!is.na(electors), all(electors > 0)], paste("no shares or turnout over zero in the", e, "elections"))
  ok(t[, !any(list_votes > valid_votes | list_votes > voters | valid_votes + fcoalesce(blank_ballots, 0L) > voters |
                voters_male > voters | electors_male > electors | voters < 0.05 * electors, na.rm = TRUE)],
     paste("counts do not contradict each other in the", e, "elections"))
  ok(t[, identical(incomplete, !before_split & (is.na(electors) | is.na(voters) | is.na(blank_ballots) | is.na(valid_votes) | is.na(list_votes)))],
     paste("incomplete marks the missing counts of the", e, "elections"))
  p <- pop[t, on = .(year, municipality_code), nomatch = NULL]
  # Electors of regional elections include citizens living abroad, many in Molise and Basilicata.
  ok(p[!is.na(electors), sum(electors) / sum(pop), by = year][, all(between(V1, 0.7, if (e == "regionali") 1.1 else 0.9))], paste("electors are plausible in the", e, "elections"))
}
all_turnout <- rbindlist(turnout, idcol = "election")
# Before a split, the new municipality and all those it comes from are marked.
x <- all_turnout[before_split & is.na(list_votes), .(election, year, new_code = municipality_code)]
x <- new_mun[, .(new_code = as.integer(new_code), municipality_code = as.integer(parent_code))][x, on = "new_code", nomatch = NULL, allow.cartesian = TRUE]
ok(nrow(x) > 0 && all_turnout[x, on = .(election, year, municipality_code), all(before_split)], "before_split marks all the municipalities of origin")

# More voters than electors: Capranica Prenestina, Coriano, Montescano, Morterone and
# Sauze di Cesana, as published.
over <- all_turnout[voters > electors, sort(paste(election, year, municipality_code))]
ok(identical(over, sort(c("camera 2006 18097", "camera 2006 99003", "camera 2018 1258", "senato 2006 18097", "senato 2018 1258",
                          "europee 2004 18097", "europee 2009 18097", "europee 2009 97055", "europee 2014 18097", "regionali 1995 58019"))),
   "only the known municipalities have more voters than electors")

# Exchanged municipalities: two of the same province whose electors differ from the elections
# before and after, when these agree, and are each close to those of the other.
x <- all_turnout[!is.na(electors)][order(election, municipality_code, year)]
x[, `:=`(before = shift(electors), after = shift(electors, type = "lead")), by = .(election, municipality_code)]
x <- x[abs(log(before / after)) < 0.1][, near := sqrt(as.numeric(before) * after)][abs(log(electors / near)) > 0.2]
x <- x[x, on = .(election, year, province_code), allow.cartesian = TRUE][municipality_code < i.municipality_code]
x <- x[abs(log(electors / i.near)) < 0.07 & abs(log(i.electors / near)) < 0.07]
if (nrow(x)) print(x[, .(election, year, municipality_code, electors, near, i.municipality_code, i.electors, i.near)])
ok(nrow(x) == 0, "no two municipalities with exchanged electors")

# Regions with results, by year, and number of their municipalities with votes.
covered <- turnout$regionali[!is.na(list_votes), .N, keyby = .(year, region_code)][, .(n = paste(region_code, N, sep = ":", collapse = " ")), by = year]
expected <- c(
  "1995" = "1:1179 3:1501 5:559 6:1 7:234 8:330 9:273 10:92 11:225 12:377 13:305 14:136 15:550 16:257 17:131 18:404",
  "2000" = "1:1178 3:1501 5:560 6:1 7:234 8:330 9:273 10:92 11:225 12:377 13:305 14:136 15:550 16:257 17:131 18:404",
  "2001" = "14:136 19:390",
  "2005" = "1:1179 3:1502 5:560 6:1 7:234 8:330 9:273 10:92 11:225 12:378 13:305 15:549 16:257 17:131 18:404",
  "2006" = "14:136", "2008" = "4:282 13:305 19:387",
  "2010" = "1:1179 3:1502 5:560 6:1 7:234 8:330 9:273 10:92 11:225 12:378 15:550 16:257 17:131 18:403",
  "2011" = "14:136", "2012" = "19:387", "2013" = "3:1502 4:282 6:214 12:378 14:136 17:131",
  "2014" = "1:1179 8:328 13:305 18:404", "2015" = "5:560 6:1 7:234 8:2 9:273 10:92 11:225 15:550 16:257",
  "2017" = "19:390", "2018" = "3:1502 4:116 6:215 12:378", "2019" = "1:1180 10:92 13:305 17:131",
  "2020" = "5:560 7:234 8:328 9:273 15:550 16:257 18:404", "2021" = "18:404", "2023" = "3:1502 4:116 6:215 12:378",
  "2024" = "1:1180 7:234 8:330 10:92 13:305 17:131", "2025" = "5:560 9:273 15:550 16:257 18:404"
)
ok(identical(setNames(covered$n, covered$year), expected), "regional elections cover the expected regions and municipalities")

# Official national results, read on Eligendo (https://elezionistorico.interno.gov.it, "Area
# ITALIA") on 24 December 2026. They exclude Valle d'Aosta for the Chamber and the Senate,
# and Trentino-Alto Adige for the Senate except in 2018. `valid` is the total of the
# lists. In 2018 it exceeds that of the candidates by 680 votes for the Chamber and 198 for the
# Senate, given to lists without a candidate in the district. The columns d_* are the known
# differences of the release, which come from the files by municipality of the same source:
# any other difference is an error. In 2004 d_blank includes the counts set to NA (Lograto
# 105, Monticelli Brusati 151).
official <- fread("
election, year, electors, voters, blank, valid,  d_electors, d_voters, d_blank, d_valid
camera,   2006, 46997601, 39298497, 439286, 38153343,       0,      0,     0,    -897
camera,   2008, 47041814, 37874569, 485870, 36457254,       0,      0,     0,   -4949
camera,   2013, 46905154, 35270926, 395279, 34005755,       0,    615,     7,   -3232
camera,   2018, 46505350, 33923321, 389441, 32841705,       0,      0,     0,       0
camera,   2022, 46021956, 29413657, 493282, 28098196,       0,      0,  1298,   -1406
senato,   2006, 42232467, 35262679, 462355, 34162615,       0,      0,     0,   -1284
senato,   2008, 42358775, 34058406, 448507, 32774339,       0,      0,     0,   -3112
senato,   2013, 42270824, 31751350, 369301, 30617901,       0,      0,     0,    -358
senato,   2018, 42780033, 31231814, 376765, 30210561,       0,      0,     0,       0
senato,   2022, 45210950, 28850840, 497673, 27569675,       0,  25727,  1225,   -4372
europee,  2004, 48705645, 35598379, 1585624, 32410575, 141500,  -2178,  1777,   61821
europee,  2009, 49135080, 32659162, 984156, 30540434,       0,      0,     0,   23649
europee,  2014, 49256169, 28908004, 577856, 27371747,       0,      0,     0,       0
europee,  2019, 49301157, 27652929, 410715, 26662962,       0,      0,     0,       0
europee,  2024, 49552399, 24621499, 542909, 23308066,  -21699, -19290,   -47,  -17442
", strip.white = TRUE)
in_area <- function(election, year, region_code) {
  election == "europee" | (region_code != 2L & !(election == "senato" & year != 2018L & region_code == 4L))
}
release <- all_turnout[election != "regionali" & in_area(election, year, region_code),
                       .(r_electors = sum(electors, na.rm = TRUE), r_voters = sum(voters, na.rm = TRUE),
                         r_blank = sum(blank_ballots, na.rm = TRUE), r_valid = sum(valid_votes, na.rm = TRUE),
                         rate = 100 * sum(voters[!is.na(electors)], na.rm = TRUE) / sum(electors[!is.na(voters)], na.rm = TRUE)),
                       by = .(election, year)]
cmp <- official[release, on = .(election, year)]
print(cmp[, .(election, year, electors = r_electors - electors, voters = r_voters - voters, blank = r_blank - blank, valid = r_valid - valid,
              turnout = round(rate, 2), official = round(100 * voters / electors, 2))])
ok(nrow(cmp) == 15L && !anyNA(cmp), "every general and European election has an official result")
ok(cmp[, all(r_electors - electors == d_electors & r_voters - voters == d_voters)], "electors and voters match the official results")
ok(cmp[, all(r_blank - blank == d_blank & r_valid - valid == d_valid)], "blank ballots and valid votes match the official results")
# In 2004 the electors of the files are 0.29% more than the official ones.
ok(cmp[, all(abs(rate - 100 * voters / electors) < fifelse(election == "europee" & year == 2004, 0.25, 0.1))], "turnout matches the official results")

# Votes of the largest lists in the same pages.
official <- fread("
election; year; list; votes
camera; 2006; L'ULIVO; 11930983
camera; 2006; RIFONDAZIONE COMUNISTA; 2229464
camera; 2008; IL POPOLO DELLA LIBERTA'; 13629464
camera; 2008; PARTITO DEMOCRATICO; 12095306
camera; 2008; LEGA NORD; 3024543
camera; 2013; MOVIMENTO 5 STELLE BEPPEGRILLO.IT; 8691406
camera; 2013; PARTITO DEMOCRATICO; 8646034
camera; 2013; IL POPOLO DELLA LIBERTA'; 7332134
camera; 2018; MOVIMENTO 5 STELLE; 10732066
camera; 2018; PARTITO DEMOCRATICO; 6161896
camera; 2018; LEGA; 5698687
camera; 2018; FORZA ITALIA; 4596956
camera; 2018; FRATELLI D'ITALIA CON GIORGIA MELONI; 1429550
camera; 2018; LIBERI E UGUALI; 1114799
camera; 2018; +EUROPA; 841468
camera; 2018; NOI CON L'ITALIA - UDC; 427152
camera; 2018; ITALIA EUROPA INSIEME; 190601
camera; 2018; CIVICA POPOLARE LORENZIN; 178107
camera; 2018; SVP - PATT; 134651
camera; 2018; ITALIA AGLI ITALIANI; 126543
camera; 2022; FRATELLI D'ITALIA CON GIORGIA MELONI; 7301303
camera; 2022; PARTITO DEMOCRATICO - ITALIA DEMOCRATICA E PROGRESSISTA; 5348676
camera; 2022; MOVIMENTO 5 STELLE; 4335494
camera; 2022; LEGA PER SALVINI PREMIER; 2470318
camera; 2022; FORZA ITALIA; 2279266
camera; 2022; AZIONE - ITALIA VIVA - CALENDA; 2186505
camera; 2022; ALLEANZA VERDI E SINISTRA; 1021808
camera; 2022; +EUROPA; 796057
camera; 2022; NOI MODERATI/LUPI - TOTI - BRUGNARO - UDC; 254127
camera; 2022; IMPEGNO CIVICO LUIGI DI MAIO - CENTRO DEMOCRATICO; 173555
senato; 2006; DEMOCRATICI SINISTRA; 5977347
senato; 2006; DL.LA MARGHERITA; 3664903
senato; 2008; IL POPOLO DELLA LIBERTA'; 12511258
senato; 2008; PARTITO DEMOCRATICO; 11042452
senato; 2013; PARTITO DEMOCRATICO; 8400851
senato; 2013; SINISTRA ECOLOGIA LIBERTA'; 911486
senato; 2018; MOVIMENTO 5 STELLE; 9733928
senato; 2018; PARTITO DEMOCRATICO; 5783360
senato; 2018; LEGA; 5321537
senato; 2018; FORZA ITALIA; 4358004
senato; 2018; FRATELLI D'ITALIA CON GIORGIA MELONI; 1286606
senato; 2018; LIBERI E UGUALI; 991159
senato; 2018; +EUROPA; 714821
senato; 2018; NOI CON L'ITALIA - UDC; 361402
senato; 2018; ITALIA EUROPA INSIEME; 163454
senato; 2018; CIVICA POPOLARE LORENZIN; 157282
senato; 2018; SVP - PATT; 128282
senato; 2022; FRATELLI D'ITALIA CON GIORGIA MELONI; 7168875
senato; 2022; PARTITO DEMOCRATICO - ITALIA DEMOCRATICA E PROGRESSISTA; 5220256
senato; 2022; MOVIMENTO 5 STELLE; 4290194
senato; 2022; LEGA PER SALVINI PREMIER; 2437406
senato; 2022; FORZA ITALIA; 2281258
senato; 2022; AZIONE - ITALIA VIVA - CALENDA; 2131023
senato; 2022; ALLEANZA VERDI E SINISTRA; 972780
senato; 2022; +EUROPA; 810441
senato; 2022; NOI MODERATI/LUPI - TOTI - BRUGNARO - UDC; 248308
senato; 2022; IMPEGNO CIVICO LUIGI DI MAIO - CENTRO DEMOCRATICO; 161773
europee; 2004; UNITI NELL'ULIVO; 10077793
europee; 2004; FORZA ITALIA; 6779207
europee; 2009; IL POPOLO DELLA LIBERTA'; 10767965
europee; 2009; PARTITO DEMOCRATICO; 7980455
europee; 2014; PARTITO DEMOCRATICO; 11172861
europee; 2014; FORZA ITALIA; 4605331
europee; 2019; LEGA SALVINI PREMIER; 9153638
europee; 2019; PARTITO DEMOCRATICO; 6050351
europee; 2024; FRATELLI D'ITALIA; 6713952
europee; 2024; PARTITO DEMOCRATICO; 5613769
", sep = ";", strip.white = TRUE, quote = "")
release <- rbindlist(votes[elections != "regionali"], idcol = "election")[in_area(election, year, region_code), .(released = sum(votes)), by = .(election, year, list)]
cmp <- release[official, on = .(election, year, list)][, diff := 100 * (released / votes - 1)]
print(cmp[year %in% c(2018, 2022), .(election, year, list, official = votes, released, difference = released - votes, percent = round(diff, 3))])
ok(!anyNA(cmp$diff) && cmp[!year %in% c(2018, 2022), all(abs(diff) < 0.4)], "votes of the largest lists match the official results")
# In 2018 and 2022 the votes for a candidate only are shared out among the lists. In 2018 the
# totals are the official ones, except for the four lists of the centre-right for the Chamber,
# with 142 votes moved between Lega and Fratelli d'Italia and 133 between Forza Italia and Noi con
# l'Italia. In 2022 the totals on Eligendo are those of the central electoral offices, whose votes
# of the lists of a coalition differ from the results by municipality before any sharing: in
# Firenze (Chamber) Alleanza Verdi e Sinistra has 14153 votes in the municipality, as in the
# file, and 15551 in the district, which is the same municipality and has only 583 to share out
# to this list.
ok(cmp[year == 2018 & released != votes, setequal(paste(election, list, released - votes),
     c("camera LEGA 142", "camera FRATELLI D'ITALIA CON GIORGIA MELONI -142", "camera FORZA ITALIA 133", "camera NOI CON L'ITALIA - UDC -133"))],
   "votes of the lists of 2018 match the official results")
ok(cmp[year == 2022, all(abs(diff) < fifelse(votes > 2e6, 0.25, 5))], "votes of the lists of 2022 match the official results")
# The same lists for the Chamber in 2022, in the figures corrected by the Giunta delle elezioni
# (https://www.camera.it/deputati/elezioni/risultati-19-relazioni-csv-excel, 25 December 2026).
# The differences have the opposite sign for most lists: the files are between the two versions.
verified <- fread("
list; votes
FRATELLI D'ITALIA CON GIORGIA MELONI; 7325018
PARTITO DEMOCRATICO - ITALIA DEMOCRATICA E PROGRESSISTA; 5370857
MOVIMENTO 5 STELLE; 4337526
LEGA PER SALVINI PREMIER; 2456909
FORZA ITALIA; 2278587
AZIONE - ITALIA VIVA - CALENDA; 2187752
ALLEANZA VERDI E SINISTRA; 1014427
+EUROPA; 791905
NOI MODERATI/LUPI - TOTI - BRUGNARO - UDC; 245986
IMPEGNO CIVICO LUIGI DI MAIO - CENTRO DEMOCRATICO; 163800
", sep = ";", strip.white = TRUE, quote = "")
cmp <- release[election == "camera" & year == 2022][verified, on = "list"][, diff := 100 * (released / votes - 1)]
print(cmp[, .(list, verified = votes, released, difference = released - votes, percent = round(diff, 3))])
ok(!anyNA(cmp$diff) && cmp[, all(abs(diff) < fifelse(votes > 5e5, 0.4, 4))], "votes of the lists of 2022 match the figures corrected by the Chamber")
ok(all(sapply(turnout[c("camera", "senato")], function(t) t[, identical(valid_votes, list_votes)])), "valid votes of the general elections are those of the lists")

# Regional results in the same site. Valid votes leave out candidates without lists in a
# province.
t <- turnout$regionali[, .(voters = sum(voters), valid = sum(valid_votes)), by = .(year, region_code)]
ok(t[year == 2023 & region_code == 3L, voters == 3339019L && valid - 3245754L == -1001L] && t[year == 2020 & region_code == 8L, valid - 2325497L == -2438L],
   "results of Lombardia 2023 and Emilia-Romagna 2020 match the official ones")
ok(votes$regionali[year %in% c(2015, 2020) & region_code == 5L & party == "ZAIA_PRESIDENTE", sum(votes), keyby = year][, identical(V1, c(427274L, 916087L))],
   "the list Zaia Presidente has one code in 2015 and 2020")
ok(votes$regionali[party == "FONTANA_PRESIDENTE", sum(votes), keyby = year][, identical(year, c(2018L, 2023L)) && identical(V1, c(76644L, 177387L))],
   "the list Fontana Presidente has one code in 2018 and 2023")

# Flag large year-on-year changes for manual review -----------------------------
tot <- d[, .(p = sum(population_jan_1)), by = .(municipality_code, year)][order(municipality_code, year)]
tot[, prev := shift(p), by = municipality_code]
large <- tot[!is.na(prev) & prev >= 500 & abs(p / prev - 1) > 0.15]
large <- merge(large, municipalities[, c("municipality_code", "municipality_name")], by = "municipality_code")
boundary <- fread(file.path(out_dir, "boundary_changes.csv"), colClasses = list(character = c("code", "code_to")))
large[, boundary_change := municipality_code %in% as.integer(c(boundary$code, new_mun$parent_code))]
fwrite(large[order(year, municipality_code)], file.path(out_dir, "large_changes.csv"))
message("info ", nrow(large), " municipality-years changed by more than 15% (see large_changes.csv)")

message("\nAll validation checks passed.")
