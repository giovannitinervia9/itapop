# 06_balance.R --------------------------------------------------------------------
# Builds the demographic balance of every municipality by year, citizenship and
# sex on the 2026 boundaries, and writes data-raw/output/balance.qs2.
#
# Sources:
#   2002-2018: intercensal reconstruction (RBD), by municipality, sex and
#     citizenship (all, Italian, foreign), on the 2019 municipalities. The file
#     also has a partial 2001 (21 October to 31 December), which is dropped.
#   2019-2025: annual balance of the total population (P2) and of foreign
#     residents (P3), by municipality and sex, with the codes of each year.
#     Italian citizens are total minus foreign residents.
#
# Every row satisfies
#   population_dec_31 = population_jan_1 + births - deaths
#     + internal_in - internal_out + foreign_in - foreign_out
#     + citizenship_change + territorial_change + statistical_adjustment
# counting missing items as zero.
#
# citizenship_change is the number of foreign residents who became Italian: it is
# positive for Italian citizens, negative for foreign residents and zero in total.
# territorial_change and statistical_adjustment are published only from 2019 and
# are NA before. In 2002-2018 ISTAT spreads the correction towards the censuses
# over the migration flows, so these are not comparable with those from 2019.
#
# Municipalities split off from others (Baranzate, Mappano, Misiliscemi) have no
# flows before their first 1 January with data: they are NA in those years, and
# the flows stay in the municipalities they came from. Unlike the population in
# 03_harmonize.R, flows are not estimated. These years are marked for the new
# municipality and its parents in `before_split`.

source("data-raw/config.R")

flows <- c("births", "deaths", "internal_in", "internal_out", "foreign_in", "foreign_out")
items <- c("population_jan_1", flows, "citizenship_change", "territorial_change", "statistical_adjustment",
           "population_dec_31")

read_zip_csv <- function(zipfile, ...) {
  tmp <- file.path(tempdir(), "itapop_balance")
  unlink(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE))
  f <- utils::unzip(file.path(raw_dir, zipfile), exdir = tmp)
  stopifnot(length(f) == 1)
  fread(f, sep = ";", encoding = "UTF-8", na.strings = "", showProgress = FALSE, ...)
}

# --- Reconstruction, 2002-2018 -----------------------------------------------------
rbd <- read_zip_csv("balance_2001_2018.zip", colClasses = list(character = "Codice comune"))
rbd <- rbd[Anno %in% ric_years, .(
  year = Anno, code = `Codice comune`, area = `Codice ripartizione`,
  citizenship = c(Tutte = "all", Italiana = "italian", Straniera = "foreign")[Cittadinanza],
  sex = c(`Maschi e femmine` = "total", Maschi = "male", Femmine = "female")[Sesso],
  population_jan_1 = `Popolazione inizio periodo`, births = Nati, deaths = Morti,
  internal_in = `Iscritti dall'interno`, internal_out = `Cancellati per l'interno`,
  foreign_in = `Iscritti dall'estero`, foreign_out = `Cancellati per l'estero`,
  citizenship_change = `Acquisizioni di cittadinanza italiana`,
  territorial_change = NA_integer_, statistical_adjustment = NA_integer_,
  population_dec_31 = `Popolazione fine periodo`
)]
stopifnot(!anyNA(rbd$citizenship), !anyNA(rbd$sex), setequal(rbd$year, ric_years))
rbd[citizenship == "foreign", citizenship_change := -citizenship_change]
rbd_items <- setdiff(items, c("territorial_change", "statistical_adjustment"))
stopifnot(!anyNA(rbd[, ..rbd_items]))

# Published totals must match their parts, and municipalities must add up to Italy.
italy <- rbd[is.na(code) & area == "IT"]
rbd <- rbd[!is.na(code)][, area := NULL]
stopifnot(!anyDuplicated(rbd, by = c("year", "code", "citizenship", "sex")),
          nrow(italy) == length(ric_years) * 9L)
sum_items <- function(dt, by) dt[, lapply(.SD, sum), by = by, .SDcols = rbd_items]
same <- function(a, b, by) {
  setkeyv(a, by); setkeyv(b, by)
  isTRUE(all.equal(a[, c(by, rbd_items), with = FALSE], b[, c(by, rbd_items), with = FALSE], check.attributes = FALSE))
}
stopifnot(
  same(sum_items(rbd[citizenship != "all"], c("year", "code", "sex")), copy(rbd[citizenship == "all"]), c("year", "code", "sex")),
  same(sum_items(rbd[sex != "total"], c("year", "code", "citizenship")), copy(rbd[sex == "total"]), c("year", "code", "citizenship")),
  same(sum_items(rbd, c("year", "citizenship", "sex")), copy(italy), c("year", "citizenship", "sex"))
)
rbd <- rbd[citizenship != "all" & sex != "total"]

# --- Annual balance, 2019-2025 -----------------------------------------------------
labels <- c(population_jan_1 = "Popolazione censita al 1° gennaio", births = "Nati vivi", deaths = "Morti",
            internal_in = "Immigrati da altro Comune", internal_out = "Emigrati per altro Comune",
            foreign_in = "Immigrati dall'estero", foreign_out = "Emigrati per l'estero",
            citizenship_change = "Acquisizioni della cittadinanza italiana",
            territorial_change = "Unità in più/meno dovute a variazioni territoriali",
            statistical_adjustment = "Aggiustamento statistico",
            population_dec_31 = "Popolazione censita al 31 dicembre")

read_annual <- function(kind, y) {
  x <- read_zip_csv(sprintf("balance_%s_%d.zip", kind, y), skip = 1, colClasses = list(character = "Codice comune"))
  title_cols <- tolower(enc2utf8(names(x)))
  stopifnot(all(grepl("^[0-9]{6}$", x$`Codice comune`)), !anyDuplicated(x$`Codice comune`))
  get_sex <- function(suffix) {
    out <- lapply(items, function(i) {
      hit <- which(title_cols == tolower(paste(labels[[i]], "-", suffix)))
      # Only the file of foreign residents has acquisitions of citizenship.
      if (i == "citizenship_change" && kind == "total") {
        stopifnot(length(hit) == 0)
        return(rep(0L, nrow(x)))
      }
      if (length(hit) != 1) stop("Column not found in ", kind, " ", y, ": ", labels[[i]], " - ", suffix)
      as.integer(x[[hit]])
    })
    setNames(as.data.table(out), items)
  }
  male <- get_sex("Maschi"); female <- get_sex("Femmine"); total <- get_sex("Totale")
  stopifnot(!anyNA(male), !anyNA(female), all(male + female == total))
  out <- rbind(cbind(code = x$`Codice comune`, sex = "male", male), cbind(code = x$`Codice comune`, sex = "female", female))
  if (kind == "foreign") out[, citizenship_change := -citizenship_change]
  out[]
}

annual <- rbindlist(lapply(balance_census_years, function(y) {
  tot <- read_annual("total", y)
  fgn <- read_annual("foreign", y)
  stopifnot(setequal(tot$code, fgn$code))
  ita <- copy(fgn)[tot, on = c("code", "sex")]
  for (i in items) set(ita, j = i, value = ita[[paste0("i.", i)]] - ita[[i]])
  ita <- ita[, c("code", "sex", items), with = FALSE]
  # Counts cannot be negative; the other items can.
  counts <- c("population_jan_1", flows, "population_dec_31")
  if (any(ita[, ..counts] < 0)) stop("Year ", y, " has foreign counts above total counts")
  rbind(ita[, citizenship := "italian"], fgn[, citizenship := "foreign"])[, year := y]
}))

# --- 2026 boundaries --------------------------------------------------------------
bal <- rbind(rbd, annual, use.names = TRUE)
rm(rbd, annual)
crosswalk <- fread("data-raw/crosswalk.csv", colClasses = list(character = c("code", "target_code")))
bal[crosswalk, on = "code", target_code := i.target_code]
stopifnot(!anyNA(bal$target_code))
bal <- bal[, lapply(.SD, sum), by = .(year, code = target_code, citizenship, sex), .SDcols = items]

grid <- CJ(year = balance_years, code = sort(unique(crosswalk$target_code)), citizenship = c("italian", "foreign"),
           sex = c("female", "male"))
bal <- bal[grid, on = c("year", "code", "citizenship", "sex")]
bal[, before_split := FALSE]

new_mun <- fread(file.path(out_dir, "new_municipalities.csv"), colClasses = list(character = c("parent_code", "new_code")))
tot <- bal[, .(p = sum(population_jan_1, na.rm = TRUE)), by = .(year, code)]
for (nc in unique(new_mun$new_code)) {
  first <- tot[code == nc & p > 0, min(year)]
  fam <- c(nc, new_mun[new_code == nc, parent_code])
  bal[code %in% fam & year < first, before_split := TRUE]
  # Zeros published before the first 1 January are not real flows. In the year of
  # the split ISTAT may already publish the population moved to the new
  # municipality (Misiliscemi in 2021), which is kept.
  stopifnot(bal[code == nc & year < first, all(unlist(.SD) == 0, na.rm = TRUE), .SDcols = c(flows, "citizenship_change")])
  bal[code == nc & year < first, (c(flows, "citizenship_change")) := NA_integer_]
  empty <- bal[, code == nc & year < first & (is.na(population_dec_31) | population_dec_31 == 0)]
  empty_years <- bal[empty, .N, by = year][N == 4, year]
  bal[code == nc & year %in% empty_years, (items) := NA_integer_]
  message(sprintf("%s: no flows before %d", nc, first))
}

# --- Write -----------------------------------------------------------------------
load("data/municipality_code.rda")
mun <- as.data.table(municipality_code)
bal[, municipality_code := as.integer(code)]
bal[mun, on = "municipality_code",
    `:=`(region_code = i.region_code, province_code = i.province_code)]
bal <- bal[, c("year", "region_code", "province_code", "municipality_code", "citizenship", "sex", items, "before_split"),
           with = FALSE]
bal[, `:=`(year = as.integer(year), citizenship = factor(citizenship, levels = c("italian", "foreign")),
           sex = factor(sex, levels = c("female", "male")))]
setkey(bal, year, municipality_code, citizenship, sex)
f <- file.path(out_dir, "balance.qs2")
qs_save(bal, f, compress_level = qs2_level, nthreads = qs2_threads)
message(sprintf("%s: %d rows, %.1f MB", f, nrow(bal), file.size(f) / 2^20))
