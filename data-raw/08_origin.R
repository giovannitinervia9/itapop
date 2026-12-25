# 08_origin.R -----------------------------------------------------------------------
# Resident population on 1 January by municipality, sex and country of citizenship
# or birth, 2002-2026, from the ISTAT RCS files. Writes, for each year,
# data-raw/output/origin_citizenship_YYYY.qs2 and origin_birth_YYYY.qs2, and the
# table of countries data/countries.rda.
#
# The files keep only the countries present in each municipality, plus Italy, which
# is always present. Municipalities without data have one row per sex with a
# missing country and population:
#   - Baranzate, Mappano and Misiliscemi before their first year with data; their
#     residents stay in the parent municipalities (`before_split`);
#   - Castegnero and Nanto, which are missing from the 2026 ISTAT files. The
#     published totals of their province, region and Italy include them, but only
#     together. They are marked in `incomplete`.
# Lirio is missing from the 2026 files too. It is the only missing municipality of
# its province, so its residents are the published total of the province minus the
# other municipalities, by country and sex.
#
# The 2019 files count the residents of Castellar (195, now in Saluzzo) in
# Bonvicino and those of Ca' d'Andrea (387, now in Torre de' Picenardi) in Casale
# Cremasco-Vidolasco. They cannot be told apart by country, so the ISTAT figures of
# these four municipalities are kept and marked in `incomplete`.

source("data-raw/config.R")

italy <- 100L
missing_2026 <- c(24027L, 24071L)   # Castegnero, Nanto.
wrong_2019 <- c(4023L, 4203L, 19017L, 19107L)   # Bonvicino, Saluzzo, Casale Cremasco-Vidolasco, Torre de' Picenardi.
lirio <- 18082L                     # Rebuilt from the province in 2026.
crosswalk <- read_crosswalk()
target <- as.integer(sort(unique(crosswalk$target_code)))
fam <- split_families()
countries <- NULL

for (type in c("citizenship", "birth")) for (y in origin_years) {
  tmp <- file.path(tempdir(), "itapop_origin")
  unlink(tmp, recursive = TRUE)
  f <- utils::unzip(file.path(raw_dir, sprintf("origin_%s_%d.zip", type, y)), exdir = tmp)
  stopifnot(length(f) == 1)
  x <- fread(f, sep = ";", encoding = "UTF-8", na.strings = "", colClasses = list(character = 2), showProgress = FALSE)
  unlink(tmp, recursive = TRUE)
  stopifnot(ncol(x) == 10, identical(names(x)[c(1, 2, 8:10)], c("Anno", "Codice Istat", "Maschi", "Femmine", "Totale")),
            grepl(if (type == "birth") "nascita" else "cittadinanza", names(x)[4]), all(x$Anno == y))
  setnames(x, c("year", "code", "area", "country_code", "country_name", "country_area", "continent", "male", "female", "total"))
  stopifnot(!anyNA(x[, .(country_code, country_name, male, female)]), x[, all(male + female == total)])
  countries <- unique(rbind(countries, x[, .(country_code, country_name, continent, country_area)]))
  # Codes of six digits are municipalities; the others are provinces, regions and
  # wider areas, used only to check the sums.
  nation <- x[code == "IT" | area == "Italia", .(male = sum(male), female = sum(female))]
  if (y == 2026) {
    p <- qs_read(file.path(out_dir, "population_2026.qs2"))
    prov <- sprintf("%03d", lirio %/% 1000L)
    in_prov <- unique(x[grepl(paste0("^", prov, "[0-9]{3}$"), code), as.integer(code)])
    stopifnot(identical(setdiff(p[municipality_code %/% 1000L == lirio %/% 1000L, unique(municipality_code)], in_prov), lirio))
    parts <- rbind(x[code == prov, .(country_code, male, female)],
                   x[code %in% sprintf("%06d", in_prov), .(country_code, male = -male, female = -female)])
    parts <- parts[, .(male = sum(male), female = sum(female)), by = country_code][male != 0 | female != 0]
    # The result must have the residents of the population files.
    known <- p[municipality_code == lirio, .(n = sum(population_jan_1)), by = .(sex, citizenship)]
    stopifnot(parts[, all(male >= 0 & female >= 0)], italy %in% parts$country_code,
              sum(parts$male) == known[sex == "male", sum(n)], sum(parts$female) == known[sex == "female", sum(n)],
              type == "birth" || (parts[country_code == italy, male] == known[sex == "male" & citizenship == "italian", n] &&
                                    parts[country_code == italy, female] == known[sex == "female" & citizenship == "italian", n]))
    x <- rbind(x, parts[, .(code = sprintf("%06d", lirio), country_code, male, female, total = male + female)], fill = TRUE)
  }
  x <- x[grepl("^[0-9]{6}$", code)]
  x[crosswalk, on = "code", municipality_code := as.integer(i.target_code)]
  gap <- 0
  if (y == 2026) gap <- p[municipality_code %in% missing_2026, sum(population_jan_1)]
  stopifnot(!anyNA(x$municipality_code), nation[, male + female] == sum(x$total) + gap)
  dt <- melt(x, id.vars = c("municipality_code", "country_code"), measure.vars = c("female", "male"),
             variable.name = "sex", value.name = "population_jan_1", variable.factor = FALSE)
  dt <- dt[, .(population_jan_1 = as.integer(sum(population_jan_1))), by = .(municipality_code, country_code, sex)]
  dt <- dt[population_jan_1 > 0 | country_code == italy]
  stopifnot(dt[country_code == italy, .N] == 2 * uniqueN(dt$municipality_code))
  none <- setdiff(target, dt$municipality_code)
  known <- c(fam[first > y, unique(new)], if (y == 2026) missing_2026)
  if (!setequal(none, known)) stop(type, " ", y, " has unexpected missing municipalities: ", paste(setdiff(none, known), collapse = ", "))
  if (length(none)) {
    dt <- rbind(dt, CJ(municipality_code = none, country_code = NA_integer_, sex = c("female", "male"),
                       population_jan_1 = NA_integer_))
  }
  dt[, `:=`(year = as.integer(y), sex = factor(sex, levels = c("female", "male")),
            incomplete = municipality_code %in% c(if (y == 2019) wrong_2019, if (y == 2026) missing_2026),
            before_split = municipality_code %in% fam[first > y, municipality_code])]
  add_areas(dt, c("country_code", "sex", "population_jan_1", "incomplete", "before_split"))
  setkey(dt, municipality_code, country_code, sex)
  out <- file.path(out_dir, sprintf("origin_%s_%d.qs2", type, y))
  qs_save(dt, out, compress_level = qs2_level, nthreads = qs2_threads)
  message(sprintf("%s  %d rows  %.2f MB", out, nrow(dt), file.size(out) / 2^20))
}

stopifnot(!anyDuplicated(countries$country_code), !anyDuplicated(tolower(countries$country_name)))
setorder(countries, country_code)
countries[, (c("country_name", "continent", "country_area")) := lapply(.SD, enc2utf8), .SDcols = c("country_name", "continent", "country_area")]
countries <- as.data.frame(countries)
save(countries, file = "data/countries.rda", compress = "xz")
message("data/countries.rda: ", nrow(countries), " countries")
