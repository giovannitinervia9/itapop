# 09_census.R -------------------------------------------------------------------------
# Residents by educational attainment (aged 9 and over) and by activity status (aged
# 15 and over), by municipality, sex and age group, on 31 December, from the
# permanent census tables of IstatData. Writes data-raw/output/education.qs2 and
# data-raw/output/employment.qs2, with one column per category.
#
# The categories kept here do not overlap and cover all residents, so they can be
# summed. The source leaves out empty combinations, which become zero. Before 31
# December 2021 Misiliscemi has no data: its rows are NA, its residents stay in
# Trapani, and both are marked in `before_split`.
#
# From 2021 the activity statuses other than "employed" are statistical estimates with
# decimals. They are stored with three decimals, and the total is always a whole number.

source("data-raw/config.R")

crosswalk <- read_crosswalk()
fam <- split_families()

# `codes` maps the output columns to the source codes, `ages` the labels to the
# source age groups, `total` is the source code of the sum of all categories, and
# `whole` is TRUE when all the counts are whole numbers.
build <- function(name, column, codes, total, ages, years, whole) {
  files <- list.files(raw_dir, sprintf("^%s_.*\\.csv$", name), full.names = TRUE)
  x <- rbindlist(lapply(files, function(f) {
    fread(f, select = c("REF_AREA", "GENDER", "AGE_NOCLASS", column, "TIME_PERIOD", "OBS_VALUE"),
          colClasses = list(character = c("REF_AREA", column)))
  }))
  setnames(x, c("code", "sex", "age", "category", "year", "n"))
  # Other areas are provinces, regions and the whole country.
  x <- unique(x[grepl("^[0-9]{6}$", code) & year %in% years])
  stopifnot(!anyNA(x), !anyDuplicated(x, by = c("code", "sex", "age", "category", "year")), setequal(x$year, years),
            setequal(x$category, c(codes, total)), setequal(x$age, ages), setequal(x$sex, c("F", "M")),
            !whole || x[category != total, all(abs(n - round(n)) < 1e-6)])
  # Categories add up to the published total in every municipality, sex and age group.
  gap <- x[, .(gap = sum(n[category != total]) - sum(n[category == total])), by = .(code, sex, age, year)]
  # In 2025 the published total of Longobardi has decimals in three groups.
  message(sprintf("%s: %d groups differ from the published total", name, gap[abs(gap) > 1e-6, .N]))
  stopifnot(gap[abs(gap) > 1e-6, all(code == "078067" & year == 2025 & abs(gap) < 1)])
  x[, n := if (whole) as.integer(round(n)) else round(n, 3)]
  x[crosswalk, on = "code", municipality_code := as.integer(i.target_code)]
  stopifnot(!anyNA(x$municipality_code))
  x <- x[category != total]
  x[, `:=`(category = names(codes)[match(category, codes)], age = names(ages)[match(age, ages)],
           sex = fifelse(sex == "F", "female", "male"))]
  dt <- dcast(x, year + municipality_code + sex + age ~ category, value.var = "n", fun.aggregate = sum, fill = if (whole) 0L else 0)
  dt <- dt[CJ(year = as.integer(years), municipality_code = as.integer(sort(unique(crosswalk$target_code))),
              sex = c("female", "male"), age = names(ages)), on = c("year", "municipality_code", "sex", "age")]
  # 31 December of year y is the same moment as 1 January of year y + 1.
  dt[, before_split := FALSE]
  for (i in seq_len(nrow(fam))) {
    dt[municipality_code == fam$municipality_code[i] & year + 1L < fam$first[i], before_split := TRUE]
  }
  # A group without residents is missing in the source too.
  present <- unique(x[, .(year, municipality_code)])
  dt[present, on = c("year", "municipality_code"), found := TRUE]
  for (v in names(codes)) dt[found == TRUE & is.na(get(v)), (v) := 0]
  stopifnot(dt[is.na(found), all(before_split & municipality_code %in% fam$new)])
  dt[, found := NULL]
  dt[, `:=`(sex = factor(sex, levels = c("female", "male")), age_group = factor(age, levels = names(ages), ordered = TRUE), age = NULL)]
  add_areas(dt, c("sex", "age_group", names(codes), "before_split"))
  setkey(dt, year, municipality_code, sex, age_group)
  out <- file.path(out_dir, paste0(name, ".qs2"))
  qs_save(dt, out, compress_level = qs2_level, nthreads = qs2_threads)
  message(sprintf("%s: %d rows, %.1f MB", out, nrow(dt), file.size(out) / 2^20))
}

build("education", "EDU_ATTAIN",
      codes = c(none = "NED", primary = "PSE", lower_secondary = "LSE", upper_secondary = "USE_IF",
                bachelor = "BL", master_or_phd = "ML_RDD"),
      total = "ALL", ages = c("9-24" = "Y9-24", "25-49" = "Y25-49", "50-64" = "Y50-64", "65+" = "Y_GE65"),
      years = education_years, whole = TRUE)
build("employment", "CUR_ACT_STAT",
      codes = c(employed = "1", unemployed = "12", retired = "24", student = "5", homemaker = "4", other = "7"),
      total = "99", ages = c("15-24" = "Y15-24", "25-49" = "Y25-49", "50-64" = "Y50-64", "65+" = "Y_GE65"),
      years = employment_years, whole = FALSE)
