# 11_fragility.R ----------------------------------------------------------------------
# Residents on 31 December by class of the municipal fragility index (IFC) of ISTAT.
# Writes data-raw/output/fragility_2021.qs2 and fragility_2018.qs2, one file for each
# reference year of the index, whose series are not comparable.
#
# ISTAT publishes the class (decile) of each municipality and the 12 indicators, not the
# value of the index, which is recomputed here with the published method. A municipality of 2026 formed by municipalities with different classes has one
# row per class. Misiliscemi has no class where the source has no data for it.

source("data-raw/config.R")

crosswalk <- read_crosswalk()
fam <- split_families()

# Residents on 31 December by source code, that is on 1 January of the next year.
# The parsed sources of 2019 also contain the intercensal reconstruction (RIC).
residents <- function(y) read_sources(y + 1L)[source != "RIC", .(pop = sum(pop)), by = code]

# Splits `n` residents in proportion to `w`, in whole numbers that add up to `n`.
split_whole <- function(n, w) {
  x <- n * w / sum(w)
  out <- floor(x)
  extra <- order(out - x)[seq_len(n - sum(out))]
  out[extra] <- out[extra] + 1
  out
}

# Adjusted Mazziotta-Pareto index with positive penalty (ISTAT, Nota metodologica IFC).
# `x` has one column for each indicator, `sign` its direction, `range` its maximum minus
# its minimum over municipalities (in the years of `fragility_range_years`), and `ref` its national value in the base
# year, which gets 100.
ampi <- function(x, sign, range, ref) {
  r <- 100 + 60 * sweep(sweep(x, 2, ref), 2, sign / range, "*")
  m <- rowMeans(r)
  m + rowMeans((r - m)^2) / m
}

# Classes of `v` by the deciles of the base year.
to_class <- function(v, base_rows) {
  findInterval(v, quantile(v[base_rows], 1:9 / 10, na.rm = TRUE)) + 1L
}

# National value of each indicator. ISTAT does not publish it in these tables: it is the
# mean of the municipal values, weighted by area or by the residents concerned. The two
# indicators published in 20 classes have no such mean: the class of Italy is the one
# that best reproduces the published classes of the base year.
area <- local({
  load("data/municipalities.rda")
  as.data.table(municipalities)[, .(code = sprintf("%06d", municipality_code), area = area_km2)]
})
national_values <- function(ind, code, class, sign, range, base) {
  rows <- code
  w <- read_sources(as.integer(base) + 1L)[source != "RIC", .(all = sum(pop), age_20_64 = sum(pop[age %in% 20:64]),
                                                               age_25_64 = sum(pop[age %in% 25:64])), by = code]
  w[area, on = "code", area := i.area]
  w <- w[match(rows, w$code)]
  weight <- c(LANDSLIDE_HAZARD_ZONES = "area", LAND_CONSUMPTION = "area", PROTECTED_NAT_AREAS = "area",
              POP_DEPEN_INDEX_ADJ = "age_20_64", EMPL_RATE_20_64 = "age_20_64",
              POP_25_64_UNDER_DIP_LOW_SEC_EDU = "age_25_64")
  ref <- sapply(colnames(ind), function(k) {
    wk <- w[[if (k %in% names(weight)) weight[[k]] else "all"]]
    use <- !is.na(wk) & !is.na(ind[, k])
    weighted.mean(ind[use, k], wk[use])
  })
  v20 <- c("DENS_LU_IND_SERV_VENTILE", "PERSEMP_LU_LOW_PRO_INDSERV_VENTILE")
  grid <- CJ(a = 1:20, b = 1:20)
  grid[, agree := mapply(function(a, b) {
    ref[v20] <- c(a, b)
    mean(to_class(ampi(ind, sign, range, ref), TRUE) == class, na.rm = TRUE)
  }, a, b)]
  ref[v20] <- unlist(grid[which.max(agree), .(a, b)])
  ref
}

for (base in names(fragility_years)) {
  raw <- rbindlist(lapply(list.files(raw_dir, sprintf("^fragility_%s.*[.]csv$", base), full.names = TRUE), fread,
                          select = c("REF_AREA", "TIME_PERIOD", "DATA_TYPE", "OBS_VALUE"), colClasses = list(character = "REF_AREA")))
  setnames(raw, c("code", "year", "type", "value"))
  raw[startsWith(type, "COMP_FRAG_INDEX_DECILE"), type := "class"]
  x <- dcast(raw, code + year ~ type, value.var = "value")
  x[, class := as.integer(class)]
  inds <- intersect(names(fragility_indicators), names(x))
  stopifnot(length(inds) == 12)
  ind <- as.matrix(x[, inds, with = FALSE])
  sign <- fragility_indicators[inds]
  range_rows <- x$year %in% fragility_range_years[[base]]
  range <- apply(ind[range_rows, ], 2, max, na.rm = TRUE) - apply(ind[range_rows, ], 2, min, na.rm = TRUE)
  b <- x$year == as.integer(base)
  ref <- national_values(ind[b, ], x$code[b], x$class[b], sign, range, base)
  x[, index := ampi(ind, sign, range, ref)]
  x[, own := to_class(index, b)]
  message(base, ": national values ", toString(paste(inds, round(ref, 2))))
  message(base, ": missing index: ", toString(x[is.na(index), paste(code, year)]))
  agree <- x[, .(same = mean(own == class, na.rm = TRUE), max_diff = max(abs(own - class), na.rm = TRUE)), by = year]
  message(base, ": agreement with the published classes ", toString(agree[, sprintf("%d %.1f%%", year, 100 * same)]))
  stopifnot(agree$same > 0.98, agree$max_diff <= 1, x[, is.na(class) == is.na(index)])
  x <- x[, .(code, year, class, index)]
  stopifnot(setequal(x$year, fragility_years[[base]]), all(x$class %in% c(1:10, NA)), !anyDuplicated(x, by = c("code", "year")))
  x[crosswalk, on = "code", target := i.target_code]
  stopifnot(!anyNA(x$target))
  dt <- rbindlist(lapply(fragility_years[[base]], function(y) {
    index <- x[year == y]
    pop <- residents(y)
    pop[crosswalk, on = "code", target := i.target_code]
    # The index may be published for municipalities that merged later, or not yet for
    # those that existed only before: such codes are matched through the 2026 one.
    out <- pop[index, on = "code", .(target = i.target, class = i.class, index = i.index, pop = x.pop, code = i.code)]
    rest <- pop[!code %in% index$code]
    for (i in seq_len(nrow(rest))) {
      units <- which(out$target == rest$target[i])
      if (!length(units)) {
        stopifnot(rest$target[i] == "081025")
        out <- rbind(out, data.table(target = rest$target[i], class = NA, index = NA, pop = rest$pop[i], code = rest$code[i]))
      } else if (length(units) == 1) {
        out[units, pop := fcoalesce(pop, 0) + rest$pop[i]]
      } else {
        # The merger took place on the next 1 January: residents are shared out by the
        # population that the merged municipalities had one year before.
        w <- residents(y - 1L)[out[units], on = "code", x.pop]
        stopifnot(!anyNA(w), all(is.na(out$pop[units])))
        message(sprintf("%s, %d: residents of %s shared out among %s, classes %s", base, y, rest$code[i],
                        toString(out$code[units]), toString(out$class[units])))
        out[units, pop := split_whole(rest$pop[i], w)]
      }
    }
    stopifnot(!anyNA(out$pop), sum(out$pop) == sum(pop$pop))
    out[, .(year = y, population_dec_31 = as.integer(sum(pop)), fragility_index = round(sum(index * pop) / sum(pop), 3)), by = .(municipality_code = as.integer(target), fragility_class = as.integer(class))]
  }))
  dt <- merge(dt, CJ(year = as.integer(fragility_years[[base]]), municipality_code = as.integer(sort(unique(crosswalk$target_code)))),
              by = c("year", "municipality_code"), all = TRUE)
  dt[, before_split := FALSE]
  for (i in seq_len(nrow(fam))) {
    dt[municipality_code == fam$municipality_code[i] & year + 1L < fam$first[i], before_split := TRUE]
  }
  stopifnot(dt[is.na(population_dec_31), all(before_split & municipality_code %in% fam$new)])
  message(sprintf("%s: %d municipality-years with more than one class", base, dt[, .N, by = .(year, municipality_code)][N > 1, .N]))
  add_areas(dt, c("fragility_class", "population_dec_31", "fragility_index", "before_split"))
  setkey(dt, year, municipality_code, fragility_class)
  out <- file.path(out_dir, sprintf("fragility_%s.qs2", base))
  qs_save(dt, out, compress_level = qs2_level, nthreads = qs2_threads)
  message(sprintf("%s: %d rows, %.2f MB", out, nrow(dt), file.size(out) / 2^20))
}
