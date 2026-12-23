# 11_fragility.R ----------------------------------------------------------------------
# Residents on 31 December by class of the municipal fragility index (IFC) of ISTAT.
# Writes data-raw/output/fragility_2021.qs2 and fragility_2018.qs2, one file for each
# reference year of the index, whose series are not comparable.
#
# ISTAT publishes only the class (decile) of each municipality, not the value of the
# index, so the index cannot be averaged. Residents by class are counts and can be
# summed. A municipality of 2026 formed by municipalities with different classes has one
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

for (base in names(fragility_years)) {
  x <- fread(file.path(raw_dir, sprintf("fragility_%s.csv", base)), select = c("REF_AREA", "TIME_PERIOD", "OBS_VALUE"),
             colClasses = list(character = "REF_AREA"), col.names = c("code", "year", "class"))
  stopifnot(setequal(x$year, fragility_years[[base]]), all(x$class %in% c(1:10, NA)), !anyDuplicated(x, by = c("code", "year")))
  x[crosswalk, on = "code", target := i.target_code]
  stopifnot(!anyNA(x$target))
  dt <- rbindlist(lapply(fragility_years[[base]], function(y) {
    index <- x[year == y]
    pop <- residents(y)
    pop[crosswalk, on = "code", target := i.target_code]
    # The index may be published for municipalities that merged later, or not yet for
    # those that existed only before: such codes are matched through the 2026 one.
    out <- pop[index, on = "code", .(target = i.target, class = i.class, pop = x.pop, code = i.code)]
    rest <- pop[!code %in% index$code]
    for (i in seq_len(nrow(rest))) {
      units <- which(out$target == rest$target[i])
      if (!length(units)) {
        stopifnot(rest$target[i] == "081025")
        out <- rbind(out, data.table(target = rest$target[i], class = NA, pop = rest$pop[i], code = rest$code[i]))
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
    out[, .(year = y, population_dec_31 = as.integer(sum(pop))), by = .(municipality_code = as.integer(target), fragility_class = as.integer(class))]
  }))
  dt <- merge(dt, CJ(year = as.integer(fragility_years[[base]]), municipality_code = as.integer(sort(unique(crosswalk$target_code)))),
              by = c("year", "municipality_code"), all = TRUE)
  dt[, before_split := FALSE]
  for (i in seq_len(nrow(fam))) {
    dt[municipality_code == fam$municipality_code[i] & year + 1L < fam$first[i], before_split := TRUE]
  }
  stopifnot(dt[is.na(population_dec_31), all(before_split & municipality_code %in% fam$new)])
  message(sprintf("%s: %d municipality-years with more than one class", base, dt[, .N, by = .(year, municipality_code)][N > 1, .N]))
  add_areas(dt, c("fragility_class", "population_dec_31", "before_split"))
  setkey(dt, year, municipality_code, fragility_class)
  out <- file.path(out_dir, sprintf("fragility_%s.qs2", base))
  qs_save(dt, out, compress_level = qs2_level, nthreads = qs2_threads)
  message(sprintf("%s: %d rows, %.2f MB", out, nrow(dt), file.size(out) / 2^20))
}
