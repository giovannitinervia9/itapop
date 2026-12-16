# 05_classifications.R -----------------------------------------------------------
# Adds ISTAT municipal classifications to data/municipality_code.rda, after the
# six columns written by 03_harmonize.R. Also writes
# data-raw/output/classification_merges.csv, which compares the classes of the
# municipalities formed by mergers after the reference date of the
# classifications with those of the municipalities they came from.
#
# Source: ISTAT SITUAS (https://situas.istat.it), reports read on 1 January 2026,
# so they already describe the 7,896 municipalities of 2026:
#   73 "Comuni - Caratteristiche del territorio": ZONA_ALT, ALT, COM_LIT,
#      COM_ISO, DEGURBA_2021;
#   74 "Comuni - Dimensione": AREA_KMQ (area in force in 2026);
#   75 "Comuni - Aree di policy": AREE_INT_2020 (inner areas, 2020 mapping
#      used for the 2021-2027 SNAI cycle).
# ISTAT assigns classes to merged municipalities in SITUAS. Those values are kept
# as published. The merge table checks them against the rule "class of the
# component with the largest resident population" in the earliest SITUAS date
# that carries the same classification (1 January 2022 for report 73, 1 January
# 2023 for report 75).
#
# On 1 January 2026 SITUAS gives the 377 Sardinian municipalities the new codes
# of the provinces created by the Sardinian reform (112 to 119), while the
# population files and data/municipality_code.rda use the codes in
# Elenco-comuni-italiani.csv and POSAS 2026 (provinces 90, 91, 92, 95 and 111).
# SITUAS codes are therefore matched to municipality_code through the cadastral
# code, which is unique and the same in both lists (SITUAS report 61).
#
# The legal classification of mountain municipalities (totally, partially or
# not mountainous, Law 991/1952) is not included: SITUAS has no such field, and
# ISTAT publishes no file of it for the 2026 municipalities.
# Requires jsonlite.

source("data-raw/config.R")

load("data/municipality_code.rda")
mun <- as.data.table(municipality_code)[, 1:6]
stopifnot(identical(names(mun), c("municipality_code", "istat_code", "municipality_name",
                                  "municipality_name_full", "province_code", "region_code")))

# SITUAS code on 1 January 2026 -> code used by `{itapop}`, through the cadastral code.
el <- fread(file.path(raw_dir, "elenco_comuni.csv"), encoding = "Latin-1", colClasses = "character", na.strings = "")
el <- el[, .(municipality_code = as.integer(`Codice Comune formato alfanumerico`), cadastral = `Codice Catastale del comune`)]
s61 <- as.data.table(jsonlite::fromJSON(file.path(raw_dir, "situas_61_2026.json"))$resultset)
code_map <- merge(s61[, .(PRO_COM, cadastral = COD_CATASTO)], el, by = "cadastral")
stopifnot(nrow(code_map) == nrow(mun), nrow(s61) == nrow(mun), !anyDuplicated(code_map$PRO_COM),
          setequal(code_map$municipality_code, mun$municipality_code))
message(sprintf("SITUAS 2026 codes: %d equal to the itapop codes, %d different (all in Sardinia: %s)",
                code_map[PRO_COM == municipality_code, .N], code_map[PRO_COM != municipality_code, .N],
                all(code_map[PRO_COM != municipality_code, municipality_code] %in% mun[region_code == 20L, municipality_code])))

# Reads a SITUAS report. Files of 2026 get the `{itapop}` codes in PRO_COM;
# earlier files already use them.
read_situas <- function(report, year) {
  f <- file.path(raw_dir, sprintf("situas_%d_%d.json", report, year))
  x <- as.data.table(jsonlite::fromJSON(f)$resultset)
  stopifnot(!anyDuplicated(x$PRO_COM), identical(x$PRO_COM_T, sprintf("%06d", x$PRO_COM)))
  if (year == 2026) {
    x[code_map, on = "PRO_COM", municipality_code := i.municipality_code]
    stopifnot(!anyNA(x$municipality_code), setequal(x$municipality_code, mun$municipality_code))
    x[, PRO_COM := municipality_code][, municipality_code := NULL]
  }
  x
}

r73 <- read_situas(73, 2026)
r74 <- read_situas(74, 2026)
r75 <- read_situas(75, 2026)
stopifnot(all(r74$ANNO_AREA == "2026"))

# --- Classes and labels -----------------------------------------------------------
altitude_zones <- c("1" = "inner mountain", "2" = "coastal mountain", "3" = "inner hill",
                    "4" = "coastal hill", "5" = "plain")
degurba_classes <- c("1" = "cities", "2" = "towns and suburbs", "3" = "rural areas")
inner_classes <- c(A = "pole", B = "inter-municipal pole", C = "belt", D = "intermediate",
                   E = "peripheral", F = "ultra-peripheral")
to_flag <- function(x) {
  stopifnot(all(x %in% c("0", "1")))
  x == "1"
}
to_factor <- function(x, classes) {
  stopifnot(all(as.character(x) %in% names(classes)))
  factor(unname(classes[as.character(x)]), levels = unname(classes))
}

cls <- r73[, .(municipality_code = PRO_COM,
               altitude_zone = to_factor(ZONA_ALT, altitude_zones),
               altitude = as.integer(ALT),
               coastal = to_flag(COM_LIT),
               island = to_flag(COM_ISO),
               degurba = to_factor(DEGURBA_2021, degurba_classes))]
cls[r74, on = .(municipality_code = PRO_COM), area_km2 := as.numeric(i.AREA_KMQ)]
cls[r75, on = .(municipality_code = PRO_COM), inner_area := to_factor(i.AREE_INT_2020, inner_classes)]

new_cols <- c("altitude_zone", "altitude", "area_km2", "coastal", "island", "degurba", "inner_area")
stopifnot(!anyNA(cls[, ..new_cols]))
mun <- cls[mun, on = "municipality_code"]
setcolorder(mun, c(names(municipality_code)[1:6], new_cols))
setorder(mun, municipality_code)

municipality_code <- as.data.frame(mun)
save(municipality_code, file = "data/municipality_code.rda", compress = "xz")
message(sprintf("data/municipality_code.rda: %d municipalities, %d columns", nrow(municipality_code),
                ncol(municipality_code)))

# --- Municipalities merged after the classification date ----------------------------
crosswalk <- fread("data-raw/crosswalk.csv", colClasses = list(character = c("code", "target_code")))
crosswalk[, `:=`(code = as.integer(code), target_code = as.integer(target_code))]

compare_merges <- function(old, pop, vars, ref_date) {
  old <- pop[, .(PRO_COM, POP_RES, ANNO_POP_RES)][old, on = "PRO_COM"]
  stopifnot(!anyNA(old$POP_RES))
  comp <- crosswalk[code %in% old$PRO_COM]
  stopifnot(setequal(comp$target_code, mun$municipality_code))
  # A 2026 municipality changed when its components differ from its own code.
  changed <- comp[, .(changed = .N > 1 || code != target_code), by = target_code][changed == TRUE, target_code]
  rbindlist(lapply(changed, function(m) {
    parts <- old[PRO_COM %in% comp[target_code == m, code]][order(-POP_RES)]
    now <- r73[PRO_COM == m]
    if (!all(vars %in% names(now))) now <- r75[PRO_COM == m]
    rbindlist(lapply(vars, function(v) data.table(
      municipality_code = m,
      municipality_name = mun[municipality_code == m, municipality_name],
      source_field = v,
      reference_date = ref_date,
      components = paste0(parts$PRO_COM, " ", parts$COMUNE, collapse = "; "),
      component_population = paste(parts$POP_RES, collapse = "; "),
      component_values = paste(parts[[v]], collapse = "; "),
      largest_component = parts$PRO_COM[1],
      value_2026 = as.character(now[[v]]),
      same_as_largest = identical(as.character(parts[[v]][1]), as.character(now[[v]]))
    )))
  }))
}

merges <- rbind(
  compare_merges(read_situas(73, 2022), read_situas(74, 2022),
                 c("ZONA_ALT", "ALT", "COM_LIT", "COM_ISO", "DEGURBA_2021"), "2022-01-01"),
  compare_merges(read_situas(75, 2023), read_situas(74, 2023), "AREE_INT_2020", "2023-01-01")
)
setorder(merges, municipality_code, reference_date, source_field)
fwrite(merges, file.path(out_dir, "classification_merges.csv"))
message(sprintf("%s: %d municipalities, %d values differ from the largest component (%s)",
                file.path(out_dir, "classification_merges.csv"), uniqueN(merges$municipality_code),
                merges[same_as_largest == FALSE, .N],
                paste(unique(merges[same_as_largest == FALSE, source_field]), collapse = ", ")))
