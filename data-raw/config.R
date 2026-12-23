# Shared settings for the data-raw pipeline. Every script is meant to run from the package root.

suppressPackageStartupMessages({
  library(data.table)
  library(qs2)
})

raw_dir <- "data-raw/raw"            # Downloaded ISTAT files, not tracked in version control.
int_dir <- "data-raw/intermediate"   # Parsed source tables, not tracked in version control.
out_dir <- "data-raw/output"         # Output files for the GitHub release, not tracked in version control.

ric_years <- 2002:2018      # Years taken from the intercensal reconstruction.
census_years <- 2019:2026   # Years taken from POSAS and STRASA, based on the permanent census.
all_years <- c(ric_years, census_years)

# Demographic balance: flows during each calendar year, so the last year is one
# less than the last 1 January population.
balance_census_years <- 2019:2025
balance_years <- c(ric_years, balance_census_years)

marital_years <- census_years                # Marital status, in the POSAS files.
household_years <- balance_census_years      # Households, in the P2 files, on 31 December.
origin_years <- all_years                    # Country of citizenship or birth.
education_years <- 2018:2025                 # Permanent census, on 31 December.
employment_years <- c(2018:2019, 2021:2025)  # Permanent census; 2020 has only the total.
# Indicators of the municipal fragility index. A higher value means less fragility for
# those marked with -1. The indicator on migration differs between the two series.
fragility_indicators <- c(
  LANDSLIDE_HAZARD_ZONES = 1, LAND_CONSUMPTION = 1, INDEX_ACCES_ESSENT_SERVICES = 1, HIGH_EMISS_MOTOR_RATE = 1,
  UNDIF_COLL_URBAN_WASTE = 1, PROTECTED_NAT_AREAS = -1, POP_DEPEN_INDEX_ADJ = 1, POP_25_64_UNDER_DIP_LOW_SEC_EDU = 1,
  EMPL_RATE_20_64 = -1, POP_GROWTH_RATE = -1, INC_NET_MIGRATION = -1, DENS_LU_IND_SERV_VENTILE = -1,
  PERSEMP_LU_LOW_PRO_INDSERV_VENTILE = 1
)

# Municipal fragility index, with the two reference years of its series.
fragility_years <- list("2021" = 2021:2023, "2018" = c(2018:2019, 2021:2022))
# Years that set the range of the indicators. The ISTAT note says all the years, but the
# published classes are reproduced for 99% of the municipalities only with these years,
# against 88-97% with all of them.
fragility_range_years <- list("2021" = 2021, "2018" = 2018:2019)
income_years <- 2002:2024                    # Tax years of the income tax returns.

# Target territorial configuration to which all years are harmonized.
# It matches the municipalities present in the last POSAS file.
target_year <- max(census_years)

qs2_level <- 22L  # Highest zstd compression level supported by qs2.
qs2_threads <- max(1L, parallel::detectCores() - 1L)

# Parsed sources are split into one file per year so each file stays small.
source_file <- function(y) file.path(int_dir, sprintf("sources_%d.qs2", y))
read_sources <- function(years = all_years) {
  rbindlist(lapply(years, function(y) qs_read(source_file(y), nthreads = qs2_threads)))
}

# Crosswalk from the codes published in the sources to the target municipalities.
read_crosswalk <- function() {
  fread("data-raw/crosswalk.csv", colClasses = list(character = c("code", "target_code")))
}

# Municipalities split off from others and their parents, with the first year
# whose 1 January has data for the new municipality.
split_families <- function() {
  new_mun <- fread(file.path(out_dir, "new_municipalities.csv"), colClasses = list(character = c("parent_code", "new_code")))
  pop <- rbindlist(lapply(all_years, function(y) {
    unique(qs_read(file.path(out_dir, sprintf("population_%d.qs2", y)))[, .(municipality_code, year, estimated)])
  }))
  new_mun <- new_mun[, .(new = as.integer(new_code), parent = as.integer(parent_code))]
  first <- pop[municipality_code %in% new_mun$new & !estimated, .(first = min(year)), by = .(new = municipality_code)]
  fam <- unique(rbind(new_mun[, .(new, municipality_code = new)], new_mun[, .(new, municipality_code = parent)]))
  fam[first, on = "new"]
}

# Adds the region and province codes and puts the columns in the release order.
add_areas <- function(dt, cols) {
  env <- new.env()
  load("data/municipalities.rda", envir = env)
  mun <- as.data.table(env$municipalities)
  dt[mun, on = "municipality_code", `:=`(region_code = i.region_code, province_code = i.province_code)]
  stopifnot(!anyNA(dt$province_code))
  setcolorder(dt, c("year", "region_code", "province_code", "municipality_code", cols))
  dt[]
}

dir.create(int_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# On 1 January 2026 ISTAT SITUAS gives the 377 Sardinian municipalities the
# codes of the new Sardinian provinces (112 to 119), while Elenco-comuni-italiani.csv
# and POSAS 2026 keep the previous codes (provinces 90, 91, 92, 95 and 111).
# Returns one row per 2026 municipality with the SITUAS code (PRO_COM,
# PRO_COM_T) and the code used by `{itapop}` (municipality_code), matched
# through the cadastral code, which is unique and the same in both lists.
# Requires jsonlite.
situas_code_map <- function() {
  el <- fread(file.path(raw_dir, "elenco_comuni.csv"), encoding = "Latin-1", colClasses = "character",
              na.strings = "")
  el <- el[, .(municipality_code = as.integer(`Codice Comune formato alfanumerico`),
               cadastral = `Codice Catastale del comune`)]
  s61 <- as.data.table(jsonlite::fromJSON(file.path(raw_dir, "situas_61_2026.json"))$resultset)
  map <- merge(s61[, .(PRO_COM = as.integer(PRO_COM), PRO_COM_T, cadastral = COD_CATASTO)], el, by = "cadastral")
  stopifnot(nrow(map) == nrow(el), nrow(map) == nrow(s61), !anyDuplicated(map$PRO_COM),
            !anyDuplicated(map$municipality_code))
  map[, cadastral := NULL][]
}
