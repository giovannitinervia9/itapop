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
