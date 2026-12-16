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
