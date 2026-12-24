# Rebuilds the `{itapop}` datasets from the raw ISTAT and MEF sources.
# Intended to run from the package root with: Rscript data-raw/run_all.R
# 04_classifications.R adds columns to data/municipalities.rda written by
# 03_harmonize.R; 05 to 11 and the scripts in elections/ build the other datasets on the same municipalities.
# The election files are not downloaded by 00_download.R: see data-raw/README.md.
# 12_validate.R checks all of them, and 13_release_files.R lists the release files.
for (step in c("00_download.R", "01_read_sources.R", "02_crosswalk.R", "03_harmonize.R", "04_classifications.R",
              "05_balance.R", "06_marital_status.R", "07_households.R", "08_origin.R",
              "09_census.R", "10_income.R", "11_fragility.R",
              "elections/01_votes.R", "elections/03_regional.R", "elections/04_package.R", "12_validate.R",
              "13_release_files.R")) {
  message("\nRunning ", step)
  source(file.path("data-raw", step), echo = FALSE)
}
