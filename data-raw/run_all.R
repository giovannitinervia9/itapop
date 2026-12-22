# Rebuilds the `{itapop}` datasets from the raw ISTAT sources.
# Intended to run from the package root with: Rscript data-raw/run_all.R
# 04_classifications.R adds columns to data/municipalities.rda written by
# 03_harmonize.R; 05 to 08 build the other datasets on the same municipalities.
# 09_validate.R checks all of them, and 10_release_files.R lists the release files.
for (step in c("00_download.R", "01_read_sources.R", "02_crosswalk.R", "03_harmonize.R", "04_classifications.R",
              "05_balance.R", "06_marital_status.R", "07_households.R", "08_origin.R", "09_validate.R",
              "10_release_files.R")) {
  message("\nRunning ", step)
  source(file.path("data-raw", step), echo = FALSE)
}
