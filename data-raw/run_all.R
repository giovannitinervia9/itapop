# Rebuilds the `{itapop}` datasets from the raw ISTAT sources.
# Intended to run from the package root with: Rscript data-raw/run_all.R
# 05_classifications.R adds columns to data/municipality_code.rda written by
# 03_harmonize.R, and 06_balance.R builds the demographic balance.
# 04_validate.R checks the results of both, so it runs last.
for (step in c("00_download.R", "01_read_sources.R", "02_crosswalk.R", "03_harmonize.R", "05_classifications.R",
              "06_balance.R", "04_validate.R")) {
  message("\nRunning ", step)
  source(file.path("data-raw", step), echo = FALSE)
}
