# Rebuilds the `{itapop}` datasets from the raw ISTAT sources.
# Intended to run from the package root with: Rscript data-raw/run_all.R
# 05_classifications.R adds columns to data/municipality_code.rda written by
# 03_harmonize.R, and 04_validate.R checks them, so 05 runs before 04.
for (step in c("00_download.R", "01_read_sources.R", "02_crosswalk.R", "03_harmonize.R", "05_classifications.R",
              "04_validate.R")) {
  message("\nRunning ", step)
  source(file.path("data-raw", step), echo = FALSE)
}
