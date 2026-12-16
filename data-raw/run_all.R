# Rebuilds the `{itapop}` datasets from the raw ISTAT sources.
# Intended to run from the package root with: Rscript data-raw/run_all.R
for (step in c("00_download.R", "01_read_sources.R", "02_crosswalk.R", "03_harmonize.R", "04_validate.R")) {
  message("\nRunning ", step)
  source(file.path("data-raw", step), echo = FALSE)
}
