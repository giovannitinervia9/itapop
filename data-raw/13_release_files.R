# 13_release_files.R --------------------------------------------------------------
# Writes R/sysdata.rda with `release_files`: name, size and MD5 sum of every data
# file. The package uses it to find outdated or damaged files in the cache, so the
# release must contain exactly these files. It must run after every rebuild.

source("data-raw/config.R")

files <- c(sprintf("population_%d.qs2", all_years), "balance.qs2", "households.qs2", "education.qs2", "employment.qs2",
           "income_total.qs2", "income_class.qs2", "income_source.qs2", "fragility_2021.qs2", "fragility_2018.qs2",
           sprintf("marital_status_%d.qs2", marital_years),
           sprintf("origin_citizenship_%d.qs2", origin_years), sprintf("origin_birth_%d.qs2", origin_years),
           sprintf("election_%s_%s.qs2", rep(c("votes", "turnout"), 4), rep(c("camera", "senato", "europee", "regionali"), each = 2)))
paths <- file.path(out_dir, files)
stopifnot(all(file.exists(paths)))
release_files <- data.frame(file = files, bytes = file.size(paths), md5 = unname(tools::md5sum(paths)))
save(release_files, file = "R/sysdata.rda", compress = "xz")
message(sprintf("R/sysdata.rda: %d files, %.0f MB", nrow(release_files), sum(release_files$bytes) / 2^20))
