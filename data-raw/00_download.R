# 00_download.R
# Downloads the raw ISTAT files needed to build the `{itapop}` datasets into
# data-raw/raw/. Existing files are skipped unless ITAPOP_REDOWNLOAD is set to
# true. This script runs from the package root.
#
# Sources:
# Intercensal reconstruction 2002-2019 (RIC), one CSV per municipality, by
# citizenship, sex, and single year of age, in the 2019 territorial
# classification:
#   https://demo.istat.it/app/?i=RIC
# Resident population by age and sex on 1 January (POSAS), 2019-2026:
#   https://demo.istat.it/app/?i=POS
# Foreign resident population by age and sex on 1 January (STRASA), 2019-2026:
#   https://demo.istat.it/app/?i=STR
# Demographic balance 2002-2018 from the intercensal reconstruction (RBD), by
# municipality, sex and citizenship, in the 2019 territorial classification:
#   https://demo.istat.it/app/?i=RBD
# Demographic balance of the total (P2) and foreign (P3) population by
# municipality and sex, 2019-2025:
#   https://demo.istat.it/app/?i=P02
#   https://demo.istat.it/app/?i=P03
# Resident population on 1 January by municipality, sex and country of
# citizenship or birth (RCS), 2002-2026:
#   https://demo.istat.it/app/?i=RCS
# Current list of municipalities, administrative changes since 1991, and list
# of suppressed municipalities:
#   https://www.istat.it/classificazione/codici-dei-comuni-delle-province-e-delle-regioni/
# Municipal classifications from the ISTAT SITUAS system (https://situas.istat.it),
# read through its JSON API. Report 73 "Comuni - Caratteristiche del territorio"
# (altitude zone, altitude, coastal and island municipalities, degree of
# urbanisation), report 74 "Comuni - Dimensione" (area) and report 75 "Comuni -
# Aree di policy" (inner areas), plus report 61 (codes and cadastral codes),
# used to match the SITUAS codes to those of the population data. The 2026
# files describe the municipalities on 1 January 2026; the 2022 and 2023 files
# describe the municipalities that merged later and are only used to check how
# ISTAT classified the mergers.

source("data-raw/config.R")

dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

demo <- "https://demo.istat.it/data"
istat <- "https://www.istat.it/storage/codici-unita-amministrative"

files <- c(
  ric_singolaarea_comuni.zip = file.path(demo, "ricostruzione/PopolazioneEta-SingolaArea-Comuni.zip"),
  variazioni.zip             = file.path(istat, "Variazioni-amministrative-e-territoriali-dal-1991.zip"),
  elenco_comuni.csv          = file.path(istat, "Elenco-comuni-italiani.csv"),
  soppressi.zip              = file.path(istat, "Elenco-comuni-soppressi.zip")
)
situas <- "https://situas-servizi.istat.it/publish/reportspooljson?pfun=%d&pdata=%s"
files["situas_61_2026.json"] <- sprintf(situas, 61L, "01/01/2026")
files["situas_73_2026.json"] <- sprintf(situas, 73L, "01/01/2026")
files["situas_74_2026.json"] <- sprintf(situas, 74L, "01/01/2026")
files["situas_75_2026.json"] <- sprintf(situas, 75L, "01/01/2026")
files["situas_73_2022.json"] <- sprintf(situas, 73L, "01/01/2022")
files["situas_74_2022.json"] <- sprintf(situas, 74L, "01/01/2022")
files["situas_74_2023.json"] <- sprintf(situas, 74L, "01/01/2023")
files["situas_75_2023.json"] <- sprintf(situas, 75L, "01/01/2023")
for (y in census_years) {
  files[sprintf("posas_%d.zip", y)] <- sprintf("%s/posas/POSAS_%d_it_Comuni.zip", demo, y)
  files[sprintf("strasa_%d.zip", y)] <- sprintf("%s/strasa/STRASA_%d_it_Comuni.zip", demo, y)
}
for (y in origin_years) {
  files[sprintf("origin_citizenship_%d.zip", y)] <- sprintf("%s/rcs/Dati_RCS_cittadinanza_%d.zip", demo, y)
  files[sprintf("origin_birth_%d.zip", y)] <- sprintf("%s/rcs/Dati_RCS_nascita_%d.zip", demo, y)
}
files["balance_2001_2018.zip"] <- file.path(demo, "ricostruzione/RBD-Dataset.csv.zip")
for (y in balance_census_years) {
  files[sprintf("balance_total_%d.zip", y)] <- sprintf("%s/p2/P2_%d_it_Comuni.zip", demo, y)
  files[sprintf("balance_foreign_%d.zip", y)] <- sprintf("%s/p3/P3_%d_it_Comuni.zip", demo, y)
}

force <- identical(tolower(Sys.getenv("ITAPOP_REDOWNLOAD")), "true")
old_timeout <- options(timeout = max(1800, getOption("timeout")))
on.exit(options(old_timeout), add = TRUE)

for (f in names(files)) {
  dest <- file.path(raw_dir, f)
  if (file.exists(dest) && !force) {
    message("Skipping existing file: ", f)
    next
  }
  message("Downloading: ", files[[f]])
  utils::download.file(files[[f]], dest, mode = "wb", quiet = TRUE)
}

# Record file sizes, checksums, and timestamps so each release maps to its inputs.
info <- data.frame(
  file = names(files),
  url = unname(files),
  bytes = file.size(file.path(raw_dir, names(files))),
  md5 = unname(tools::md5sum(file.path(raw_dir, names(files)))),
  mtime = format(file.mtime(file.path(raw_dir, names(files))), "%Y-%m-%d %H:%M:%S")
)
utils::write.csv(info, "data-raw/sources_manifest.csv", row.names = FALSE)
message("Saved manifest to data-raw/sources_manifest.csv")
