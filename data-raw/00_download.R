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
# Permanent census tables by municipality (IstatData, https://esploradati.istat.it),
# read through the SDMX web service: residents aged 9 and over by educational
# attainment, sex and age group (DF_DCSS_ISTR_LAV_PEN_2_TV_1), and residents aged
# 15 and over by activity status, sex and age group (DF_DCSS_ISTR_LAV_PEN_2_TV_3).
# Municipal fragility index (IFC) of IstatData, series with Italy 2021 = 100
# (DF_COMP_FRA_IND_MUNICIPAL_01) and Italy 2018 = 100 (DF_COMP_FRA_IND_MUNICIPAL_B2018_01).
# Income tax returns by municipality of the Ministry of Economy and Finance (MEF),
# Department of Finance, one file per tax year:
#   https://www1.finanze.gov.it/finanze/analisi_stat/public/index.php?opendata=yes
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

mef <- "https://www1.finanze.gov.it/finanze/analisi_stat/public/v_4_0_0/contenuti"
for (y in income_years) {
  files[sprintf("income_%d.zip", y)] <- sprintf("%s/Redditi_e_principali_variabili_IRPEF_su_base_comunale_CSV_%d.zip", mef, y)
}

# The web service fails on large requests, so every category has its own files. A
# request for one year also returns the following one, so one request covers two.
census_url <- function(table, ages, education, status, year) {
  sprintf(paste0("https://esploradati.istat.it/SDMXWS/rest/data/IT1,DF_DCSS_ISTR_LAV_PEN_2_%s,1.0/",
                 "A..RESPOP_AV.F+M.%s.TOTAL.%s.%s.ALL.ALL?startPeriod=%d&endPeriod=%d"),
          table, ages, education, status, year, year)
}
census_files <- character()
for (y in c(2018, 2020, 2022, 2024)) for (k in c("ALL", "NED", "PSE", "LSE", "USE_IF", "BL", "ML_RDD")) {
  census_files[sprintf("education_%s_%d.csv", k, y)] <-
    census_url("TV_1", "Y9-24+Y25-49+Y50-64+Y_GE65", k, "99", y)
}
for (y in c(2018, 2021, 2023, 2025)) for (k in c("99", "1", "12", "24", "5", "4", "7")) {
  census_files[sprintf("employment_%s_%d.csv", k, y)] <-
    census_url("TV_3", "Y15-24+Y25-49+Y50-64+Y_GE65", "ALL", k, y)
}

# The first table fails when requested at once, so each indicator has its own file.
for (k in setdiff(names(fragility_indicators), "POP_GROWTH_RATE")) {
  census_files[sprintf("fragility_2021_%s.csv", tolower(k))] <-
    paste0("https://esploradati.istat.it/SDMXWS/rest/data/IT1,DF_COMP_FRA_IND_MUNICIPAL_01,1.0/A..", k)
}
census_files["fragility_2021.csv"] <-
  "https://esploradati.istat.it/SDMXWS/rest/data/IT1,DF_COMP_FRA_IND_MUNICIPAL_01,1.0/A..COMP_FRAG_INDEX_DECILE_B2021"
census_files["fragility_2018.csv"] <-
  "https://esploradati.istat.it/SDMXWS/rest/data/IT1,DF_COMP_FRA_IND_MUNICIPAL_B2018_01,1.0/all"

force <- identical(tolower(Sys.getenv("ITAPOP_REDOWNLOAD")), "true")
# Restored at the end of the script: with source(), a top-level on.exit() would run at once.
old_timeout <- options(timeout = max(1800, getOption("timeout")))

for (f in names(files)) {
  dest <- file.path(raw_dir, f)
  if (file.exists(dest) && !force) {
    message("Skipping existing file: ", f)
    next
  }
  message("Downloading: ", files[[f]])
  utils::download.file(files[[f]], dest, mode = "wb", quiet = TRUE)
}

# The service allows few requests per minute and often fails, so requests are spaced
# and repeated. A failed request returns a short message instead of a table.
for (f in names(census_files)) {
  dest <- file.path(raw_dir, f)
  if (file.exists(dest) && !force) {
    message("Skipping existing file: ", f)
    next
  }
  tmp <- paste0(dest, ".part")
  for (attempt in 1:5) {
    message("Downloading: ", f, if (attempt > 1) sprintf(" (attempt %d)", attempt))
    ok <- tryCatch(utils::download.file(census_files[[f]], tmp, mode = "wb", quiet = TRUE, method = "libcurl",
                                        headers = c(Accept = "application/vnd.sdmx.data+csv;version=1.0.0")) == 0,
                   error = function(e) FALSE, warning = function(w) FALSE)
    ok <- ok && startsWith(readLines(tmp, 1, warn = FALSE), "DATAFLOW")
    Sys.sleep(15)
    if (ok) break
  }
  if (!ok) stop("Could not download ", f)
  file.rename(tmp, dest)
}
files <- c(files, census_files)

# Record file sizes, checksums, and timestamps so each release maps to its inputs.
info <- data.frame(
  file = names(files),
  url = unname(files),
  bytes = file.size(file.path(raw_dir, names(files))),
  md5 = unname(tools::md5sum(file.path(raw_dir, names(files)))),
  mtime = format(file.mtime(file.path(raw_dir, names(files))), "%Y-%m-%d %H:%M:%S")
)
utils::write.csv(info, "data-raw/sources_manifest.csv", row.names = FALSE)
options(old_timeout)
message("Saved manifest to data-raw/sources_manifest.csv")
