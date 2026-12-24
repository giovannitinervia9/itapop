# 02_regional_read.R ------------------------------------------------------------------
# Reads the regional elections, 1995-2025, in one format. Sourced by 03_regional.R.
# Sources, in data-raw/raw/elections/regionali:
#   Eligendo archive of the Ministry of the Interior (regionali_*, turnout_*);
#   Autonomous Region of Friuli-Venezia Giulia (fvg_*); Sicilian Region (sicilia_*);
#   autonomous provinces of Trento and Bolzano (trento_*, bolzano_*).
# Result, `raw`: one row by municipality (or polling station), presidential candidate and
# list. `code` is the ISTAT code when the source has it.

reg_dir <- file.path(raw_dir, "elections", "regionali")

read_text <- function(file, sep = ";") {
  d <- fread(file.path(reg_dir, file), sep = sep, colClasses = "character", encoding = "UTF-8",
             fill = TRUE, quote = "\"", na.strings = NULL)
  for (j in names(d)) {
    bad <- !validUTF8(d[[j]])
    if (any(bad)) set(d, which(bad), j, iconv(d[[j]][bad], "latin1", "UTF-8"))
  }
  setnames(d, toupper(sub("^\ufeff", "", names(d))))[]
}

# Ministry of the Interior -----------------------------------------------------------
read_ministry <- function(file) {
  d <- if (grepl("xlsx$", file)) {
    x <- as.data.table(readxl::read_excel(file.path(reg_dir, file), col_types = "text"))
    setnames(x, toupper(names(x)))[]
  } else read_text(file)
  data.table(
    file = file, year = as.integer(sub("\\D*(\\d{4}).*", "\\1", file)),
    region = trimws(column(d, "REGIONE", "REG")), area = trimws(column(d, "CIRCOSCRIZIONE", "CIRCOSCR", "CIRC")),
    province = trimws(column(d, "PROVINCIA", "PROV")), name = trimws(column(d, "COMUNE")), code = NA_integer_,
    station = column(d, "SEZIONE"),
    candidate = trimws(paste(column(d, "COGNOME", "COGNOME_CANDIDATO"), column(d, "NOME", "NOME_CANDIDATO"))),
    candidate_votes = number(column(d, "VOTI_CANDIDATO", "VOTICANDIDATO", "VOTICANDIDLEADER", "VOTICAND", "VOTICANDLEADER")),
    list = trimws(column(d, "LISTA", "DESCRLISTA")), votes = number(column(d, "VOTI_LISTA", "VOTILISTA")),
    electors = number(column(d, "ELETTORI", "ELETTORITOT", "ELETTORI_TOT", "ELETTORI_TOTALI")),
    electors_male = number(column(d, "ELETTORI_MASCHI", "ELETTORI_M", "ELETTORIMASCHI", "ELETTORI_UOMINI")),
    voters = number(column(d, "VOTANTI", "VOTANTITOT", "VOTANTI_TOT", "VOTANTI_TOTALI")),
    voters_male = number(column(d, "VOTANTI_MASCHI", "VOTANTI_M", "VOTANTIMASCHI", "VOTANTI_UOMINI")),
    blank_ballots = number(column(d, "SCHEDE_BIANCHE", "SKBIANCHE"))
  )
}
raw <- rbindlist(lapply(list.files(reg_dir, "^regionali_"), read_ministry))

# In 2024 the turnout of Abruzzo and Basilicata is in separate files.
for (r in c("abruzzo", "basilicata")) {
  d <- read_text(sprintf("turnout_2024_%s.csv", r))
  stopifnot(!anyDuplicated(d$COMUNE))
  extra <- data.table(year = 2024L, region = d$REGIONE, name = d$COMUNE, electors = number(d$NUMELETTORI),
                      electors_male = number(d$NUMELETTORIMASCHI), voters = number(d$VOTANTI),
                      voters_male = number(d$VOTANTIMASCHI), blank_ballots = number(d$SKBIANCHE))
  raw[extra, on = .(year, region, name), `:=`(electors = i.electors, electors_male = i.electors_male,
      voters = i.voters, voters_male = i.voters_male, blank_ballots = i.blank_ballots)]
}

# Regions and autonomous provinces ---------------------------------------------------
# Rows for the lists, then rows for the presidential candidates with an empty list.
# `turnout` has one row by code.
regional <- function(year, region, lists, presidents, turnout) {
  stopifnot(!anyDuplicated(turnout$code), !anyNA(turnout$code), setequal(lists$code, turnout$code))
  x <- rbind(lists, presidents, fill = TRUE)
  if (!"candidate" %in% names(x)) x[, candidate := NA_character_]
  x[is.na(list), list := ""]
  x <- turnout[x, on = "code"]
  x[, `:=`(file = paste(region, year), year = as.integer(year), region = region)]
  for (j in setdiff(names(raw), names(x))) set(x, j = j, value = raw[[j]][NA_integer_])
  x[, names(raw), with = FALSE]
}
person <- function(surname, name) toupper(trimws(paste(surname, name)))

# Friuli-Venezia Giulia. The files of 2013 have no blank ballots, those of 2018 link lists
# and candidates with a code, those of 2023 do not link them.
friuli <- function(year) {
  d <- lapply(c(l = "liste", p = "presidente", a = "affluenza"), function(k) read_text(sprintf("fvg_%d_%s.csv", year, k), ","))
  code <- function(x) as.integer(column(x, "COD_ISTAT", "COD_ISTAT_COMUNE", "CODICE_ISTAT_COMUNE"))
  p <- data.table(code = code(d$p), id = column(d$p, "PREMIER_ID"), candidate_votes = number(column(d$p, "VOTI", "VOTI_CANDIDATO")),
                  candidate = person(column(d$p, "COGNOME", "COGNOME_CANDIDATO_PRESIDENTE", "COGNOME_CANDIDATO"),
                                     column(d$p, "NOME", "NOME_CANDIDATO_PRESIDENTE", "NOME_CANDIDATO")))
  l <- data.table(code = code(d$l), id = column(d$l, "PREMIER_ID"), votes = number(column(d$l, "VOTI", "VOTI_LISTA")),
                  list = trimws(column(d$l, "LISTA", "NOME_LISTA")), candidate = NA_character_)
  if (year == 2013) l[, candidate := person(d$l$COGNOME_CANDIDATO_PRESIDENTE_COLLEGATO, d$l$NOME_CANDIDATO_PRESIDENTE_COLLEGATO)]
  if (year == 2018) l[unique(p[, .(id, candidate)]), on = "id", candidate := i.candidate]
  a <- data.table(code = code(d$a), name = column(d$a, "COMUNE", "NOME_COMUNE"),
                  electors = number(column(d$a, "ELETTORI_T", "ISCRITTI_T", "ELETTORI_TOTALI")),
                  electors_male = number(column(d$a, "ELETTORI_M", "ISCRITTI_M", "ELETTORI_MASCHI")),
                  voters = number(column(d$a, "VOTANTI_T", "VOTANTI_TOTALI")), voters_male = number(column(d$a, "VOTANTI_M", "VOTANTI_MASCHI")))
  if (year != 2013) a[unique(data.table(code = code(d$p), b = number(d$p$SCHEDE_BIANCHE))), on = "code", blank_ballots := i.b]
  regional(year, "FRIULI-VENEZIA GIULIA", l[, !"id"], p[, !"id"], a)
}

# Sicily. No blank ballots. In 2008 the voters are those of the first of two days.
sicily <- function(year) {
  d <- lapply(c(l = "VotiListeProvinciali", p = "VotiListeRegionali", a = "affluenza"), function(k) read_text(sprintf("sicilia_%d_%s.csv", year, k)))
  p <- d$p[, .(code = as.integer(COMUNE_CODISTAT), candidate = person(CANDIDATO_PRESIDENTE_COGNOME, CANDIDATO_PRESIDENTE_NOME),
               candidate_votes = number(LISTA_REGIONALE_VOTI_PER_COMUNE), slate = LISTA_REGIONALE_DENOMINAZIONE)]
  l <- d$l[, .(code = as.integer(COMUNE_CODISTAT), list = trimws(LISTA_PROVINCIALE_DENOMINAZIONE),
               votes = number(LISTA_PROVINCIALE_VOTI_PER_COMUNE), slate = LISTA_REGIONALE_DENOMINAZIONE)]
  l[unique(p[, .(slate, candidate)]), on = "slate", candidate := i.candidate]
  a <- d$a[ORARIO == max(ORARIO), .(code = as.integer(COMUNE_CODISTAT), name = COMUNE_NOME, electors = number(ELETTORATO_ATTIVO), voters = number(AFFLUENZA))]
  if (year == 2008) a[, voters := NA]
  regional(year, "SICILIA", l[, !"slate"], p[, !"slate"], a)
}

# Province of Trento. The candidates have only a code, and their votes are not in the files.
# In 2013 there are the votes for a candidate and no list, for the whole municipality.
trento <- function(year) {
  l <- read_text(sprintf("trento_%d_votiliste.txt", year))
  a <- read_text(sprintf("trento_%d_aff22.txt", year))
  setnames(l, gsub(" ", "", names(l)))
  setnames(a, gsub(" ", "", names(a)))
  codes <- function(x) as.integer(column(x, "COD.ISTATCOMUNE", "ISTATCOMUNE"))
  lists <- data.table(code = codes(l), list = trimws(l$NOMELISTA), votes = number(l$VOTI), candidate = column(l, "PREMIERID", "PRESIDENTEID"))
  p <- NULL
  if (year == 2013) {
    only <- unique(data.table(code = codes(l), only = number(l$VOTISOLOALPRESIDENTE)))
    stopifnot(!anyDuplicated(only$code))
    p <- lists[, .(candidate_votes = sum(votes)), by = code][only, on = "code", .(code, candidate_votes = candidate_votes + i.only)]
  }
  turnout <- data.table(code = codes(a), name = trimws(column(a, "COMUNE", "NOMECOMUNE")), electors = number(column(a, "ISCRITTIT", "ELETTORIT")),
                        electors_male = number(column(a, "ISCRITTIM", "ELETTORIM")), voters = number(a$VOTANTIT), voters_male = number(a$VOTANTIM))
  if (year == 2008) turnout[, `:=`(blank_ballots = number(a$SCHEDEBIANCHE))]
  regional(year, "TRENTO", lists, p, turnout)
}

# Province of Bolzano: no candidates for president. Code 21120 has the postal votes, which
# belong to no municipality.
bolzano <- function(year) {
  l <- read_text(sprintf("bolzano_%d_liste.csv", year), if (year == 2018) "\t" else ";")
  a <- read_text(sprintf("bolzano_%d_affluenza.csv", year), if (year == 2018) "\t" else ";")
  if (year >= 2018) a <- a[as.integer(MUNI_HH) == max(as.integer(MUNI_HH))]
  lists <- data.table(code = as.integer(column(l, "COMM_ISTAT", "MUNI_NUM")), list = trimws(column(l, "LIST_NAME")),
                      votes = number(column(l, "LISTVOTES", "LIST_VOTES")), blank = number(column(l, "BLANKS", "MUNI_BLANK")))
  turnout <- data.table(code = as.integer(column(a, "COMM_ISTAT", "MUNI_NUM")), name = column(a, "LOC_DESC_I", "MUNI_DESC_I"),
                        electors = number(column(a, "VT_HASRIGHT", "MUNI_RIGHT_T")), voters = number(column(a, "VT_VOTERS22", "MUNI_VOTERS_T")),
                        voters_male = number(column(a, "MUNI_VOTERS_M")))
  if (year == 2023) turnout[voters > 0 & voters_male == 0, voters_male := NA]
  turnout[unique(lists[, .(code, blank)]), on = "code", blank_ballots := i.blank]
  regional(year, "BOLZANO", lists[, !"blank"], NULL, turnout)
}

raw <- rbindlist(c(list(raw), lapply(c(2013, 2018, 2023), friuli), lapply(c(2008, 2012, 2017), sicily),
                   lapply(c(2008, 2013), trento), lapply(c(2008, 2013, 2018, 2023), bolzano)))
raw[is.na(list), list := ""]
