# 01_votes.R -------------------------------------------------------------------------
# Votes by municipality and list in the elections of the Chamber of Deputies, the Senate
# and the European Parliament, 2004-2024, on the municipalities of the target configuration.
# The files come from the Eligendo archive of the Ministry of the Interior, in
# data-raw/raw/elections. They have no ISTAT codes: municipalities are matched by name.
# Run from the package root. Writes in
# data-raw/intermediate/elections:
#   votes.qs2    votes by municipality and list, with the party of list_party.csv;
#   turnout.qs2  electors, voters, blank ballots and valid votes by municipality;
#   matches.csv  municipality of the target configuration given to each name.

source("data-raw/config.R")
source("data-raw/elections/functions.R")
el_raw <- file.path(raw_dir, "elections")
el_out <- file.path(int_dir, "elections")
dir.create(el_out, showWarnings = FALSE)

files <- data.table(file = list.files(el_raw, "^(camera|senato|europee)_20"))
files <- files[!grepl("turnout", file)]
files[, `:=`(election = sub("_.*", "", file), year = as.integer(gsub("\\D", "", file)), aosta = grepl("vaosta", file) & grepl("camera", file))]
stopifnot(files[, uniqueN(paste(election, year))] == 15L)

# Reading ----------------------------------------------------------------------------
read_file <- function(file, election, year, aosta) {
  d <- fread(file.path(el_raw, file), sep = ";", colClasses = "character", encoding = "UTF-8",
             fill = TRUE, quote = "\"", na.strings = NULL)
  setnames(clean_text(d), toupper(names(d)))
  x <- data.table(
    election = election, year = year,
    area = trimws(column(d, "CIRCOSCRIZIONE", "CIRC-REG", "COLLEGIO", "DESCCIRCEUROPEA")),
    region = trimws(column(d, "REGIONE", "DESCREGIONE")),
    province = trimws(column(d, "PROVINCIA", "DESCPROVINCIA")),
    district = paste(column(d, "COLLEGIOPLURINOMINALE", "COLLPLURI"), column(d, "COLLEGIOUNINOMINALE", "COLLUNINOM")),
    name = trimws(column(d, "COMUNE", "DESCCOMUNE")),
    list = trimws(column(d, "LISTA", "DESCRLISTA", "DESCLISTA", "CONTRASSEGNO")),
    candidate = paste(column(d, "COGNOME"), column(d, "NOME")),
    votes = number(column(d, "VOTI_LISTA", "VOTILISTA", "NUMVOTI", "TOTVOTI")),
    candidate_votes = number(column(d, "VOTI_CANDIDATO", "VOTICANDIDATO")),
    electors = number(column(d, "ELETTORI", "ELETTORI_TOTALI", "ELETTORITOT")),
    electors_male = number(column(d, "ELETTORI_MASCHI", "ELETTORIM", "ELETTORI_M")),
    voters = number(column(d, "VOTANTI", "VOTANTI_TOTALI", "VOTANTITOT")),
    voters_male = number(column(d, "VOTANTI_MASCHI", "VOTANTIM", "VOTANTI_M")),
    blank_ballots = number(column(d, "SCHEDE_BIANCHE", "SKBIANCHE", "SCHEDEBIANCHE", "NUMSCHEDEBIANCHE"))
  )
  x[, aosta := election != "europee" & (aosta | grepl("AOSTA", paste(area, region)))]
  # In Valle d'Aosta there is one seat: the votes are those of the candidate.
  x[aosta & is.na(votes), votes := candidate_votes]
  x[aosta == TRUE, candidate_votes := NA]
  x[]
}
raw <- rbindlist(Map(read_file, files$file, files$election, files$year, files$aosta))
message("Rows: ", nrow(raw), "; exact duplicates: ", sum(duplicated(raw)), "; missing votes: ", sum(is.na(raw$votes)))
print(raw[, .(rows = .N, names = uniqueN(name), votes = sum(votes, na.rm = TRUE)), by = .(election, year)])

# Regions of the constituencies ------------------------------------------------------
raw[, region_key := substr(key(fifelse(is.na(region) | election == "camera", sub(" [0-9]$", "", area), region)), 1, 6)]
raw[aosta == TRUE, region_key := "VALLED"]
raw[reg, on = "region_key", region_code := i.region_code]
stopifnot(!anyNA(raw$region_code))

# In 2022 electors and voters of Valle d'Aosta (Chamber) and of Valle d'Aosta and
# Trentino-Alto Adige (Senate) are in separate files.
for (el in c("camera", "senato")) {
  d <- fread(file.path(el_raw, sprintf("%s_2022_turnout.csv", el)), sep = ";", colClasses = "character", encoding = "UTF-8")
  extra <- data.table(
    election = el, year = 2022L, name_key = key(iconv(column(d, "COMUNE", "DENOMINAZIONE"), "UTF-8", "UTF-8", sub = "")),
    region_code = if ("REGIONE" %in% names(d)) fifelse(grepl("AOSTA", d$REGIONE), 2L, 4L) else 2L,
    electors = number(column(d, "NUMELETTORI", "ELETTORITOTALI")),
    electors_male = number(column(d, "NUMELETTORIMASCHI", "ELETTORIMASCHI")),
    voters = number(column(d, "VOTANTITOT", "VOTANTITOTALI")),
    voters_male = number(column(d, "VOTANTIMASCHI")), blank_ballots = number(column(d, "SKBIANCHE"))
  )
  stopifnot(!anyDuplicated(extra, by = c("name_key", "region_code")))
  raw[, name_key := key(iconv(name, "UTF-8", "UTF-8", sub = ""))]
  raw[extra, on = .(election, year, region_code, name_key), `:=`(
    electors = i.electors, electors_male = i.electors_male, voters = i.voters, voters_male = i.voters_male, blank_ballots = i.blank_ballots
  )]
}
raw[, name_key := NULL]
print(unique(raw[is.na(voters), .(election, year, region_code, name)]))

# Names of the municipalities --------------------------------------------------------
lookup <- names_in_years(unique(raw$year))

ids <- unique(raw[, .(election, year, area, province, region_code, name)])
ids[, `:=`(id = .I, name_key = key(fcoalesce(unname(aliases[name]), name)))]
ids[!name_key %in% names_all$name_key, name_key := key(sub("/.*", "", name))]   # Bilingual names.
stopifnot(all(names(aliases) %in% ids$name))
# In 2004 Cortenuova (Bergamo) is written as Cortenova, which is in the province of Lecco.
ids[name == "CORTENOVA" & province == "Bergamo", name_key := key("Cortenuova")]

cand <- lookup[ids, on = .(year, name_key), allow.cartesian = TRUE,
               .(id, municipality_code, in_region = x.region_code == i.region_code)]
cand <- unique(cand[in_region | municipality_code %in% moved_region])
# An old row of the register also gives this name to code 30117, which is Tarvisio.
cand <- cand[!(id %in% ids[name == "CAMPOLONGO AL TORRE", id] & municipality_code == 30117L)]
stopifnot(!anyDuplicated(cand$id), setequal(cand$id, ids$id))
ids[cand, on = "id", municipality_code := i.municipality_code]
# Two municipalities with the same name must not end in the same one.
stopifnot(!anyDuplicated(ids, by = c("election", "year", "name", "municipality_code")))
# In the 2006 Senate file the rows of Roccabascerana (1836 electors for the Chamber) and
# Rocca San Felice (756) are exchanged.
swap <- ids[, election == "senato" & year == 2006 & municipality_code %in% c(64078L, 64079L)]
stopifnot(sum(swap) == 2)
ids[swap, municipality_code := rev(municipality_code)]
raw[ids, on = .(election, year, area, province, region_code, name), `:=`(id = i.id, municipality_code = i.municipality_code)]
stopifnot(!anyDuplicated(raw, by = c("id", "district", "list")))
setorder(ids, election, year, municipality_code)
fwrite(ids[, .(election, year, area, province, name, municipality_code)], file.path(el_out, "matches.csv"))

# Votes for a candidate only ---------------------------------------------------------
# In 2018 and 2022 a ballot can be valid for the candidate of a single-member district and for
# no list. As in the official results, these votes go to the lists of the candidate. In Valle
# d'Aosta, and in Trentino-Alto Adige for the Senate in 2022, the votes are those of the
# candidates, each with one symbol, and there is nothing to share out. Three lists have no
# candidate in a district: they keep their votes.
raw[, no_candidate := startsWith(candidate, "CANDIDATO NON PRESENTE")]
stopifnot(raw[no_candidate == TRUE, all(candidate_votes == 0) && uniqueN(paste(election, year, district, list)) == 3L],
          raw[!is.na(candidate_votes), uniqueN(candidate_votes), by = .(id, district, candidate)][, all(V1 == 1L)])
published <- raw[, .(votes = sum(votes)), by = .(election, year)]
raw[!is.na(candidate_votes) & !no_candidate, votes := {
  lists <- unique(list)
  places <- unique(id)
  cell <- cbind(match(id, places), match(list, lists))
  # Every list of the candidate has a row in every municipality of the district.
  stopifnot(length(votes) == length(lists) * length(places))
  v <- matrix(0L, length(places), length(lists))
  v[cell] <- votes
  total <- candidate_votes[match(places, id)]
  votes + share_candidate_votes(v, total - as.integer(rowSums(v)))[cell]
}, by = .(election, year, district, candidate)]
stopifnot(raw[!is.na(candidate_votes) & !no_candidate, sum(votes) == candidate_votes[1], by = .(id, district, candidate)][, all(V1)])
print(raw[, .(votes = sum(votes)), by = .(election, year)][published, on = .(election, year), .(election, year, lists = i.votes, candidate_only = votes - i.votes)])

# Turnout ----------------------------------------------------------------------------
# Every row of a municipality repeats electors and voters. The largest cities are split
# into districts in 2018 and 2022.
counts <- c("electors", "electors_male", "voters", "voters_male", "blank_ballots")
units <- unique(raw[, c("election", "year", "id", "municipality_code", "name", "district", counts), with = FALSE])
stopifnot(!anyDuplicated(units, by = c("id", "district")))

# In 2004 the electors of eight municipalities of Reggio nell'Emilia, from Canossa (which
# follows Campegine in the file) to Cavriago, are moved down by one row: Casalgrande has
# 3543 electors, those of Carpineti, and 10408 voters, and Canossa has the 7550 of
# Cavriago. Moved back, they are within 6% of the electors of the 2006 general election,
# for men too, and turnout is between 78% and 86%.
rows <- match(c(35018L, 35011:35017), units[, fifelse(election == "europee" & year == 2004, municipality_code, NA_integer_)])
stopifnot(units$name[rows] == c("CANOSSA", "CARPINETI", "CASALGRANDE", "CASINA", "CASTELLARANO", "CASTELNOVO DI SOTTO",
                                "CASTELNOVO NE' MONTI", "CAVRIAGO"),
          units$electors[rows] == c(7550L, 2805L, 3543L, 12423L, 3612L, 10164L, 6329L, 8447L))
units[rows, c("electors", "electors_male") := .(electors[c(2:8, 1)], electors_male[c(2:8, 1)])]
near <- units[election == "camera" & year == 2006][units[rows], on = "municipality_code"]
stopifnot(near[, all(abs(i.electors / electors - 1) < 0.06 & abs(i.electors_male / electors_male - 1) < 0.06)],
          near[, all(between(i.voters / i.electors, 0.78, 0.86))])

# The valid votes are those of the lists, which in 2018 and 2022 include the votes for a
# candidate only.
by_list <- raw[, .(list_votes = sum(votes)), by = .(id, district)]
units[by_list, on = .(id, district), list_votes := i.list_votes]
units[, valid_votes := list_votes]
counts <- c(counts, "valid_votes", "list_votes")
units <- units[, lapply(.SD, sum), by = .(election, year, id, municipality_code, name), .SDcols = counts]
units <- drop_contradictions(units)
stopifnot(!anyNA(units$list_votes))

# Municipalities ---------------------------------------------------------------------
turnout <- units[, lapply(.SD, sum), by = .(election, year, municipality_code), .SDcols = counts]
targets <- mun$municipality_code
grid <- unique(units[, .(election, year)])[, .(municipality_code = targets), by = .(election, year)]
turnout <- turnout[grid, on = .(election, year, municipality_code)]

# Municipalities split off from others: before the split their voters are counted in
# those of origin, and `before_split` marks both.
new_mun <- fread(file.path(out_dir, "new_municipalities.csv"))
turnout[, before_split := FALSE]
absent <- turnout[is.na(list_votes), .(election, year, municipality_code)]
for (i in seq_len(nrow(new_mun))) {
  when <- absent[municipality_code == new_mun$new_code[i], .(election, year)]
  turnout[when, on = .(election, year), before_split :=
            before_split | municipality_code %in% c(new_mun$new_code[i], new_mun$parent_code[i])]
}
stopifnot(turnout[is.na(list_votes), all(before_split)])
stopifnot(turnout[is.na(voters) & !before_split, identical(paste(election, municipality_code), "europee 23048")])

votes <- raw[, .(votes = sum(votes)), by = .(election, year, municipality_code, region_code, list)]
parties <- fread("data-raw/elections/list_party.csv", encoding = "UTF-8", na.strings = NULL)[election != "regionali"]
list_region <- function(election, year, region_code) {
  fcase(election == "europee", "Italia", region_code == 2L, "Valle d'Aosta",
        election == "senato" & year != 2018L & region_code == 4L, "Trentino-Alto Adige",
        election == "senato" & year != 2018L, "Italia (senza Valle d'Aosta e Trentino-Alto Adige)",
        default = "Italia (senza Valle d'Aosta)")
}
votes[, region := list_region(election, year, region_code)]
votes[, list := trimws(gsub("\"", "", list))]
votes[parties, on = .(election, year, region, list), `:=`(party = i.party, type = i.type)]
stopifnot(!anyNA(votes$party), !anyDuplicated(votes, by = c("election", "year", "municipality_code", "list")))
national <- votes[, .(votes = sum(votes)), by = .(election, year, region, list)]
stopifnot(nrow(national) == nrow(parties), national[parties, on = .(election, year, region, list), all(votes == i.votes)])
votes[, c("region_code", "region") := NULL]
votes[turnout, on = .(election, year, municipality_code), before_split := i.before_split]

# Municipalities whose results for the Chamber and the Senate look exchanged between lists.
# They are kept as published; the shares recorded in the file must still be in the data.
suspect <- fread("data-raw/elections/suspect_rows.csv", encoding = "UTF-8")
suspect <- suspect[, tstrsplit(unlist(strsplit(shares_chamber_senate, " ")), "[:/]"), by = .(year, municipality_code)]
setnames(suspect, 3:5, c("party", "camera", "senato"))
suspect <- melt(suspect, measure.vars = c("camera", "senato"), variable.name = "election", value.name = "recorded", variable.factor = FALSE)
shares <- votes[, .(votes = sum(votes)), by = .(election, year, municipality_code, party)]
shares[, share := 100 * votes / sum(votes), by = .(election, year, municipality_code)]
suspect[shares, on = .(election, year, municipality_code, party), share := i.share]
stopifnot(suspect[, all(abs(fcoalesce(share, 0) - as.numeric(recorded)) < 0.051)])

# Checks -----------------------------------------------------------------------------
totals <- votes[, .(votes = sum(votes)), by = .(election, year)][raw[, .(raw = sum(votes)), by = .(election, year)], on = .(election, year)]
stopifnot(totals[, all(votes == raw)], sum(turnout$list_votes, na.rm = TRUE) == sum(raw$votes))
odd <- turnout[voters > electors | voters_male > voters | electors_male > electors]
message("Municipalities with more voters than electors: ", nrow(odd))
stopifnot(!turnout[, any(valid_votes + blank_ballots > voters | list_votes > valid_votes, na.rm = TRUE)],
          odd[, all(voters > electors & voters_male <= voters)])
print(merge(odd, mun[, .(municipality_code, municipality_name)], by = "municipality_code"), nrows = 200)

setkey(votes, election, year, municipality_code, party, list)
setkey(turnout, election, year, municipality_code)
qs_save(votes, file.path(el_out, "votes.qs2"), compress_level = qs2_level, nthreads = qs2_threads)
qs_save(turnout, file.path(el_out, "turnout.qs2"), compress_level = qs2_level, nthreads = qs2_threads)
message(sprintf("votes: %d rows, %.1f MB; turnout: %d rows, %.1f MB", nrow(votes), file.size(file.path(el_out, "votes.qs2")) / 2^20,
                nrow(turnout), file.size(file.path(el_out, "turnout.qs2")) / 2^20))
