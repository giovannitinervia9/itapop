# 03_regional.R ----------------------------------------------------------------------
# Votes by municipality and list in the regional elections, 1995-2025, on the
# municipalities of the target configuration. In Trentino-Alto Adige these are the
# elections of the two provincial councils. Run from the package
# root. Writes in data-raw/intermediate/elections:
#   regional_votes.qs2    votes by municipality and list, with the party of list_party.csv
#                         and the candidate for president of the list;
#   regional_turnout.qs2  electors, voters, blank ballots and valid votes by municipality;
#   regional_matches.csv  municipality of the target configuration given to each name.
# Missing: Sardinia, Valle d'Aosta, Sicily 1996, 2006 and 2022, Molise 2018 and 2023,
# Marche 2020 and 2025, Friuli-Venezia Giulia before 2013, Trento before 2008 and in 2018
# and 2023, Bolzano before 2008.

source("data-raw/config.R")
source("data-raw/elections/functions.R")
source("data-raw/elections/02_regional_read.R")
el_out <- file.path(int_dir, "elections")

raw[, region_key := substr(key(fifelse(region %in% c("TRENTO", "BOLZANO"), "TRENTINO", region)), 1, 6)]
raw[reg, on = "region_key", region_code := i.region_code]
stopifnot(!anyNA(raw$region_code))
# Every list and region has one election a year.
raw[, station := fcoalesce(station, "")]
stopifnot(!anyDuplicated(raw[list != ""], by = c("year", "region", "area", "province", "name", "code", "station", "list")))

# Names of the municipalities --------------------------------------------------------
aliases <- c(aliases, "POZZAGLIA SABINO" = "Pozzaglia Sabina", "CASTELLO LAVAZZO" = "Castellavazzo",
             "BASTIA" = "Bastia Umbra", "CIVITELLA S. PAOLO" = "Civitella San Paolo",
             "FORLI'-CESENA" = "Forl\u00ec", "VERBANO-CUSIO-OSSOLA" = "Verbania")
ids <- unique(raw[, .(year, region, region_code, area, province, name, code)])
ids[, `:=`(id = .I, name_key = key(fcoalesce(unname(aliases[name]), name)))]
ids[!name_key %in% names_all$name_key, name_key := key(sub("/.*", "", name))]
# Cortenuova (Bergamo) is written as Cortenova, which is in the province of Lecco.
ids[name == "CORTENOVA" & province == "BERGAMO", name_key := key("Cortenuova")]
lookup <- names_in_years(unique(raw$year))
cand <- lookup[ids[is.na(code)], on = .(year, name_key), allow.cartesian = TRUE,
               .(id, municipality_code, in_region = x.region_code == i.region_code)]
cand <- unique(cand[in_region | municipality_code %in% moved_region])
by_code <- cw[ids[!is.na(code)], on = .(code, from_year <= year, to_year >= year), .(id, municipality_code)]
# The postal votes of Bolzano belong to no municipality.
postal <- ids[code == 21120L, id]
by_code <- by_code[!id %in% postal]
cand <- rbind(cand[, .(id, municipality_code)], by_code)
stopifnot(!anyDuplicated(cand$id), !anyNA(cand$municipality_code), setequal(cand$id, setdiff(ids$id, postal)))
ids[cand, on = "id", municipality_code := i.municipality_code]
# Rows exchanged in the 2000 file. Borgorose and Borgo Velino have 730 and 3965 electors,
# against about 3700 and 750 in the other elections; Piario and Piazza Brembana, next to
# each other in the file, have 990 and 759, against 743 and 977 in 1995 and 797 and 1012
# in 2005.
for (pair in list(c("BORGOROSE", "BORGO VELINO"), c("PIARIO", "PIAZZA BREMBANA"))) {
  i <- ids[, which(year == 2000 & name_key %in% key(pair))]
  stopifnot(length(i) == 2)
  ids[i, municipality_code := rev(municipality_code)]
}
raw[ids, on = .(year, region, area, province, name, code), `:=`(id = i.id, municipality_code = i.municipality_code)]
stopifnot(!anyNA(raw$id))
stopifnot(!anyDuplicated(ids[!is.na(municipality_code)], by = c("year", "region", "name", "municipality_code")))
fwrite(ids[order(year, region, municipality_code), .(year, region, area, province, name, code, municipality_code)],
       file.path(el_out, "regional_matches.csv"))

# Lists ------------------------------------------------------------------------------
parties <- fread("data-raw/elections/list_party.csv", encoding = "UTF-8", na.strings = NULL)[election == "regionali"]
votes <- raw[list != "", .(votes = sum(votes)), by = .(year, region, region_code, municipality_code, list, candidate)]
votes[parties, on = .(year, region, list), `:=`(party = i.party, type = i.type)]
stopifnot(!anyNA(votes$party), !anyNA(votes$votes))
totals <- votes[, .(votes = sum(votes)), by = .(year, region, list)]
stopifnot(nrow(totals) == nrow(parties), totals[parties, on = .(year, region, list), all(votes == i.votes)])
message("Postal votes of Bolzano, in no municipality: ", votes[is.na(municipality_code), paste(year, sum(votes), collapse = "; "), by = year][, paste(V1, collapse = "; ")])
votes <- votes[!is.na(municipality_code)]
stopifnot(!anyDuplicated(votes, by = c("year", "region", "municipality_code", "list")))

# Turnout ----------------------------------------------------------------------------
counts <- c("electors", "electors_male", "voters", "voters_male", "blank_ballots")
units <- unique(raw[!is.na(municipality_code), c("year", "region", "region_code", "id", "municipality_code", "name", "station", counts), with = FALSE])
stopifnot(!anyDuplicated(units, by = c("id", "station")))
# Valid votes are those of the candidates, or of the lists where the candidates have none.
by_list <- raw[list != "", .(list_votes = sum(votes)), by = .(id, station)]
by_cand <- unique(raw[!is.na(candidate_votes), .(id, station, candidate, candidate_votes)])
stopifnot(!anyDuplicated(by_cand, by = c("id", "station", "candidate")))
by_cand <- by_cand[, .(valid_votes = sum(candidate_votes)), by = .(id, station)]
units[by_list, on = .(id, station), list_votes := i.list_votes]
units[by_cand, on = .(id, station), valid_votes := i.valid_votes]
units[is.na(valid_votes) & region == "BOLZANO", valid_votes := list_votes]
# The male electors and voters are zero where the source does not have them.
units[electors_male == 0L & electors > 0L, `:=`(electors_male = NA, voters_male = NA)]
# In 1995 the votes of the candidates of Albissola Marina and Albisola Superiore are
# exchanged.
swap <- units[, year == 1995 & municipality_code %in% c(9003L, 9004L)]
stopifnot(sum(swap) == 2)
units[swap, valid_votes := rev(valid_votes)]
counts <- c(counts, "valid_votes", "list_votes")
units <- units[, lapply(.SD, sum), by = .(year, region, region_code, id, municipality_code, name), .SDcols = counts]
units <- drop_contradictions(units)
# Municipalities whose results were not recorded have no votes.
no_results <- units[is.na(list_votes), id]
stopifnot(units[municipality_code %in% units[id %in% no_results, municipality_code], !anyDuplicated(paste(year, municipality_code))])
votes <- votes[!units[id %in% no_results], on = .(year, region, municipality_code)]
turnout <- units[, lapply(.SD, sum), by = .(year, region, region_code, municipality_code), .SDcols = counts]

# Municipalities of the region without data: they were split off from others.
targets <- rbind(mun[, .(region_code, municipality_code, province_code)])
elections <- unique(units[, .(year, region, region_code)])
grid <- targets[elections, on = "region_code", allow.cartesian = TRUE]
grid <- grid[!(region == "TRENTO" & province_code != 22L) & !(region == "BOLZANO" & province_code != 21L)]
absent <- grid[!turnout, on = .(year, region, municipality_code)]
absent <- absent[!municipality_code %in% moved_region]   # They voted in the previous region.
# A municipality can come from several, such as Mappano from four. The last two were created
# before the first year of new_municipalities.csv.
origins <- rbind(fread(file.path(out_dir, "new_municipalities.csv"))[, .(municipality_code = new_code, parent = parent_code)],
                 data.table(municipality_code = c(27044L, 58122L), parent = c(27042L, 58059L)))
stopifnot(!anyDuplicated(origins))
split_off <- origins[absent, on = "municipality_code", nomatch = NULL, allow.cartesian = TRUE,
                     .(year, region, municipality_code, parent)]
absent[mun, on = "municipality_code", name := i.municipality_name]
turnout <- rbind(turnout, absent[, .(year, region, region_code, municipality_code)], fill = TRUE)
turnout[, before_split := FALSE]
marked <- unique(split_off[, .(year, region, municipality_code = c(municipality_code, parent))])
turnout[marked, on = .(year, region, municipality_code), before_split := TRUE]
# Every new municipality without data is marked with all those it comes from, and no other.
stopifnot(turnout[(before_split), .N] == nrow(marked),
          absent[municipality_code %in% origins$municipality_code, .N] == nrow(unique(split_off[, .(year, region, municipality_code)])),
          split_off[, .(n = .N), by = .(year, region, municipality_code)][origins[, .(all = .N), by = municipality_code], on = "municipality_code", nomatch = NULL, all(n == all)])
votes[turnout, on = .(year, region, municipality_code), before_split := i.before_split]
message("Municipalities of the region with no data and not split off later:")
print(absent[!municipality_code %in% origins$municipality_code, .(year, region, municipality_code, name)], nrows = 200)

# Checks -----------------------------------------------------------------------------
stopifnot(sum(votes$votes) == raw[!is.na(municipality_code) & !id %in% no_results, sum(votes[list != ""])], !anyNA(votes$before_split))
odd <- turnout[voters > electors | voters_male > voters | electors_male > electors]
message("Municipalities with more voters than electors: ", nrow(odd))
stopifnot(!turnout[, any(valid_votes + fcoalesce(blank_ballots, 0L) > voters | list_votes > valid_votes, na.rm = TRUE)],
          odd[, all(voters > electors)])
print(merge(odd, mun[, .(municipality_code, municipality_name)], by = "municipality_code")[order(year, region)], nrows = 150)

setkey(votes, year, region, municipality_code, party, list)
setkey(turnout, year, region, municipality_code)
qs_save(votes, file.path(el_out, "regional_votes.qs2"), compress_level = qs2_level, nthreads = qs2_threads)
qs_save(turnout, file.path(el_out, "regional_turnout.qs2"), compress_level = qs2_level, nthreads = qs2_threads)
message(sprintf("votes: %d rows; turnout: %d rows", nrow(votes), nrow(turnout)))
