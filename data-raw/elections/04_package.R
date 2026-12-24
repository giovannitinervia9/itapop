# 04_package.R -----------------------------------------------------------------------
# Writes the election files of the release and the tables `parties` and `election_lists`,
# from the output of 01_votes.R and 03_regional.R. One file of votes and one of turnout
# for each type of election. Run from the package root.

source("data-raw/config.R")
el_int <- file.path(int_dir, "elections")
labels <- c("camera", "senato", "europee", "regionali")
counts <- c("electors", "electors_male", "voters", "voters_male", "blank_ballots", "valid_votes", "list_votes")

votes <- rbind(qs_read(file.path(el_int, "votes.qs2"))[, candidate := NA_character_],
               qs_read(file.path(el_int, "regional_votes.qs2"))[, election := "regionali"][, c("region", "region_code") := NULL])
turnout <- rbind(qs_read(file.path(el_int, "turnout.qs2")),
                 qs_read(file.path(el_int, "regional_turnout.qs2"))[, election := "regionali"][, c("region", "region_code") := NULL])
votes[, type := NULL]
# A municipality votes for one region a year, so the region can be left out.
stopifnot(!anyDuplicated(turnout, by = c("election", "year", "municipality_code")),
          !anyDuplicated(votes, by = c("election", "year", "municipality_code", "list")))

# TRUE when a figure is missing. The counts of men are left out: whole regions and
# elections do not have them.
main_counts <- setdiff(counts, c("electors_male", "voters_male"))
turnout[, incomplete := !before_split & rowSums(is.na(.SD)) > 0, .SDcols = main_counts]

# Municipalities without votes keep a row with missing values, as in the other datasets.
empty <- turnout[!votes, on = .(election, year, municipality_code)]
stopifnot(empty[, all(is.na(list_votes))])
votes <- rbind(votes, empty[, .(election, year, municipality_code, before_split)], fill = TRUE)

for (e in labels) {
  v <- add_areas(votes[election == e][, election := NULL], c("party", "list", "candidate", "votes", "before_split"))
  t <- add_areas(turnout[election == e][, election := NULL], c(counts, "incomplete", "before_split"))
  setkey(v, year, region_code, province_code, municipality_code, party, list)
  setkey(t, year, region_code, province_code, municipality_code)
  stopifnot(v[, sum(votes, na.rm = TRUE)] == t[, sum(list_votes, na.rm = TRUE)])
  files <- file.path(out_dir, sprintf("election_%s_%s.qs2", c("votes", "turnout"), e))
  qs_save(v, files[1], compress_level = qs2_level, nthreads = qs2_threads)
  qs_save(t, files[2], compress_level = qs2_level, nthreads = qs2_threads)
  message(sprintf("%s: %d and %d rows, %.1f and %.1f MB, years %s", e, nrow(v), nrow(t), file.size(files[1]) / 2^20,
                  file.size(files[2]) / 2^20, paste(unique(t$year), collapse = ", ")))
}

# Lookup tables ----------------------------------------------------------------------
read_table <- function(f) fread(file.path("data-raw/elections", f), encoding = "UTF-8", na.strings = "")
parties <- read_table("parties.csv")[, .(party, party_name = name, predecessors, split_from)]
# fread() keeps quoted empty strings.
parties[predecessors == "", predecessors := NA]
parties[split_from == "", split_from := NA]
lists <- read_table("list_party.csv")
env <- new.env()
load("data/regions.rda", envir = env)
names_reg <- c(env$regions$region_name, "Trento", "Bolzano")
hit <- match(lists$region, toupper(sub("/.*", "", names_reg)))
lists[!is.na(hit), region := sub("/.*", "", names_reg)[hit[!is.na(hit)]]]
stopifnot(lists[election == "regionali", !any(region == toupper(region))])
# Two descriptions among the components are not parties.
lists[, components := vapply(strsplit(components, ";"), function(x) {
  paste(setdiff(x, c("altri", "coalizione regionale di centro-sinistra", NA)), collapse = ";")
}, "")]
lists[components == "", components := NA]
election_lists <- lists[, .(election = factor(election, levels = labels), year, area = region, list, party, type, components)]
setorder(election_lists, election, year, area, party, list)
setorder(parties, party)
# `by = c("party", "list")` can be joined to this table without the area.
stopifnot(!anyDuplicated(unique(election_lists[, !"area"]), by = c("election", "year", "party", "list")),
          !anyDuplicated(election_lists, by = c("election", "year", "area", "list")))
stopifnot(!anyDuplicated(parties$party), all(election_lists$party %in% parties$party),
          votes[!is.na(party), all(party %in% parties$party)],
          nrow(unique(votes[!is.na(list), .(election, year, list)])[!election_lists, on = .(election, year, list)]) == 0L)
parties <- as.data.frame(parties)
election_lists <- as.data.frame(election_lists)
save(parties, file = "data/parties.rda", compress = "xz", version = 2)
save(election_lists, file = "data/election_lists.rda", compress = "xz", version = 2)
message(sprintf("parties: %d rows; election_lists: %d rows", nrow(parties), nrow(election_lists)))
