# functions.R ------------------------------------------------------------------------
# Shared by 01_votes.R and 03_regional.R: reading of the files, votes for a candidate only,
# names and regions of the municipalities. Needs data-raw/config.R.

# Reading ----------------------------------------------------------------------------
number <- function(x) {
  x <- sub(",00$", "", trimws(fcoalesce(x, "")))
  stopifnot(all(grepl("^[0-9]*$", x)))
  as.integer(fifelse(x == "", NA_character_, x))
}
# First column of `d` among `options`, or NA when it is not in the file.
column <- function(d, ...) {
  k <- intersect(c(...), names(d))
  if (length(k)) d[[k[1]]] else rep(NA_character_, nrow(d))
}

# Some files mix UTF-8 and Latin-1, or have the apostrophe and the euro sign of
# Windows-1252 read as control characters.
clean_text <- function(d) {
  for (j in names(d)) {
    bad <- !validUTF8(d[[j]])
    if (any(bad)) set(d, which(bad), j, iconv(d[[j]][bad], "latin1", "UTF-8"))
    odd <- grepl("[\u0080-\u009f]", d[[j]])
    if (any(odd)) set(d, which(odd), j, gsub("\u0080", "\u20ac", gsub("\u0092", "'", d[[j]][odd], fixed = TRUE), fixed = TRUE))
    stopifnot(!grepl("[\u0080-\u009f]", d[[j]][odd]))
  }
  d
}

# Votes for a candidate only ---------------------------------------------------------
# Shares out `n` votes in proportion to `votes`, by the largest remainders. The products are
# exact integers, far below 2^53.
largest_remainders <- function(n, votes) {
  total <- sum(as.numeric(votes))
  stopifnot(n >= 0, n == 0 || total > 0)
  if (n == 0) return(integer(length(votes)))
  exact <- n * as.numeric(votes)
  out <- exact %/% total
  first <- order(-(exact %% total), -votes)[seq_len(n - sum(out))]
  out[first] <- out[first] + 1
  as.integer(out)
}

# Votes given only to a candidate in a single-member district, by list. `votes` is a matrix
# of the votes of the lists of the candidate (columns) in each municipality (rows), `only` has
# the votes for the candidate only in each municipality. Law 165/2017 (articles 58 and 77 of
# DPR 361/1957) shares them out in the whole district, in proportion to the votes of the lists
# there and by the largest remainders. The result has these totals by list and those of `only`
# by municipality, and each value is within one vote of the exact share.
share_candidate_votes <- function(votes, only) {
  stopifnot(nrow(votes) == length(only), !anyNA(votes), !anyNA(only), all(only >= 0))
  if (ncol(votes) == 1) return(matrix(as.integer(only)))
  by_list <- colSums(votes)
  if (sum(only) == 0) return(matrix(0L, nrow(votes), ncol(votes)))
  exact <- outer(as.numeric(only), by_list)
  out <- exact %/% sum(by_list)
  rest <- exact %% sum(by_list)
  left <- largest_remainders(sum(only), by_list) - colSums(out)
  missing <- only - rowSums(out)
  # One more vote to the lists furthest from their total, from the municipalities that miss most.
  for (i in order(-missing)) {
    first <- order(-left, -rest[i, ])[seq_len(missing[i])]
    out[i, first] <- out[i, first] + 1
    left[first] <- left[first] - 1
  }
  stopifnot(all(left == 0), all(rowSums(out) == only))
  storage.mode(out) <- "integer"
  out
}

# Contradictory counts ---------------------------------------------------------------
# Sets to NA the counts of a municipality that contradict the others, by the same rules in
# every election. `units` has one row by municipality of the source.
#   1. More votes for the lists than voters: voters and blank ballots are wrong.
#   2. Voters under 5% of the electors: only part of the results was recorded. The lowest
#      turnout that seems real is 6.3%, in Castelnuovo di Conza in 2025.
#   3. Voters but no vote for any list: the results were not recorded.
#   4. More valid votes than voters, or more votes for the lists than valid votes: the
#      valid votes, taken from the candidates, are wrong.
#   5. More valid votes and blank ballots than voters: the blank ballots are wrong.
# More voters than electors are kept, because they are not necessarily errors: some polling
# stations, such as those of hospitals, accept people registered elsewhere.
drop_contradictions <- function(units) {
  units[, rule := ""]
  apply_rule <- function(rows, number, cols) {
    units[rows, rule := paste0(rule, number)]
    units[rows, (cols) := NA]
  }
  before <- copy(units)
  apply_rule(units[, which(list_votes > voters)], 1, c("voters", "voters_male", "blank_ballots"))
  apply_rule(units[, which(voters < 0.05 * electors)], 2, c("voters", "voters_male", "blank_ballots", "valid_votes", "list_votes"))
  apply_rule(units[, which(voters > 0 & list_votes == 0)], 3, c("blank_ballots", "valid_votes", "list_votes"))
  apply_rule(units[, which(valid_votes > voters | list_votes > valid_votes)], 4, "valid_votes")
  apply_rule(units[, which(valid_votes + blank_ballots > voters)], 5, "blank_ballots")
  message("Contradictory counts set to missing, by rule (published values):")
  before[, rule := units$rule]
  print(before[rule != "", intersect(c("rule", "election", "year", "name", "electors", "voters", "blank_ballots", "valid_votes", "list_votes"), names(before)), with = FALSE],
        nrows = 200)
  units[, rule := NULL][]
}

# Regions ----------------------------------------------------------------------------
env <- new.env()
for (f in c("municipalities", "provinces", "regions", "municipality_crosswalk")) load(sprintf("data/%s.rda", f), envir = env)
mun <- as.data.table(env$municipalities)
prov <- as.data.table(env$provinces)
reg <- as.data.table(env$regions)
cw <- as.data.table(env$municipality_crosswalk)

# Letters only, without accents; J and I are the same letter in several names.
key <- function(x) {
  x <- toupper(stringi::stri_trans_general(enc2utf8(x), "Latin-ASCII"))
  gsub("J", "I", gsub("[^A-Z]", "", x))
}
reg[, region_key := substr(key(region_name), 1, 6)]
stopifnot(!anyDuplicated(reg$region_key))

# Names of the municipalities --------------------------------------------------------
# Current names, those of the register of changes since 1991 and two names used until 2025
# that are not in the register.
var_tmp <- file.path(tempdir(), "itapop_var")
var_file <- grep("\\.csv$", utils::unzip(file.path(raw_dir, "variazioni.zip"), exdir = var_tmp), value = TRUE)
var <- fread(var_file, sep = ";", encoding = "Latin-1", colClasses = "character", fill = TRUE, header = TRUE)
unlink(var_tmp, recursive = TRUE)
names_all <- rbind(
  var[, .(code = as.integer(.SD[[5]]), name = .SD[[6]])], var[, .(code = as.integer(.SD[[9]]), name = .SD[[10]])],
  mun[, .(code = municipality_code, name = municipality_name)], mun[, .(code = municipality_code, name = municipality_name_full)],
  data.table(code = c(6113L, 83100L), name = c("Murisengo", "Tripi"))
)
names_all <- names_all[!is.na(code) & nzchar(name)]
names_all <- unique(rbind(names_all, names_all[grepl("/", name), .(name = unlist(strsplit(name, "/"))), by = code]))
names_all <- unique(names_all[, .(code, name_key = key(name))])

# Municipality of the target configuration of each name, in the given years. Only the end
# of a code is known: `from_year` is 1991 for all of them.
names_in_years <- function(years) {
  lookup <- names_all[cw, on = "code", allow.cartesian = TRUE, nomatch = NULL]
  lookup <- rbindlist(lapply(years, function(y) {
    unique(lookup[to_year >= y, .(year = y, name_key, municipality_code)])
  }))
  lookup[mun, on = "municipality_code", `:=`(region_code = i.region_code, province_code = i.province_code)][]
}

# Names in the files that differ from the official ones, with the official name.
aliases <- c(
  "LIVO TN" = "Livo", "SAMONE TN" = "Samone", "CALLIANO TN" = "Calliano", "NOCERA TIRINESE" = "Nocera Terinese",
  "CERRETO DELLE LANGHE" = "Cerretto Langhe", "CERRETO LANGHE" = "Cerretto Langhe", "VIALE D'ASTI" = "Viale",
  "CERRINA" = "Cerrina Monferrato", "VALVERDE CT" = "Valverde", "Valverde di Catania" = "Valverde",
  "VALVERDE (LOMB)" = "Valverde", "PUEGNAGO SUL GARDA" = "Puegnago del Garda",
  "TORELLA DE' LOMBARDI" = "Torella dei Lombardi", "COSTA DI SERINA" = "Costa Serina",
  "AQUILA DI ARROSCIA" = "Aquila d'Arroscia", "COSIO DI ARROSCIA" = "Cosio d'Arroscia",
  "Monaciilioni" = "Monacilioni", "CASTRONUOVO DI SICILIA" = "Castronovo di Sicilia",
  "SERRA S. ABBONDIO" = "Serra Sant'Abbondio", "SANTA VITTORIA IN MATEMANO" = "Santa Vittoria in Matenano",
  "TRUGGIO" = "Triuggio", "SANTA TERESA DI GALLURA" = "Santa Teresa Gallura", "GONNASFANADIGA" = "Gonnosfanadiga",
  "SANTO STINO DI LIVENZA" = "San Stino di Livenza", "ZEME LOMELLINA" = "Zeme", "RO FERRARESE" = "Ro",
  "MONTICELLO" = "Monticello Brianza", "S+N JAN DI FASSA" = "San Giovanni di Fassa", "EMAR+SE" = "Emar\u00e8se",
  "F+NIS" = "F\u00e9nis", "VERR+S" = "Verr\u00e8s", "CASSANO ALLO IONIO" = "Cassano all'Ionio",
  "PAGANICO" = "Paganico Sabino", "ALBISOLA MARINA" = "Albissola Marina", "BORGHETTO SANTO S." = "Borghetto Santo Spirito",
  "CASTELVECCHIO DI R. B." = "Castelvecchio di Rocca Barbena"
)
# Municipalities that later moved to another region: Sappada and those of the Valmarecchia.
moved_region <- c(30189L, 99021:99027, 99030L, 99031L)
