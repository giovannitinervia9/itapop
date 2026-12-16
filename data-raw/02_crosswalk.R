# 02_crosswalk.R
# Builds the crosswalk mapping every municipality code found in the source
# files to the municipality that contains it in the target configuration (the
# municipalities in the last POSAS year).
#
# Links come from the ISTAT table of administrative changes since 1991. ES rows
# record suppressed municipalities, with the associated code giving the
# existing or newly created municipality they merged into. AP rows record
# municipalities moved to another province, with the associated code giving the
# new code. AQES rows describe the same mergers from the absorbing municipality
# side and serve only to cross-check ES rows. Territory transfers between
# existing municipalities (AQ and CE) cannot be harmonized from these counts
# and are written to data-raw/output/boundary_changes.csv. Municipalities
# formed by splitting part of an existing one (CECS and CS) are written to
# new_municipalities.csv.
#
# Writes data-raw/crosswalk.csv, which is tracked in version control for review.

source("data-raw/config.R")

sources <- read_sources()
source_codes <- unique(sources[, .(code, year)])[, .(first_year = min(year), last_year = max(year)), by = code]
target <- sort(unique(sources[year == target_year, code]))

# Official administrative changes.
var_tmp <- file.path(tempdir(), "itapop_var")
unlink(var_tmp, recursive = TRUE)
var_file <- utils::unzip(file.path(raw_dir, "variazioni.zip"), exdir = var_tmp)
var_file <- var_file[grepl("\\.csv$", var_file)]
var <- fread(var_file, sep = ";", encoding = "Latin-1", colClasses = "character",
             fill = TRUE, header = TRUE, quote = "\"")
unlink(var_tmp, recursive = TRUE)
setnames(var, 1:10, c("year", "type", "reg", "uts", "code", "name",
                      "reg_to", "uts_to", "code_to", "name_to"))
var <- var[grepl("^[0-9]{4}$", year), .(year = as.integer(year), type = trimws(type),
                                         code, name = trimws(name), code_to, name_to = trimws(name_to))]

# Keep only changes that can affect codes published in the sources. The oldest
# source code is valid on 1 January of its first year.
min_year <- min(source_codes$first_year)
ev <- var[year >= min_year]

edges <- unique(ev[type %in% c("ES", "AP") & nzchar(code_to), .(from = code, to = code_to, year, type)])

# When a suppression is reversed by re-creating the same municipality from the
# same parent (Baranzate, created in 2001, annulled in 2003, and re-created in
# 2004), the suppression is ignored: the code keeps mapping to the re-created
# municipality, which covers the same territory.
drop_undone <- function(e, changes) {
  recreated <- changes[type == "CS", .(from = code, to = code_to, cs_year = year)]
  undone <- e[recreated, on = .(from, to), nomatch = 0][cs_year > year, .(from, to, year)]
  if (nrow(undone)) {
    message("Suppressions reversed by re-creation: ", paste(unique(undone$from), collapse = ", "))
    e <- e[!undone, on = .(from, to, year)]
  }
  e
}

# Verify that every AQES row (absorber and absorbed pair) matches an ES row.
aqes <- ev[type == "AQES", .(from = code_to, to = code, year)]
missing_es <- aqes[!edges, on = .(from, to, year)]
if (nrow(missing_es)) {
  print(missing_es)
  stop("Found AQES rows with no matching ES row")
}
edges <- drop_undone(edges, ev)

dup <- edges[, .N, by = from][N > 1]
if (nrow(dup)) {
  print(edges[from %in% dup$from])
  stop("Found codes with more than one successor, making the crosswalk ambiguous")
}

# Follow chains of changes to the target configuration.
next_code <- setNames(edges$to, edges$from)
next_year <- setNames(edges$year, edges$from)

resolve <- function(code) {
  path <- code
  years <- integer()
  while (!(code %in% target)) {
    if (!(code %in% names(next_code))) return(list(target = NA_character_, path = paste(path, collapse = " > "), years = ""))
    years <- c(years, next_year[[code]])
    code <- next_code[[code]]
    if (code %in% path) stop("Detected a cycle in the crosswalk at code ", code)
    path <- c(path, code)
  }
  list(target = code, path = paste(path, collapse = " > "), years = paste(years, collapse = ","))
}

res <- rbindlist(lapply(source_codes$code, function(cd) as.data.table(resolve(cd))))
crosswalk <- cbind(source_codes, res)
setnames(crosswalk, c("code", "first_year", "last_year", "target_code", "path", "event_years"))

unresolved <- crosswalk[is.na(target_code)]
if (nrow(unresolved)) {
  print(unresolved)
  stop("Could not map ", nrow(unresolved), " source codes to the ", target_year, " configuration")
}

# Source codes should not appear in data published after the year they were retired.
crosswalk[, retired_in := vapply(strsplit(event_years, ","), function(x) if (length(x)) as.integer(x[1]) else NA_integer_, 1L)]
late <- crosswalk[!is.na(retired_in) & last_year > retired_in]
if (nrow(late)) {
  print(late)
  stop("Found codes published after the change that retired them")
}

setorder(crosswalk, target_code, code)
fwrite(crosswalk[, .(code, target_code, first_year, last_year, event_years, path)], "data-raw/crosswalk.csv")
message("Built crosswalk for ", nrow(crosswalk), " source codes to ", uniqueN(crosswalk$target_code),
        " target municipalities (", crosswalk[code != target_code, .N], " remapped)")

# Changes that harmonization cannot reverse.
# Territory transfers between two municipalities that both continue to exist.
boundary <- unique(ev[type %in% c("AQ", "CE") & year >= min_year,
                      .(year, type, code, name, code_to, name_to)])
fwrite(boundary, file.path(out_dir, "boundary_changes.csv"))

# Municipalities created by splitting territory off existing ones have no data
# before their first year.
new_mun <- ev[type == "CECS", .(year, parent_code = code, parent_name = name, new_code = code_to, new_name = name_to)]
fwrite(new_mun, file.path(out_dir, "new_municipalities.csv"))
message("Logged ", nrow(boundary), " territory transfer rows since ", min_year,
        " and ", uniqueN(new_mun$new_code), " split-off municipalities")

# Historical crosswalk shipped with `{itapop}`.
# Maps every municipality code used since 1991 to its municipality in the
# target configuration so external datasets can be harmonized. Some
# municipalities changed code and later went back to the old one (Torre de'
# Busi, Sardinian municipalities of Olbia-Tempio and Ogliastra), so changes
# are followed in order of time. A code observed in year y follows only changes
# taking effect in year y or later, matching POSAS where 1 January counts still
# carry the codes in force before that year's changes. A code stays usable up
# to the year of the change that retires it.

all_edges <- unique(var[type %in% c("ES", "AP") & nzchar(code_to), .(from = code, to = code_to, year)])
all_edges <- drop_undone(all_edges, var)
stopifnot(!anyDuplicated(all_edges, by = c("from", "year")))
first_var_year <- min(var$year)
hist_years <- first_var_year:target_year
hist_codes <- sort(unique(c(all_edges$from, all_edges$to, target)))

state <- CJ(code = hist_codes, ref_year = hist_years)
state[, `:=`(cur = code, cur_year = ref_year)]
setkey(all_edges, from, year)
repeat {
  # Earliest change for the current code taking effect in cur_year or later.
  nxt <- all_edges[state, on = .(from = cur, year = cur_year), roll = -Inf, .(to = x.to, eff = x.year)]
  moved <- !is.na(nxt$to)
  if (!any(moved)) break
  state[moved, `:=`(cur = nxt$to[moved], cur_year = nxt$eff[moved])]
}
# Years after a code was retired end on a code that is no longer in use; they
# are dropped. Every code must keep a single block of years starting in 1991,
# otherwise some chain of changes did not reach a target municipality.
state <- state[cur %in% target]
blocks <- state[, .(first = min(ref_year), n = .N, last = max(ref_year)), by = code]
if (!setequal(blocks$code, hist_codes) || blocks[first != first_var_year | n != last - first + 1, .N]) {
  print(blocks[first != first_var_year | n != last - first + 1])
  print(setdiff(hist_codes, blocks$code))
  stop("Some codes do not map to a target municipality in a single block of years")
}

# Merge consecutive years sharing the same target into validity intervals.
setorder(state, code, ref_year)
state[, run := rleid(cur), by = code]
municipality_crosswalk <- state[, .(from_year = min(ref_year), to_year = max(ref_year)), by = .(istat_code = code, run, target = cur)]
municipality_crosswalk <- municipality_crosswalk[, .(
  code = as.integer(istat_code), istat_code, from_year, to_year, municipality_code = as.integer(target)
)]

# Verify agreement with the build crosswalk for every source code in every
# published year.
chk <- unique(sources[, .(code, year)])[crosswalk[, .(code, target_code)], on = "code"]
chk[municipality_crosswalk, on = .(code = istat_code, year >= from_year, year <= to_year), hist_target := i.municipality_code]
bad <- chk[is.na(hist_target) | hist_target != as.integer(target_code)]
if (nrow(bad)) {
  print(bad)
  stop("Historical crosswalk does not match the build crosswalk")
}
overlap <- municipality_crosswalk[order(code, from_year)][, .(bad = any(from_year <= shift(to_year), na.rm = TRUE)), by = code]
stopifnot(!any(overlap$bad))

# Codes of the new Sardinian provinces (112 to 119). ISTAT SITUAS uses them from
# 1 January 2026, but POSAS 2026 and the register of administrative changes
# still use the previous codes, so they do not appear above. Each new code maps
# to the same municipality as its previous code. Like every other code,
# from_year is the first year of the register, so years before 2026 are not checked.
sardinia <- situas_code_map()[PRO_COM != municipality_code]
stopifnot(nrow(sardinia) == 377L, all(sardinia$municipality_code %in% as.integer(target)),
          all(sardinia$PRO_COM %/% 1000L %in% 112:119),
          !any(sardinia$PRO_COM %in% municipality_crosswalk$code))
municipality_crosswalk <- rbind(municipality_crosswalk, sardinia[, .(
  code = PRO_COM, istat_code = PRO_COM_T, from_year = first_var_year, to_year = target_year,
  municipality_code = municipality_code
)])
setorder(municipality_crosswalk, code, from_year)
message("Added ", nrow(sardinia), " Sardinian codes used by ISTAT SITUAS from 1 January ", target_year)

municipality_crosswalk <- as.data.frame(municipality_crosswalk)
save(municipality_crosswalk, file = "data/municipality_crosswalk.rda", compress = "xz")
message("Saved municipality_crosswalk with ", nrow(municipality_crosswalk), " rows and ",
        length(unique(municipality_crosswalk$code)), " codes covering ", first_var_year, "-", target_year)
