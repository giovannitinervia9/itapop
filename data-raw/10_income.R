# 10_income.R -----------------------------------------------------------------------
# Income tax returns by municipality of residence, tax years 2002-2024, from the open
# data of the Ministry of Economy and Finance (MEF), Department of Finance. Writes:
#   data-raw/output/income_total.qs2   taxpayers, total income, taxable income and net tax,
#                                      each with the number of taxpayers who have it;
#   data-raw/output/income_class.qs2   taxpayers and total income by income class;
#   data-raw/output/income_source.qs2  taxpayers and income by source of income.
# Amounts are in current euros. Requires pkgload.
#
# To protect confidentiality, the source leaves blank the classes and sources with few
# taxpayers. A blank is NA; when municipalities are summed, `incomplete` marks the
# sums that leave out a blank. In 2009-2011 the source also leaves blank the zeros of
# the sources of income, which cannot be told apart from the hidden values.
#
# From 2023, when total income is published, the taxpayers and the income of the hidden
# classes are known as a whole: they are the category "undisclosed" of the income classes.

source("data-raw/config.R")
pkgload::load_all(".", quiet = TRUE)

classes <- c("0 or less" = "minore (o uguale )?(di|a) zero", "0-10000" = "da 0 a 10000", "10000-15000" = "da 10000 a 15000",
             "15000-26000" = "da 15000 a 26000", "26000-55000" = "da 26000 a 55000", "55000-75000" = "da 55000 a 75000",
             "75000-120000" = "da 75000 a 120000", "120000+" = "oltre 120000")
classes <- stats::setNames(paste("^reddito complessivo", classes), names(classes))
residual <- "undisclosed"  # Total income that belongs to no published class.
total_income_from <- 2023L # First year with total income.
# Until 2005 income from self-employment is split into sections E-IA and E-IB. In 2002
# and 2003 there is also a section E-II (about 100,000 taxpayers and 0.8 billion euros),
# left out because it is not published later.
sources <- c(employment = "^reddito da lavoro dipendente( e assimilati)? -", pension = "^reddito da pensione",
             self_employment = "^reddito da lavoro autonomo( sez.e-i[ab])?( \\(.*\\))? -",
             business_ordinary = "imprenditore .*ordinaria", business_simplified = "imprenditore .*semplificata",
             partnership = "^reddito da partecipazione", buildings = "^reddito da fabbricati")

# Turns "1234" and "" into numbers; any other text is an error.
to_number <- function(x) {
  stopifnot(all(grepl("^-?[0-9]*$", x)))
  as.numeric(fifelse(x == "", NA_character_, x))
}

# The class "0 or less" has two errors in the source: in 2006 and 2007 it was not
# published and is zero in every municipality, and in 2008 its amounts have no minus
# sign. The MEF report on 2008 gives -2.33 billion euros for this class.
fix_lowest_class <- function(x, y) {
  low <- x$category == "0 or less"
  if (y %in% 2006:2007) {
    stopifnot(x[low, all(n == 0 & a == 0)])
    x[low, `:=`(n = NA, a = NA, blank = TRUE)]
  }
  if (y == 2008) {
    stopifnot(x[low, all(a >= 0, na.rm = TRUE)])
    x[low, a := -a]
  }
  stopifnot(x[low, all(a <= 0, na.rm = TRUE)], x[!low, all(a >= 0, na.rm = TRUE)])
  x
}

read_year <- function(y) {
  tmp <- file.path(tempdir(), "itapop_income")
  unlink(tmp, recursive = TRUE)
  f <- grep("\\.csv$", utils::unzip(file.path(raw_dir, sprintf("income_%d.zip", y)), exdir = tmp), value = TRUE)
  stopifnot(length(f) == 1)
  x <- fread(f, sep = ";", encoding = "Latin-1", colClasses = "character", fill = TRUE, na.strings = NULL)
  unlink(tmp, recursive = TRUE)
  head <- tolower(gsub("[^ -~]+", " ", iconv(names(x), "latin1", "ASCII", sub = " ")))
  head <- trimws(gsub(" +", " ", head))
  code_col <- grep("^codice istat( comune)?$", head)
  stopifnot(length(code_col) == 1, all(x[[1]] == y))
  # Column pairs (number of taxpayers, amount) whose name matches `pattern`.
  pair <- function(pattern) {
    n <- grep(pattern, head[grepl("frequenza", head)], value = TRUE)
    a <- grep(pattern, head[grepl("ammontare", head)], value = TRUE)
    stopifnot(length(n) == length(a), length(n) %in% 1:2)
    parts <- lapply(seq_along(n), function(i) {
      p <- data.table(n = to_number(x[[match(n[i], head)]]), a = to_number(x[[match(a[i], head)]]))
      p[, blank := is.na(n) | is.na(a)]
      p[blank == TRUE, `:=`(n = NA, a = NA)]
      p
    })
    if (length(parts) == 1) return(parts[[1]])
    # Two sections: the sum is missing only when both are blank.
    both <- parts[[1]]$blank & parts[[2]]$blank
    data.table(n = fifelse(both, NA_real_, fcoalesce(parts[[1]]$n, 0) + fcoalesce(parts[[2]]$n, 0)),
               a = fifelse(both, NA_real_, fcoalesce(parts[[1]]$a, 0) + fcoalesce(parts[[2]]$a, 0)),
               blank = parts[[1]]$blank | parts[[2]]$blank)
  }
  id <- data.table(year = y, code = as.integer(x[[code_col]]), name = x[["Denominazione Comune"]])
  total <- data.table(id, taxpayers = to_number(x[[grep("^numero contribuenti", head)]]))
  patterns <- c(total_income = "^reddito complessivo -", taxable_income = "^reddito imponibile -", net_tax = "^imposta netta")
  stopifnot(any(grepl(patterns[["total_income"]], head)) == (y >= total_income_from))
  for (k in names(patterns)) {
    v <- if (k == "total_income" && y < total_income_from) list(a = NA_real_, n = NA_real_) else pair(patterns[[k]])
    set(total, j = c(k, paste0(k, "_taxpayers")), value = list(v$a, v$n))
  }
  long <- function(patterns) rbindlist(lapply(names(patterns), function(k) data.table(id, category = k, pair(patterns[[k]]))))
  class <- fix_lowest_class(long(classes), y)
  source <- long(sources)
  # A category that is zero everywhere was not published.
  stopifnot(rbind(class, source)[, any(n > 0, na.rm = TRUE) || all(blank), by = category]$V1)
  list(total = total, class = class, source = source)
}

years <- lapply(income_years, read_year)
data <- lapply(c(total = "total", class = "class", source = "source"), function(k) rbindlist(lapply(years, `[[`, k)))

# Codes ------------------------------------------------------------------------------
ids <- unique(data$total[, .(year, code, name)])
# Taxpayers without a valid municipality cannot be assigned to an area.
lost <- data$total[code == 0 | is.na(code), .(taxpayers = sum(taxpayers)), by = year]
message("Taxpayers without a municipality: ", paste(lost$year, lost$taxpayers, sep = ": ", collapse = ", "))
ids <- ids[!is.na(code) & code != 0]
to_target <- function(code, year) {
  suppressWarnings(harmonize_codes(data.frame(code = code, year = year), code = "code", year = "year"))$harmonized_code
}
ids[, municipality_code := to_target(code, year)]
# In 2007 and 2017 the municipalities of some Sardinian provinces have the codes of
# the year before.
ids[is.na(municipality_code) & year %in% c(2007, 2017), municipality_code := to_target(code, year - 1L)]
# Lonato has code 17566 until 2007, instead of 17092.
ids[is.na(municipality_code) & code == 17566 & name == "LONATO", municipality_code := 17092L]
stopifnot(!anyNA(ids$municipality_code))

# The first returns of the municipalities split off from others cover only some of their
# residents: until the first complete year they are counted in the municipality of
# origin, which for Mappano is Caselle Torinese, the largest one.
first_full <- data.table(new = c(15250L, 1316L, 81025L), parent = c(15027L, 1063L, 81021L), first = c(2006L, 2016L, 2021L))
for (i in seq_len(nrow(first_full))) {
  s <- first_full[i]
  ids[municipality_code == s$new & year < s$first, municipality_code := s$parent]
  stopifnot(setequal(ids[municipality_code == s$new, unique(year)], s$first:max(income_years)))
}
fam <- split_families()[, .(new, municipality_code)]
fam[first_full, on = "new", first := i.first]
targets <- as.integer(sort(unique(read_crosswalk()$target_code)))
stopifnot(ids[, all(municipality_code %in% targets)])

# Sums -------------------------------------------------------------------------------
sum_or_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)

finish <- function(dt, dims, values, grid, name) {
  dt <- dt[do.call(CJ, grid), on = names(grid)]
  # The residual category has no rows in the years without total income.
  if (name == "income_class") dt <- dt[income_class != residual | year >= total_income_from]
  dt[, before_split := FALSE]
  for (i in seq_len(nrow(fam))) {
    dt[municipality_code == fam$municipality_code[i] & year < fam$first[i], before_split := TRUE]
  }
  if ("incomplete" %in% names(dt)) {
    stopifnot(dt[is.na(incomplete), all(before_split & municipality_code %in% fam$new)])
    dt[is.na(incomplete), incomplete := FALSE]
  }
  counts <- grep("taxpayers$", values, value = TRUE)
  dt[, (counts) := lapply(.SD, as.integer), .SDcols = counts]
  add_areas(dt, c(dims, values, "before_split"))
  setkeyv(dt, c("year", "municipality_code", dims))
  out <- file.path(out_dir, paste0(name, ".qs2"))
  qs_save(dt, out, compress_level = qs2_level, nthreads = qs2_threads)
  message(sprintf("%s: %d rows, %.1f MB", out, nrow(dt), file.size(out) / 2^20))
}
areas <- list(year = as.integer(income_years), municipality_code = targets)

tot <- data$total[ids, on = c("year", "code", "name")]
items <- c("taxpayers", "total_income", "total_income_taxpayers", "taxable_income", "taxable_income_taxpayers",
           "net_tax", "net_tax_taxpayers")
tot <- tot[, lapply(.SD, sum_or_na), by = .(year, municipality_code), .SDcols = items]
finish(tot, character(), items, areas, "income_total")

# Total income minus the published classes, by municipality. In the source it is exactly
# zero where no class is hidden, and positive elsewhere. Nothing is missing from this
# category, so it is never incomplete.
add_residual <- function(x) {
  res <- x[year >= total_income_from, .(n = sum(taxpayers, na.rm = TRUE), a = sum(income, na.rm = TRUE), hidden = any(incomplete)),
           by = .(year, municipality_code)]
  res <- tot[year >= total_income_from][res, on = .(year, municipality_code)]
  res <- res[, .(year, municipality_code, category = residual, taxpayers = total_income_taxpayers - n, income = total_income - a,
                 incomplete = FALSE, hidden)]
  stopifnot(!anyNA(res), res[hidden == FALSE, all(taxpayers == 0 & income == 0)], res[hidden == TRUE, all(taxpayers > 0 & income > 0)])
  rbind(x, res[, !"hidden"])
}

for (k in c("class", "source")) {
  dim <- paste0("income_", k)
  x <- data[[k]][ids, on = c("year", "code", "name")]
  x <- x[, .(taxpayers = sum_or_na(n), income = sum_or_na(a), incomplete = any(blank)), by = .(year, municipality_code, category)]
  if (k == "class") x <- add_residual(x)
  lev <- if (k == "class") c(names(classes), residual) else names(sources)
  x[, category := factor(category, levels = lev, ordered = k == "class")]
  setnames(x, "category", dim)
  finish(x, dim, c("taxpayers", "income", "incomplete"),
         c(areas, stats::setNames(list(factor(lev, levels = lev, ordered = k == "class")), dim)), dim)
}
