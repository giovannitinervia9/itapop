# 01_read_sources.R
# Parses the raw ISTAT files into a single long table, keeping the original
# codes from each source without harmonization. Columns are year, source,
# code (six-character ISTAT code), citizenship, sex, age, and pop. Writes one
# file per year to data-raw/intermediate/sources_YYYY.qs2.

source("data-raw/config.R")

# Intercensal reconstruction (RIC), 2002-2019.
# Each municipality has its own CSV file with three citizenship blocks (all,
# foreign, and Italian), each split into three sex sub-blocks (total, males,
# and females). Rows cover ages 0 to 99, "100 e oltre", and "Totale". Columns
# correspond to the years 2002 to 2019.

read_ric_file <- function(path) {
  x <- readLines(path, encoding = "latin1", warn = FALSE)
  code <- sub('.*Comune: ([0-9]{6}) - .*', "\\1", x[1])
  if (!grepl("^[0-9]{6}$", code)) stop("Municipality code not found in ", path)

  cit_line <- grepl('^"(Tutte le cittadinanze|Cittadinanza straniera|Cittadinanza italiana)', x)
  sex_line <- grepl(";(Totale|Maschi|Femmine)$", x) & !grepl("^[0-9]", x)
  cit <- c("all", "foreign", "italian")[match(
    sub('^"(Tutte le cittadinanze|Cittadinanza straniera|Cittadinanza italiana).*', "\\1", x[cit_line]),
    c("Tutte le cittadinanze", "Cittadinanza straniera", "Cittadinanza italiana")
  )]
  sex <- c("total", "male", "female")[match(sub(".*;", "", x[sex_line]), c("Totale", "Maschi", "Femmine"))]

  cit_id <- cumsum(cit_line)
  sex_id <- cumsum(sex_line)
  years_line <- x[grep("/Anno;", x)[1]]
  years <- as.integer(strsplit(years_line, ";")[[1]][-1])

  is_row <- grepl("^([0-9]+|100 e oltre);", x)
  rows <- x[is_row]
  m <- do.call(rbind, strsplit(rows, ";", fixed = TRUE))
  if (ncol(m) != length(years) + 1) stop("Column count does not match the number of years in ", path)
  age <- as.integer(sub("100 e oltre", "100", m[, 1], fixed = TRUE))
  vals <- matrix(as.numeric(m[, -1]), ncol = length(years))

  dt <- data.table(
    code = code,
    citizenship = cit[cit_id[is_row]],
    sex = sex[sex_id[is_row]],
    age = age
  )
  dt <- cbind(dt, setNames(as.data.table(vals), as.character(years)))
  dt <- melt(dt, id.vars = c("code", "citizenship", "sex", "age"),
             variable.name = "year", value.name = "pop", variable.factor = FALSE)
  dt[, year := as.integer(year)]
  dt[]
}

ric_tmp <- file.path(tempdir(), "itapop_ric")
unlink(ric_tmp, recursive = TRUE)
utils::unzip(file.path(raw_dir, "ric_singolaarea_comuni.zip"), exdir = ric_tmp)
ric_files <- list.files(ric_tmp, pattern = "\\.csv$", full.names = TRUE)
message("Parsing ", length(ric_files), " RIC municipality files")
ric <- rbindlist(lapply(ric_files, read_ric_file))
unlink(ric_tmp, recursive = TRUE)

# Check that published totals match their parts for every municipality, year,
# and age: all equals italian plus foreign, and total equals male plus female.
chk_cit <- dcast(ric[sex != "total"], code + sex + age + year ~ citizenship, value.var = "pop")
stopifnot(chk_cit[all != italian + foreign, .N] == 0)
chk_sex <- dcast(ric[citizenship != "all"], code + citizenship + age + year ~ sex, value.var = "pop")
stopifnot(chk_sex[total != male + female, .N] == 0)

ric <- ric[citizenship != "all" & sex != "total"]
ric[, source := "RIC"]

# POSAS (total population) and STRASA (foreign population), 2019-2026.

read_istat_csv <- function(zipfile) {
  tmp <- file.path(tempdir(), "itapop_csv")
  unlink(tmp, recursive = TRUE)
  f <- utils::unzip(zipfile, exdir = tmp)
  f <- f[grepl("\\.csv$", f)]
  stopifnot(length(f) == 1)
  # The first line is a title and the second line holds the column names.
  dt <- fread(f, skip = 1, sep = ";", colClasses = list(character = "Codice comune"),
              encoding = "Latin-1", showProgress = FALSE)
  unlink(tmp, recursive = TRUE)
  setnames(dt, names(dt), enc2utf8(names(dt)))
  dt
}

pick <- function(dt, patterns) {
  nm <- names(dt)
  for (p in patterns) {
    hit <- grep(p, nm, ignore.case = TRUE, value = TRUE)
    if (length(hit) == 1) return(hit)
  }
  stop("Expected one column matching ", paste(patterns, collapse = " / "),
       "; found: ", paste(nm, collapse = ", "))
}

read_census_year <- function(y) {
  pos <- read_istat_csv(file.path(raw_dir, sprintf("posas_%d.zip", y)))
  str <- read_istat_csv(file.path(raw_dir, sprintf("strasa_%d.zip", y)))
  age_p <- pick(pos, "^Et")
  age_s <- pick(str, "^Et")
  pos <- pos[get(age_p) != 999, .(
    code = `Codice comune`, age = as.integer(get(age_p)),
    male = as.numeric(get(pick(pos, "^Totale maschi$"))),
    female = as.numeric(get(pick(pos, "^Totale femmine$")))
  )]
  str <- str[get(age_s) != 999, .(
    code = `Codice comune`, age = as.integer(get(age_s)),
    male_f = as.numeric(get(pick(str, c("^Maschi$", "^Totale maschi$")))),
    female_f = as.numeric(get(pick(str, c("^Femmine$", "^Totale femmine$"))))
  )]
  stopifnot(!anyDuplicated(pos, by = c("code", "age")), !anyDuplicated(str, by = c("code", "age")))
  bad <- fsetdiff(unique(str[, .(code)]), unique(pos[, .(code)]))
  if (nrow(bad)) stop("Year ", y, " has STRASA codes absent from POSAS: ", paste(bad$code, collapse = ", "))
  dt <- merge(pos, str, by = c("code", "age"), all.x = TRUE)
  dt[is.na(male_f), male_f := 0]
  dt[is.na(female_f), female_f := 0]
  neg <- dt[male < male_f | female < female_f]
  if (nrow(neg)) stop("Year ", y, " has foreign counts above total counts in ", nrow(neg), " rows")
  out <- rbind(
    dt[, .(code, age, citizenship = "italian", sex = "male", pop = male - male_f)],
    dt[, .(code, age, citizenship = "italian", sex = "female", pop = female - female_f)],
    dt[, .(code, age, citizenship = "foreign", sex = "male", pop = male_f)],
    dt[, .(code, age, citizenship = "foreign", sex = "female", pop = female_f)]
  )
  out[, `:=`(year = y, source = "POSAS")]
  out[]
}

census <- rbindlist(lapply(census_years, function(y) {
  message("Parsing POSAS and STRASA for ", y)
  read_census_year(y)
}))

sources <- rbind(ric, census, use.names = TRUE)
setcolorder(sources, c("year", "source", "code", "citizenship", "sex", "age", "pop"))
stopifnot(sources[is.na(pop) | pop < 0, .N] == 0, sources[, all(age %in% 0:100)])

unlink(file.path(int_dir, "sources*.qs2"))
for (y in sort(unique(sources$year))) {
  qs_save(sources[year == y], source_file(y), compress_level = 10L, nthreads = qs2_threads)
}
message("Saved ", uniqueN(sources$year), " files starting with ", source_file(min(sources$year)), " (", nrow(sources), " rows total)")
