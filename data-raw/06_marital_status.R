# 06_marital_status.R ---------------------------------------------------------------
# Resident population on 1 January by municipality, sex, age and marital status,
# 2019-2026, from the POSAS files already used for the population. Writes
# data-raw/output/marital_status_YYYY.qs2, with one column per marital status.
#
# To protect confidentiality, ISTAT does not publish the three civil union classes
# in municipalities with fewer than 20,000 residents: it adds them to married,
# divorced and widowed. The same sums are made here for the other municipalities, so
# that the classes are the same everywhere and can be summed. The new municipality of Misiliscemi has no data before 2022: its rows are
# NA, its residents stay in Trapani, and both are marked in `before_split`.

source("data-raw/config.R")

statuses <- c("single", "married", "divorced", "widowed")
unions <- c("civil_union", "civil_union_dissolved", "civil_union_widowed")
crosswalk <- read_crosswalk()
fam <- split_families()

for (y in marital_years) {
  tmp <- file.path(tempdir(), "itapop_marital")
  unlink(tmp, recursive = TRUE)
  f <- utils::unzip(file.path(raw_dir, sprintf("posas_%d.zip", y)), exdir = tmp)
  stopifnot(length(f) == 1)
  # The last line of some files is a note, which fread drops with a warning.
  x <- suppressWarnings(fread(f, skip = 1, sep = ";", encoding = "UTF-8", colClasses = list(character = 1)))
  unlink(tmp, recursive = TRUE)
  # Codice comune, Comune, Eta, 7 male statuses, male total, 7 female statuses,
  # female total, total.
  stopifnot(ncol(x) == 20, identical(names(x)[c(4, 5, 11, 12, 13, 19)],
                                    c("Celibi", "Coniugati", "Totale maschi", "Nubili", "Coniugate", "Totale femmine")),
            all(startsWith(names(x)[6:8], c("Divorziati", "Vedovi", "Uniti civilmente"))),
            all(startsWith(names(x)[14:16], c("Divorziate", "Vedove", "Unite civilmente"))),
            all(grepl("scioglimento", names(x)[c(9, 17)])), all(grepl("decesso", names(x)[c(10, 18)])))
  one_sex <- function(first, sex) {
    out <- x[, c(1, 3, first:(first + 7)), with = FALSE]
    setnames(out, c("code", "age", statuses, unions, "total"))
    out[, sex := sex]
  }
  dt <- rbind(one_sex(4, "male"), one_sex(12, "female"))[age != 999]
  stopifnot(all(dt$age %in% 0:100), !anyDuplicated(dt, by = c("code", "sex", "age")))
  # The union classes are published for all ages and both sexes of a municipality,
  # or for none, according to its size.
  dt[, hidden := is.na(civil_union)]
  stopifnot(!anyNA(dt[, ..statuses]), dt[, all(is.na(civil_union_dissolved) == hidden & is.na(civil_union_widowed) == hidden)],
            dt[, .(size = sum(total), h = uniqueN(hidden), hidden = hidden[1]), by = code][, all(h == 1 & hidden == (size < 20000))])
  dt[hidden == TRUE, (unions) := 0L]
  dt[, `:=`(married = married + civil_union, divorced = divorced + civil_union_dissolved,
            widowed = widowed + civil_union_widowed)]
  dt[, (statuses) := lapply(.SD, as.integer), .SDcols = statuses]
  stopifnot(dt[, all(rowSums(.SD) == total), .SDcols = statuses])
  dt[crosswalk, on = "code", municipality_code := as.integer(i.target_code)]
  stopifnot(!anyNA(dt$municipality_code))
  dt <- dt[, lapply(.SD, sum), by = .(municipality_code, sex, age), .SDcols = statuses]
  dt <- dt[CJ(municipality_code = as.integer(sort(unique(crosswalk$target_code))), sex = c("female", "male"), age = 0:100),
           on = c("municipality_code", "sex", "age")]
  dt[, `:=`(year = y, sex = factor(sex, levels = c("female", "male")),
            before_split = municipality_code %in% fam[first > y, municipality_code])]
  stopifnot(dt[is.na(single), all(municipality_code %in% fam[first > y, new])])
  add_areas(dt, c("sex", "age", statuses, "before_split"))
  setkey(dt, municipality_code, sex, age)
  out <- file.path(out_dir, sprintf("marital_status_%d.qs2", y))
  qs_save(dt, out, compress_level = qs2_level, nthreads = qs2_threads)
  message(sprintf("%s  %.1f MB", out, file.size(out) / 2^20))
}
