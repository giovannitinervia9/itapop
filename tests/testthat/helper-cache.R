# Puts small fake data files for `years` in a temporary cache, so the tests
# never touch the network. Two municipalities: Milano (15146) and Baranzate
# (15250); before 2004 both are marked as estimated, as in the real data. With
# `napoli = TRUE` a third municipality, Napoli (63049), is added in another
# province and region.
local_fake_cache <- function(years = integer(), napoli = FALSE, env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(R_USER_CACHE_DIR = root, .local_envir = env)
  dir <- tools::R_user_dir("itapop", which = "cache")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  for (y in years) qs2::qs_save(fake_year(y, napoli), file.path(dir, sprintf("respop_%d.qs2", y)))
  dir
}

fake_year <- function(y, napoli = FALSE) {
  codes <- c(15146L, 15250L, if (napoli) 63049L)
  g <- expand.grid(age = 0:100, sex = c("female", "male"), citizenship = c("italian", "foreign"),
                   municipality_code = codes, stringsAsFactors = FALSE)
  # Values differ by municipality, citizenship, sex and age, so that a dimension
  # dropped by mistake or a mean taken instead of a sum changes the results.
  base <- c(`15146` = 100L, `15250` = 10L, `63049` = 50L)
  pop <- unname(base[as.character(g$municipality_code)]) - ifelse(g$citizenship == "foreign", 5L, 0L) +
    ifelse(g$sex == "male", 2L, 0L) + g$age %% 7L
  avg <- if (y == 2026) rep(NA_real_, length(pop)) else pop + 0.5
  data.table::data.table(
    year = as.integer(y),
    region_code = ifelse(g$municipality_code == 63049L, 15L, 3L),
    province_code = ifelse(g$municipality_code == 63049L, 263L, 215L),
    municipality_code = g$municipality_code,
    citizenship = factor(g$citizenship, levels = c("italian", "foreign")),
    sex = factor(g$sex, levels = c("female", "male")),
    age = as.integer(g$age),
    resident_population_jan_1 = as.integer(pop),
    average_population = avg,
    estimated = y < 2004 & g$municipality_code != 63049L
  )
}
