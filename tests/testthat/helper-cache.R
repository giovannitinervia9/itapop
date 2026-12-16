# Puts small fake data files for `years` in a temporary cache, so the tests
# never touch the network. Two municipalities: Milano (15146) and Baranzate
# (15250); before 2004 both are marked as estimated, as in the real data.
local_fake_cache <- function(years = integer(), env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(R_USER_CACHE_DIR = root, .local_envir = env)
  dir <- tools::R_user_dir("itapop", which = "cache")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  for (y in years) qs2::qs_save(fake_year(y), file.path(dir, sprintf("respop_%d.qs2", y)))
  dir
}

fake_year <- function(y) {
  g <- expand.grid(age = 0:100, sex = c("female", "male"), citizenship = c("italian", "foreign"),
                   municipality_code = c(15146L, 15250L), stringsAsFactors = FALSE)
  # Values differ by municipality, citizenship, sex and age, so that a dimension
  # dropped by mistake or a mean taken instead of a sum changes the results.
  pop <- ifelse(g$municipality_code == 15146L, 100L, 10L) - ifelse(g$citizenship == "foreign", 5L, 0L) +
    ifelse(g$sex == "male", 2L, 0L) + g$age %% 7L
  avg <- if (y == 2026) rep(NA_real_, length(pop)) else pop + 0.5
  data.table::data.table(
    year = as.integer(y), region_code = 3L, province_code = 215L,
    municipality_code = g$municipality_code,
    citizenship = factor(g$citizenship, levels = c("italian", "foreign")),
    sex = factor(g$sex, levels = c("female", "male")),
    age = as.integer(g$age),
    resident_population_jan_1 = as.integer(pop),
    average_population = avg,
    estimated = y < 2004
  )
}
