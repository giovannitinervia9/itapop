test_that("shares and turnout are NA, not NaN, when the total is zero", {
  votes <- fake_votes()
  votes[municipality_code == 63049L, votes := 0L]
  turnout <- fake_turnout()
  turnout[municipality_code == 63049L, `:=`(electors = 0L, voters = 0L)]
  local_fake_cache(other = list(election_votes_regionali.qs2 = votes, election_turnout_regionali.qs2 = turnout))
  mun <- get_itapop(eligendo_elections("regionali"), 2023)
  expect_identical(mun$votes[mun$municipality_code == 63049L], 0L)
  expect_identical(mun$vote_share[mun$municipality_code == 63049L], NA_real_)
  expect_false(any(is.nan(mun$vote_share)))
  mun <- get_itapop(eligendo_elections("regionali", by = NULL), 2023)
  expect_equal(mun$turnout, c(60, NA, NA))
  expect_false(any(is.nan(mun$turnout)))
})

test_that("party tables use NA for missing codes and have clean names", {
  text <- c(as.list(parties), as.list(election_lists[-1]))
  expect_false(any(vapply(text, function(x) any(x %in% ""), logical(1))))
  expect_false(any(vapply(text, function(x) any(grepl("[\u0080-\u009f]", x)), logical(1))))
  expect_true("LEGA NORD-BASTA \u20acURO" %in% election_lists$list)
  codes <- unlist(strsplit(stats::na.omit(c(parties$predecessors, parties$split_from)), ";"))
  expect_true(all(codes %in% parties$party))
})

test_that("election_lists can be joined to the votes", {
  expect_identical(anyDuplicated(election_lists[c("election", "year", "area", "list")]), 0L)
  lists <- unique(election_lists[names(election_lists) != "area"])
  expect_identical(anyDuplicated(lists[c("election", "year", "party", "list")]), 0L)
})

test_that("recurring candidate lists have one code", {
  code <- function(year, area, list) {
    election_lists$party[election_lists$election == "regionali" & election_lists$year == year &
                           election_lists$area == area & election_lists$list == list]
  }
  expect_identical(code(2015, "Veneto", "ZAIA"), code(2020, "Veneto", "ZAIA PRESIDENTE"))
  expect_identical(code(2014, "Piemonte", "CHIAMPARINO PER IL PIEMONTE"), code(2019, "Piemonte", "CHIAMPARINO PER IL PIEMONTE DEL S\u00cc"))
  expect_identical(code(2020, "Calabria", "TESORO CALABRIA CARLO TANSI PRESIDENTE"), code(2021, "Calabria", "TESORO CALABRIA"))
  expect_identical(code(2020, "Calabria", "DEMOCRATICI PROGRESSISTI CALABRIA"), code(2025, "Calabria", "DEMOCRATICI PROGRESSISTI"))
})

test_that("components belong to the election of the list", {
  mpa <- election_lists[grepl("MPA", election_lists$components) & election_lists$party == "LEGA", ]
  expect_identical(unique(mpa$year), 2006L)
  expect_true(all(is.na(election_lists$components[election_lists$type %in% c("party", "local")])))
})
