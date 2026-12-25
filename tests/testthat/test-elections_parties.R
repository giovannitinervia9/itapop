# The functions of the data pipeline are not in the package: they are tested only from the
# source folder, where data-raw/ is present.
pipeline_functions <- function(names) {
  file <- test_path("..", "..", "data-raw", "elections", "functions.R")
  skip_if_not(file.exists(file), "data-raw/ is not available")
  env <- new.env()
  for (call in as.list(parse(file, encoding = "UTF-8"))) {
    if (is.call(call) && identical(call[[1]], as.name("<-")) && as.character(call[[2]])[1] %in% names) eval(call, env)
  }
  env
}

test_that("votes for a candidate only follow the largest remainders", {
  f <- pipeline_functions(c("largest_remainders", "share_candidate_votes"))
  # Exact shares: 5.0, 3.0 and 2.0; then 3.5, 2.1 and 1.4.
  expect_identical(f$largest_remainders(10, c(50, 30, 20)), c(5L, 3L, 2L))
  expect_identical(f$largest_remainders(7, c(50, 30, 20)), c(4L, 2L, 1L))
  expect_identical(f$largest_remainders(0, c(0, 0)), c(0L, 0L))
  expect_error(f$largest_remainders(3, c(0, 0)))
})

test_that("votes for a candidate only are exact by municipality and by list", {
  f <- pipeline_functions(c("largest_remainders", "share_candidate_votes"))
  # One list takes all the votes.
  expect_identical(f$share_candidate_votes(matrix(c(10L, 0L)), c(3L, 2L)), matrix(c(3L, 2L)))
  # The shares are those of the district, not of the municipality.
  votes <- rbind(c(100L, 0L), c(0L, 100L))
  expect_identical(f$share_candidate_votes(votes, c(10L, 0L)), rbind(c(5L, 5L), c(0L, 0L)))
  # Many small municipalities: small lists must not lose their votes to rounding.
  set.seed(1)
  votes <- cbind(rpois(200, 60), rpois(200, 25), rpois(200, 10), rpois(200, 2))
  only <- rpois(200, 2)
  out <- f$share_candidate_votes(votes, only)
  expect_identical(as.integer(rowSums(out)), only)
  expect_identical(as.integer(colSums(out)), f$largest_remainders(sum(only), colSums(votes)))
  expect_true(all(abs(out - outer(only, colSums(votes) / sum(votes))) < 1))
  expect_true(all(out >= 0))
  expect_error(f$share_candidate_votes(votes, only - 5L))
})

test_that("the parties follow the approved rules", {
  row <- function(year, area, list) {
    election_lists[election_lists$election == "regionali" & election_lists$year == year &
                     election_lists$area == area & election_lists$list == list, ]
  }
  expect_identical(parties$predecessors[parties$party == "FI"], "PDL")
  expect_identical(row(2018, "Lombardia", "FONTANA PRESIDENTE")$party, "FONTANA_PRESIDENTE")
  expect_identical(row(2023, "Lombardia", "LOMBARDIA IDEALE - FONTANA PRESIDENTE")$party, "FONTANA_PRESIDENTE")
  bolzano <- row(2018, "Bolzano", "L'ALTO ADIGE NEL CUORE FRATELLI D'ITALIA UNITI")
  expect_identical(bolzano$party, "FDI")
  expect_identical(bolzano$type, "led")
  expect_identical(bolzano$components, "FDI;L_ALTO_ADIGE_NEL_CUORE")
  # Codes without lists are not in the table of parties, unless other parties come from them.
  related <- unlist(strsplit(stats::na.omit(c(parties$predecessors, parties$split_from)), ";"))
  expect_true(all(parties$party %in% c(election_lists$party, related)))
})
