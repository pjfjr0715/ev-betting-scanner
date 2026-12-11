test_that("parse_scores keeps completed games with numeric scores", {
  s <- parse_scores(scores_json(24, 17))
  expect_equal(s$home_score, 24)
  expect_equal(s$away_score, 17)
  expect_equal(nrow(parse_scores(scores_json(NA, NA, completed = FALSE))), 0)
  expect_equal(nrow(parse_scores(scores_json(10, 7, completed = FALSE))), 0)
  expect_equal(nrow(parse_scores("[]")), 0)
})

grade1 <- function(market, side, line, home, away) {
  grade_bet(market, side, line, "Buffalo Bills", "Miami Dolphins", home, away)
}

test_that("moneylines grade win, loss and tie as push", {
  expect_equal(grade1("h2h", "Buffalo Bills", NA, 24, 17), "win")
  expect_equal(grade1("h2h", "Miami Dolphins", NA, 24, 17), "loss")
  expect_equal(grade1("h2h", "Miami Dolphins", NA, 20, 20), "push")
})

test_that("spreads grade against the line from the side's point of view", {
  expect_equal(grade1("spreads", "Miami Dolphins", 3, 20, 17), "push")   # lose by 3
  expect_equal(grade1("spreads", "Miami Dolphins", 3, 19, 17), "win")    # lose by 2
  expect_equal(grade1("spreads", "Miami Dolphins", 3, 21, 17), "loss")   # lose by 4
  expect_equal(grade1("spreads", "Buffalo Bills", -3, 21, 17), "win")    # win by 4
  expect_equal(grade1("spreads", "Buffalo Bills", -3.5, 20, 17), "loss") # win by 3
})

test_that("totals grade over, under and push", {
  expect_equal(grade1("totals", "Over", 47.5, 28, 20), "win")
  expect_equal(grade1("totals", "Under", 47.5, 28, 20), "loss")
  expect_equal(grade1("totals", "Under", 47.5, 24, 20), "win")
  expect_equal(grade1("totals", "Over", 48, 28, 20), "push")
})

test_that("grade_bet is vectorised and NA without a score", {
  expect_equal(grade_bet(c("h2h", "totals"), c("Buffalo Bills", "Over"), c(NA, 40),
                         "Buffalo Bills", "Miami Dolphins", c(24, NA), c(17, NA)),
               c("win", NA))
})

test_that("profit pays decimal odds on a win, loses the stake on a loss", {
  expect_equal(bet_profit(c("win", "loss", "push", NA), stake = 10, price = 150),
               c(15, -10, 0, NA))
  expect_equal(bet_profit("win", 11, -110), 10)
})

test_that("needs_scores only when a finished-looking game lacks a score", {
  now <- kickoff + 5 * 3600
  log <- make_log(list("b1", "h2h", "Miami Dolphins", NA, 150, 10))
  no_scores <- parse_scores("[]")
  ns <- function(log, scores, now) needs_scores(log, scores, now, after_hours = 4, days_from = 3)
  expect_true(ns(log, no_scores, now))
  expect_false(ns(log, parse_scores(scores_json(24, 17)), now))
  expect_false(ns(log, no_scores, kickoff + 2 * 3600))  # too soon
  expect_false(ns(log, no_scores, kickoff + 4 * 86400)) # past API window
  expect_false(ns(make_log(list()), no_scores, now))
})

test_that("fetch_scores calls the API once, saves the response, and caches", {
  dir <- withr::local_tempdir()
  calls <- 0
  fake <- function(req) { calls <<- calls + 1; as.character(scores_json(24, 17)) }
  t <- kickoff + 5 * 3600
  fetch_scores(raw_dir = dir, now = t, cache_minutes = 10, perform = fake, api_key = "K")
  fetch_scores(raw_dir = dir, now = t + 60, cache_minutes = 10, perform = fake, api_key = "K")
  expect_equal(calls, 1)
  expect_true(file.exists(file.path(dir, cache_filename(t, "scores"))))
})

test_that("score files are never mistaken for odds snapshots", {
  dir <- withr::local_tempdir()
  writeLines("[]", file.path(dir, cache_filename(kickoff, "odds")))
  writeLines("[]", file.path(dir, cache_filename(kickoff + 60, "scores")))
  expect_equal(basename(latest_cache_file(dir)), cache_filename(kickoff, "odds"))
  expect_equal(basename(latest_cache_file(dir, "scores")), cache_filename(kickoff + 60, "scores"))
})

test_that("the scores request asks for completed games from recent days", {
  url <- utils::URLdecode(build_scores_request("K", "americanfootball_nfl", 3)$url)
  expect_match(url, "/v4/sports/americanfootball_nfl/scores", fixed = TRUE)
  expect_match(url, "daysFrom=3", fixed = TRUE)
})

test_that("load_scores combines every saved scores file", {
  dir <- withr::local_tempdir()
  writeLines(scores_json(24, 17, id = "g1"), file.path(dir, cache_filename(kickoff, "scores")))
  writeLines(scores_json(10, 13, id = "g2"), file.path(dir, cache_filename(kickoff + 60, "scores")))
  writeLines(scores_json(24, 17, id = "g1"), file.path(dir, cache_filename(kickoff + 120, "scores")))
  s <- load_scores(dir)
  expect_equal(sort(s$game_id), c("g1", "g2"))
})

# --- Outcomes: closes + results together -------------------------------------

test_that("update_outcomes writes CLV, result and profit per bet", {
  dir <- withr::local_tempdir()
  write_snapshot(dir, kickoff - 600, list(pin_game(h2h = c(-130, 110))))
  writeLines(scores_json(20, 23), file.path(dir, cache_filename(kickoff + 4 * 3600, "scores")))
  log <- make_log(list(
    "b1", "h2h",     "Miami Dolphins", NA, 150, 10,
    "b2", "spreads", "Buffalo Bills",  -3, 105, 5
  ))
  path <- file.path(dir, "outcomes.csv")
  out <- update_outcomes(log, raw_dir = dir, path = path, now = kickoff + 5 * 3600,
                         sharp_book = "pinnacle", max_gap_minutes = 60)
  expect_equal(out$result, c("win", "loss"))
  expect_equal(out$profit, c(15, -5))
  expect_gt(out$clv[1], 0)
  expect_true(file.exists(path))
  back <- read_outcomes(path)
  expect_equal(back$bet_id, c("b1", "b2"))
  expect_equal(back$clv, out$clv, tolerance = 1e-12)
})
