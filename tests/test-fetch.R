fixture_text <- function() {
  paste(readLines(file.path("fixtures", "odds_sample.json"), warn = FALSE), collapse = "\n")
}
t0 <- as.POSIXct("2026-12-11 15:00:00", tz = "UTC")

# --- Parsing -----------------------------------------------------------------

test_that("parse_odds flattens to one row per outcome", {
  odds <- parse_odds(fixture_text())
  # pinnacle: 2 + 2 + 2, draftkings: 2 + 2; game2 has no books.
  expect_equal(nrow(odds), 10)
  expect_named(odds, c("game_id", "commence_time", "home_team", "away_team",
                       "book", "market", "last_update", "side", "point", "price"))
})

test_that("parse_odds keeps types and values right", {
  odds <- parse_odds(fixture_text())
  expect_s3_class(odds$commence_time, "POSIXct")
  expect_s3_class(odds$last_update, "POSIXct")
  expect_equal(attr(odds$commence_time, "tzone"), "UTC")

  ml <- odds[odds$book == "pinnacle" & odds$market == "h2h", ]
  expect_equal(ml$price, c(-150, 130))
  expect_true(all(is.na(ml$point)))

  dk_spread <- odds[odds$book == "draftkings" & odds$market == "spreads", ]
  expect_equal(dk_spread$point, c(-3.5, 3.5))

  tot <- odds[odds$market == "totals", ]
  expect_equal(tot$side, c("Over", "Under"))
  expect_equal(tot$last_update[1], as.POSIXct("2026-12-11 14:59:00", tz = "UTC"))
})

test_that("parse_odds handles an empty response", {
  odds <- parse_odds("[]")
  expect_equal(nrow(odds), 0)
  expect_named(odds, names(parse_odds(fixture_text())))
})

# --- Request -----------------------------------------------------------------

test_that("the request asks for every game, market and book in one call", {
  req <- build_odds_request("FAKEKEY", "americanfootball_nfl",
                            c("h2h", "spreads", "totals"),
                            c("pinnacle", "draftkings"))
  url <- utils::URLdecode(req$url)
  expect_match(url, "/v4/sports/americanfootball_nfl/odds", fixed = TRUE)
  expect_match(url, "markets=h2h,spreads,totals", fixed = TRUE)
  expect_match(url, "bookmakers=pinnacle,draftkings", fixed = TRUE)
  expect_match(url, "oddsFormat=american", fixed = TRUE)
  expect_match(url, "apiKey=FAKEKEY", fixed = TRUE)
})

test_that("odds_api_key reads the environment and fails clearly when unset", {
  withr::local_envvar(ODDS_API_KEY = "abc123")
  expect_equal(odds_api_key(), "abc123")
  withr::local_envvar(ODDS_API_KEY = "")
  expect_error(odds_api_key(), "ODDS_API_KEY")
})

# --- Cache -------------------------------------------------------------------

test_that("cache filenames round-trip their timestamp", {
  f <- cache_filename(t0)
  expect_equal(f, "odds_20261211T150000Z.json")
  expect_equal(cache_time(f), t0)
})

test_that("latest_cache_file picks the newest snapshot", {
  dir <- withr::local_tempdir()
  expect_true(is.na(latest_cache_file(dir)))
  for (m in c(0, 30, 10)) writeLines("[]", file.path(dir, cache_filename(t0 + m * 60)))
  expect_equal(basename(latest_cache_file(dir)), cache_filename(t0 + 30 * 60))
})

test_that("cache_is_fresh compares snapshot age with the limit", {
  f <- cache_filename(t0)
  expect_true(cache_is_fresh(f, now = t0 + 9 * 60, max_age_minutes = 10))
  expect_false(cache_is_fresh(f, now = t0 + 11 * 60, max_age_minutes = 10))
  expect_false(cache_is_fresh(NA_character_, now = t0, max_age_minutes = 10))
})

# --- fetch_odds --------------------------------------------------------------

test_that("fetch_odds uses a fresh cache and does not call the API", {
  dir <- withr::local_tempdir()
  writeLines(fixture_text(), file.path(dir, cache_filename(t0)))
  calls <- 0
  fake_perform <- function(req) { calls <<- calls + 1; "[]" }

  out <- fetch_odds(raw_dir = dir, now = t0 + 5 * 60, cache_minutes = 10,
                    perform = fake_perform, api_key = "FAKEKEY")
  expect_equal(calls, 0)
  expect_equal(out, fixture_text())
})

test_that("fetch_odds calls the API once and saves the raw response when stale", {
  dir <- withr::local_tempdir()
  writeLines("[]", file.path(dir, cache_filename(t0)))
  calls <- 0
  fake_perform <- function(req) { calls <<- calls + 1; fixture_text() }

  now <- t0 + 60 * 60
  out <- fetch_odds(raw_dir = dir, now = now, cache_minutes = 10,
                    perform = fake_perform, api_key = "FAKEKEY")
  expect_equal(calls, 1)
  expect_equal(out, fixture_text())
  saved <- file.path(dir, cache_filename(now))
  expect_true(file.exists(saved))
  expect_equal(paste(readLines(saved, warn = FALSE), collapse = "\n"), fixture_text())
})

test_that("saved snapshots never contain the API key", {
  dir <- withr::local_tempdir()
  fetch_odds(raw_dir = dir, now = t0, cache_minutes = 10,
             perform = function(req) fixture_text(), api_key = "SECRETKEY")
  contents <- unlist(lapply(list.files(dir, full.names = TRUE), readLines))
  expect_false(any(grepl("SECRETKEY", contents)))
})
