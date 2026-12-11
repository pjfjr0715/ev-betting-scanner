flagged <- function(dog_price = 150) {
  odds <- make_odds(c(pinnacle_rows, list(
    "g1", "draftkings", "h2h",     "Miami Dolphins", NA, dog_price, 1, 48,
    "g1", "fanduel",    "spreads", "Miami Dolphins",  3, 115,       1, 48
  )))
  find_bets(odds, sharp_book = "pinnacle", bet_books = c("draftkings", "fanduel"),
            now = test_now, max_stale_minutes = 5, min_ev = 0.02, bankroll = 1000,
            kelly_fraction = 0.25, max_fraction = 0.01)
}

test_that("format_bet_log has the SPEC columns in a fixed order", {
  log <- format_bet_log(flagged(), test_now)
  expect_named(log, bet_log_columns())
  expect_true(all(c("logged_at", "game", "market", "side", "line", "book", "price",
                    "fair_mult", "fair_add", "fair_power", "fair_shin",
                    "fair_worst", "ev", "stake") %in% names(log)))
  expect_equal(log$game[1], "Miami Dolphins @ Buffalo Bills")
  expect_true(all(log$logged_at == test_now))
})

test_that("bet_id is the same for the same bet and differs when the price moves", {
  a <- format_bet_log(flagged(150), test_now)
  b <- format_bet_log(flagged(150), test_now + 3600)
  c <- format_bet_log(flagged(160), test_now)
  expect_equal(a$bet_id, b$bet_id)
  expect_false(a$bet_id[a$market == "h2h"] == c$bet_id[c$market == "h2h"])
  expect_equal(anyDuplicated(a$bet_id), 0)
})

test_that("log_bets creates the file and writes every flagged bet", {
  path <- file.path(withr::local_tempdir(), "data", "bets.csv")
  n <- log_bets(flagged(), path, now = test_now)
  expect_equal(n, 2)
  expect_true(file.exists(path))
  expect_equal(nrow(read_bet_log(path)), 2)
})

test_that("log_bets does not log the same bet twice", {
  path <- file.path(withr::local_tempdir(), "bets.csv")
  log_bets(flagged(), path, now = test_now)
  n <- log_bets(flagged(), path, now = test_now + 600)
  expect_equal(n, 0)
  log <- read_bet_log(path)
  expect_equal(nrow(log), 2)
  expect_true(all(log$logged_at == test_now))   # first sighting is kept
})

test_that("log_bets appends a new row when the price changes", {
  path <- file.path(withr::local_tempdir(), "bets.csv")
  log_bets(flagged(150), path, now = test_now)
  n <- log_bets(flagged(160), path, now = test_now + 600)
  expect_equal(n, 1)
  expect_equal(nrow(read_bet_log(path)), 3)
})

test_that("log_bets never rewrites existing rows", {
  path <- file.path(withr::local_tempdir(), "bets.csv")
  log_bets(flagged(150), path, now = test_now)
  before <- readLines(path)
  log_bets(flagged(160), path, now = test_now + 600)
  after <- readLines(path)
  expect_equal(after[seq_along(before)], before)
})

test_that("log_bets with no bets writes nothing", {
  path <- file.path(withr::local_tempdir(), "bets.csv")
  expect_equal(log_bets(flagged()[0, ], path, now = test_now), 0)
  expect_false(file.exists(path))
})

test_that("the log round-trips with correct types", {
  path <- file.path(withr::local_tempdir(), "bets.csv")
  bets <- flagged()
  log_bets(bets, path, now = test_now)
  log <- read_bet_log(path)
  expect_s3_class(log$logged_at, "POSIXct")
  expect_equal(log$commence_time[1], test_now + 48 * 3600)
  expect_true(is.na(log$line[log$market == "h2h"]))
  expect_equal(log$line[log$market == "spreads"], 3)
  expect_equal(log$fair_worst, bets$fair_worst, tolerance = 1e-12)
  expect_equal(log$ev, bets$ev, tolerance = 1e-12)
})

test_that("read_bet_log returns an empty typed table when there is no file", {
  log <- read_bet_log(file.path(withr::local_tempdir(), "none.csv"))
  expect_equal(nrow(log), 0)
  expect_named(log, bet_log_columns())
})
