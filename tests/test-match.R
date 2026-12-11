# --- Sharp fair prices ---------------------------------------------------------

test_that("sharp_fair devigs each two-way pair", {
  fair <- sharp_fair(make_odds(pinnacle_rows), "pinnacle", test_now, 5)
  expect_equal(nrow(fair), 6)
  bills <- fair[fair$market == "h2h" & fair$side == "Buffalo Bills", ]
  expect_equal(bills$fair_mult, 0.5798, tolerance = 1e-4)
  expect_equal(bills$fair_worst, 0.5798, tolerance = 1e-4)
  dogs <- fair[fair$market == "h2h" & fair$side == "Miami Dolphins", ]
  expect_equal(dogs$fair_worst, 0.4160, tolerance = 1e-4)
  # -110 / -110 pairs (spread pairs by opposite points, total by same point).
  expect_equal(fair$fair_worst[fair$market != "h2h"], rep(0.5, 4), tolerance = 1e-9)
})

test_that("sharp_fair drops markets whose sharp line is stale", {
  rows <- pinnacle_rows
  rows[c(23, 31)] <- 6   # spreads rows updated 6 minutes ago; limit is 5
  fair <- sharp_fair(make_odds(rows), "pinnacle", test_now, 5)
  expect_false("spreads" %in% fair$market)
  expect_true(all(c("h2h", "totals") %in% fair$market))
})

test_that("sharp_fair drops a market when one side is stale", {
  rows <- pinnacle_rows
  rows[23] <- 6          # only the Bills spread row is stale
  fair <- sharp_fair(make_odds(rows), "pinnacle", test_now, 5)
  expect_false("spreads" %in% fair$market)
})

test_that("sharp_fair drops a market with only one side", {
  rows <- pinnacle_rows[1:40]   # remove the Under row
  fair <- sharp_fair(make_odds(rows), "pinnacle", test_now, 5)
  expect_false("totals" %in% fair$market)
})

test_that("sharp_fair skips games that have started", {
  rows <- pinnacle_rows
  rows[seq(8, 48, by = 8)] <- -1   # kicked off an hour ago
  fair <- sharp_fair(make_odds(rows), "pinnacle", test_now, 5)
  expect_equal(nrow(fair), 0)
})

test_that("sharp_fair ignores other books", {
  odds <- make_odds(c(pinnacle_rows, list("g1", "draftkings", "h2h", "Buffalo Bills", NA, -140, 1, 48)))
  fair <- sharp_fair(odds, "pinnacle", test_now, 5)
  expect_equal(nrow(fair), 6)
})

# --- Matching and flagging ------------------------------------------------------

scan <- function(extra_rows, rows = pinnacle_rows) {
  find_bets(make_odds(c(rows, extra_rows)), sharp_book = "pinnacle",
            bet_books = c("draftkings", "fanduel"), now = test_now,
            max_stale_minutes = 5, min_ev = 0.02, bankroll = 1000,
            kelly_fraction = 0.25, max_fraction = 0.01)
}

test_that("a price that beats every devig method is flagged", {
  bets <- scan(list("g1", "draftkings", "h2h", "Miami Dolphins", NA, 150, 1, 48))
  expect_equal(nrow(bets), 1)
  expect_equal(bets$book, "draftkings")
  expect_equal(bets$ev, 0.04, tolerance = 1e-3)
  expect_equal(bets$stake, 6.67, tolerance = 0.01)
})

test_that("a price that is +EV under only some methods is NOT flagged", {
  # +144: EV 0.025 under multiplicative, but only 0.015 under power (worst case).
  bets <- scan(list("g1", "draftkings", "h2h", "Miami Dolphins", NA, 144, 1, 48))
  expect_equal(nrow(bets), 0)
})

test_that("EV equal to MIN_EV is not flagged (must be above)", {
  # fair 0.5 at decimal 2.04 is exactly EV 0.02; +104 is decimal 2.04.
  bets <- scan(list("g1", "draftkings", "totals", "Over", 47.5, 104, 1, 48))
  expect_equal(nrow(bets), 0)
})

test_that("prices on a different line number are never compared", {
  # Pinnacle has -3 / +3; DraftKings at -3.5 / +3.5 must not match.
  bets <- scan(list(
    "g1", "draftkings", "spreads", "Buffalo Bills",  -3.5, 150, 1, 48,
    "g1", "draftkings", "spreads", "Miami Dolphins",  3.5, 150, 1, 48,
    "g1", "draftkings", "totals",  "Over",           48.5, 150, 1, 48
  ))
  expect_equal(nrow(bets), 0)
})

test_that("a matching line on the same number is compared", {
  bets <- scan(list("g1", "fanduel", "spreads", "Miami Dolphins", 3, 115, 1, 48))
  expect_equal(nrow(bets), 1)
  expect_equal(bets$point, 3)
  expect_equal(bets$fair_worst, 0.5, tolerance = 1e-9)
})

test_that("no bet is flagged when the sharp line is missing", {
  bets <- scan(list("g2", "draftkings", "h2h", "Miami Dolphins", NA, 300, 1, 48))
  expect_equal(nrow(bets), 0)
})

test_that("books not in bet_books are ignored", {
  bets <- scan(list("g1", "betmgm", "h2h", "Miami Dolphins", NA, 200, 1, 48))
  expect_equal(nrow(bets), 0)
})

test_that("find_bets returns every column the log needs", {
  bets <- scan(list("g1", "draftkings", "h2h", "Miami Dolphins", NA, 150, 1, 48))
  expect_true(all(c("game_id", "commence_time", "home_team", "away_team", "market",
                    "side", "point", "book", "price", "fair_mult", "fair_add",
                    "fair_power", "fair_shin", "fair_worst", "ev", "stake",
                    "sharp_price") %in% names(bets)))
})

test_that("find_bets returns an empty table when nothing qualifies", {
  bets <- scan(list())
  expect_equal(nrow(bets), 0)
  expect_true("ev" %in% names(bets))
})
