test_that("CLV is fair close minus implied probability of the price taken", {
  expect_equal(clv_value(0.55, 100), 0.05)
  expect_equal(clv_value(0.40, 150), 0)
  expect_equal(clv_value(c(0.5, 0.6), c(-110, 100)), c(0.5 - 0.5238095, 0.1), tolerance = 1e-6)
})

test_that("closing_snapshot picks the last snapshot before kickoff", {
  dir <- withr::local_tempdir()
  for (m in c(-300, -45, -10, 5)) writeLines("[]", file.path(dir, cache_filename(kickoff + m * 60)))
  files <- list.files(dir, full.names = TRUE)
  expect_equal(cache_time(closing_snapshot(files, kickoff, 60)), kickoff - 10 * 60)
})

test_that("closing_snapshot returns NA when the last snapshot is too early", {
  dir <- withr::local_tempdir()
  writeLines("[]", file.path(dir, cache_filename(kickoff - 120 * 60)))
  expect_true(is.na(closing_snapshot(list.files(dir, full.names = TRUE), kickoff, 60)))
  expect_true(is.na(closing_snapshot(character(), kickoff, 60)))
})

close_for <- function(log, snapshots, now = kickoff + 3600) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  for (s in snapshots) write_snapshot(dir, s$time, s$games)
  closing_lines(log, dir, sharp_book = "pinnacle", now = now, max_gap_minutes = 60)
}

test_that("closing_lines devigs the close the same way, worst case for our side", {
  log <- make_log(list("b1", "h2h", "Miami Dolphins", NA, 150, 10))
  out <- close_for(log, list(list(time = kickoff - 600, games = list(pin_game(h2h = c(-170, 150))))))
  p_dog <- american_to_implied(150); p_fav <- american_to_implied(-170)
  expect_equal(out$close_status, "ok")
  expect_equal(out$close_price, 150)
  expect_equal(out$close_fair_worst, worst_case_fair(p_dog, p_fav), tolerance = 1e-12)
  expect_equal(out$close_fair_mult, devig_multiplicative(p_dog, p_fav), tolerance = 1e-12)
  expect_equal(out$clv, out$close_fair_worst - p_dog, tolerance = 1e-12)
  expect_lt(out$clv, 0)   # we took +150 and it closed +150 with vig: negative CLV
})

test_that("a line that moved in our favour gives positive CLV", {
  log <- make_log(list("b1", "h2h", "Miami Dolphins", NA, 150, 10))
  out <- close_for(log, list(list(time = kickoff - 600, games = list(pin_game(h2h = c(-130, 110))))))
  expect_gt(out$clv, 0)
})

test_that("CLV uses the closing snapshot, not earlier or live ones", {
  log <- make_log(list("b1", "h2h", "Miami Dolphins", NA, 150, 10))
  out <- close_for(log, list(
    list(time = kickoff - 3000, games = list(pin_game(h2h = c(-300, 250)))),
    list(time = kickoff - 600,  games = list(pin_game(h2h = c(-130, 110)))),
    list(time = kickoff + 600,  games = list(pin_game(h2h = c(-1000, 700), commence = kickoff)))
  ))
  expect_equal(out$close_price, 110)
  expect_equal(out$close_snapshot_at, kickoff - 600)
})

test_that("a close on a different line number is never used", {
  log <- make_log(list("b1", "spreads", "Miami Dolphins", 3, -105, 10))
  out <- close_for(log, list(list(time = kickoff - 600,
                                  games = list(pin_game(spread = c(-3.5, -110, -110))))))
  expect_equal(out$close_status, "no_close_line")
  expect_true(is.na(out$clv))
})

test_that("a spread bet on the same number gets its close", {
  log <- make_log(list("b1", "spreads", "Miami Dolphins", 3, 105, 10))
  out <- close_for(log, list(list(time = kickoff - 600, games = list(pin_game()))))
  expect_equal(out$close_status, "ok")
  expect_equal(out$close_fair_worst, 0.5, tolerance = 1e-9)
})

test_that("no snapshot near kickoff gives no_snapshot", {
  log <- make_log(list("b1", "h2h", "Miami Dolphins", NA, 150, 10))
  out <- close_for(log, list(list(time = kickoff - 7200, games = list(pin_game()))))
  expect_equal(out$close_status, "no_snapshot")
  expect_true(is.na(out$clv))
})

test_that("bets on games that have not started are pending", {
  log <- make_log(list("b1", "h2h", "Miami Dolphins", NA, 150, 10))
  out <- close_for(log, list(list(time = kickoff - 600, games = list(pin_game()))),
                   now = kickoff - 300)
  expect_equal(out$close_status, "pending")
  expect_true(is.na(out$clv))
})

test_that("closing_lines returns one row per bet, in order", {
  log <- make_log(list(
    "b1", "h2h",     "Miami Dolphins", NA,   150,  10,
    "b2", "totals",  "Over",           47.5, -102, 10,
    "b3", "spreads", "Buffalo Bills",  -2.5, -110, 10
  ))
  out <- close_for(log, list(list(time = kickoff - 600, games = list(pin_game()))))
  expect_equal(out$bet_id, c("b1", "b2", "b3"))
  expect_equal(out$close_status, c("ok", "ok", "no_close_line"))
})

test_that("closing_lines handles an empty log", {
  out <- close_for(make_log(list()), list())
  expect_equal(nrow(out), 0)
  expect_true("clv" %in% names(out))
})
