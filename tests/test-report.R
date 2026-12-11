utc <- function(x) as.POSIXct(x, tz = "UTC")

test_that("NFL weeks run Tuesday to Monday in US Eastern time", {
  thu  <- utc("2026-12-11 01:15:00")  # Thu 10 Dec, 8:15pm ET
  sun  <- utc("2026-12-13 18:00:00")  # Sun 13 Dec
  mon  <- utc("2026-12-15 01:15:00")  # Mon 14 Dec, 8:15pm ET (Tuesday in UTC!)
  next_thu <- utc("2026-12-18 01:15:00")
  nfl <- "americanfootball_nfl"
  expect_equal(week_start(c(thu, sun, mon), nfl), rep(as.Date("2026-12-08"), 3))
  expect_equal(week_start(next_thu, nfl), as.Date("2026-12-15"))
})

test_that("other sports use Monday-Sunday weeks in US Eastern time", {
  sun_late <- utc("2026-12-14 03:30:00")  # Sun 13 Dec, 10:30pm ET (Monday in UTC!)
  mon      <- utc("2026-12-15 00:00:00")  # Mon 14 Dec, 7pm ET
  nba <- "basketball_nba"
  expect_equal(week_start(sun_late, nba), as.Date("2026-12-07"))
  expect_equal(week_start(mon, nba), as.Date("2026-12-14"))
})

test_that("sport_label gives a short name for chart titles", {
  expect_equal(sport_label("basketball_nba"), "NBA")
  expect_equal(sport_label("americanfootball_nfl"), "NFL")
})

report_log <- function() {
  tibble::tibble(
    bet_id = c("a", "b", "c", "d"),
    logged_at = utc("2026-12-11 15:00:00"),
    commence_time = utc(c("2026-12-13 18:00:00", "2026-12-13 21:25:00",
                          "2026-12-15 01:15:00", "2026-12-20 18:00:00")),
    ev = c(0.03, 0.05, 0.04, 0.06),
    stake = 10
  )
}
report_outcomes <- function() {
  tibble::tibble(
    bet_id = c("d", "c", "b", "a"),   # order differs from the log on purpose
    clv    = c(0.03, NA, -0.01, 0.02),
    result = c("push", NA, "loss", "win"),
    profit = c(0, NA, -10, 15)
  )
}

test_that("weekly_summary computes the SPEC metrics per week", {
  s <- weekly_summary(report_data(report_log(), report_outcomes(), "americanfootball_nfl"))
  expect_equal(s$week, c("2026-12-08", "2026-12-15", "Total"))
  wk1 <- s[1, ]
  expect_equal(wk1$bets, 3)
  expect_equal(wk1$avg_ev, 0.04)
  expect_equal(wk1$bets_with_clv, 2)        # bet c has no close yet
  expect_equal(wk1$avg_clv, 0.005)
  expect_equal(wk1$pct_pos_clv, 0.5)
  expect_equal(wk1$graded, 2)
  expect_equal(wk1$profit, 5)
})

test_that("weekly_summary total row covers every bet", {
  tot <- weekly_summary(report_data(report_log(), report_outcomes(), "americanfootball_nfl"))
  tot <- tot[tot$week == "Total", ]
  expect_equal(tot$bets, 4)
  expect_equal(tot$avg_ev, 0.045)
  expect_equal(tot$bets_with_clv, 3)
  expect_equal(tot$avg_clv, 0.04 / 3)
  expect_equal(tot$pct_pos_clv, 2 / 3)
  expect_equal(tot$graded, 3)
  expect_equal(tot$profit, 5)
})

test_that("report_data keeps bets without an outcome row", {
  d <- report_data(report_log(), report_outcomes()[1:2, ], "americanfootball_nfl")
  expect_equal(nrow(d), 4)
  expect_true(all(is.na(d$clv[d$bet_id %in% c("a", "b")])))
})

test_that("cumulative_clv orders by kickoff and skips bets without CLV", {
  cum <- cumulative_clv(report_data(report_log(), report_outcomes(), "americanfootball_nfl"))
  expect_equal(cum$bet_id, c("a", "b", "d"))
  expect_equal(cum$bet_number, 1:3)
  expect_equal(cum$cum_clv, c(0.02, 0.01, 0.04))
})

test_that("the CLV chart is a ggplot of the cumulative series", {
  p <- plot_cumulative_clv(cumulative_clv(report_data(report_log(), report_outcomes(), "americanfootball_nfl")))
  expect_s3_class(p, "ggplot")
})

test_that("write_report saves the summary table and the chart", {
  dir <- withr::local_tempdir()
  s <- write_report(report_log(), report_outcomes(), dir, "americanfootball_nfl")
  expect_true(file.exists(file.path(dir, "weekly_summary.csv")))
  expect_true(file.exists(file.path(dir, "cumulative_clv.png")))
  back <- readr::read_csv(file.path(dir, "weekly_summary.csv"), show_col_types = FALSE)
  expect_equal(back$bets, s$bets)
})

test_that("write_report with no CLV yet writes the table but no chart", {
  dir <- withr::local_tempdir()
  out <- report_outcomes(); out$clv <- NA_real_
  write_report(report_log(), out, dir, "americanfootball_nfl")
  expect_true(file.exists(file.path(dir, "weekly_summary.csv")))
  expect_false(file.exists(file.path(dir, "cumulative_clv.png")))
})

test_that("an empty log gives a Total row of zero bets", {
  log <- report_log()[0, ]; out <- report_outcomes()[0, ]
  s <- weekly_summary(report_data(log, out, "americanfootball_nfl"))
  expect_equal(s$week, "Total")
  expect_equal(s$bets, 0)
})
