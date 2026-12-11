test_that("EV per $1 follows the SPEC formula", {
  expect_equal(ev_per_dollar(0.5, 2.0), 0)
  expect_equal(ev_per_dollar(0.55, 2.0), 0.10)
  expect_equal(ev_per_dollar(0.5, american_to_decimal(-110)), -0.0454545, tolerance = 1e-6)
  expect_equal(ev_per_dollar(0.4160, 2.5), 0.04, tolerance = 1e-9)
})

test_that("Full Kelly fraction is EV divided by net odds", {
  expect_equal(kelly_full(0.4160, 2.5), 0.04 / 1.5, tolerance = 1e-9)
  expect_equal(kelly_full(0.5, 2.0), 0)
})

test_that("Kelly is never negative", {
  expect_equal(kelly_full(0.4, 2.0), 0)
})

test_that("Stake is fractional Kelly of bankroll", {
  # 1000 * 0.25 * (0.04 / 1.5) = 6.67
  expect_equal(stake_size(0.4160, 2.5, bankroll = 1000, kelly_fraction = 0.25,
                          max_fraction = 0.01), 6.67)
})

test_that("Stake is capped at max_fraction of bankroll", {
  # Uncapped: 1000 * 0.25 * (0.5 / 1.5) = 83.33; cap is 10.
  expect_equal(stake_size(0.6, 2.5, bankroll = 1000, kelly_fraction = 0.25,
                          max_fraction = 0.01), 10)
})

test_that("Stake is zero with no edge", {
  expect_equal(stake_size(0.4, 2.0, 1000, 0.25, 0.01), 0)
})

test_that("Stake is vectorised", {
  expect_equal(stake_size(c(0.4160, 0.6), c(2.5, 2.5), 1000, 0.25, 0.01), c(6.67, 10))
})
