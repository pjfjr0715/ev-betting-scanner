test_that("American to decimal matches SPEC cases", {
  expect_equal(american_to_decimal(-110), 1.9091, tolerance = 1e-4)
  expect_equal(american_to_decimal(150), 2.50)
  expect_equal(american_to_decimal(100), 2.00)
  expect_equal(american_to_decimal(-200), 1.50)
})

test_that("Decimal to implied matches SPEC cases", {
  expect_equal(decimal_to_implied(american_to_decimal(-110)), 0.5238, tolerance = 1e-4)
  expect_equal(decimal_to_implied(2.50), 0.40)
  expect_equal(american_to_implied(-110), 0.5238, tolerance = 1e-4)
  expect_equal(american_to_implied(150), 0.40)
})

test_that("Conversions are vectorised", {
  expect_equal(american_to_decimal(c(-110, 150)), c(1.909091, 2.5), tolerance = 1e-6)
})

test_that("Conversions round-trip", {
  american <- c(-500, -150, -110, 100, 130, 150, 700)
  expect_equal(decimal_to_american(american_to_decimal(american)), american)
  expect_equal(implied_to_decimal(decimal_to_implied(1.9091)), 1.9091)
})

test_that("Invalid odds are rejected", {
  expect_error(american_to_decimal(50))
  expect_error(american_to_decimal(-99))
  expect_error(decimal_to_implied(1))
  expect_error(implied_to_decimal(0))
  expect_error(implied_to_decimal(1.2))
})
