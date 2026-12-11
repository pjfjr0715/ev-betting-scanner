methods <- list(
  multiplicative = devig_multiplicative,
  additive       = devig_additive,
  power          = devig_power,
  shin           = devig_shin
)

test_that("-110 / -110 gives exactly 0.5 under every method", {
  p <- american_to_implied(-110)
  for (m in names(methods)) {
    expect_equal(methods[[m]](p, p), 0.5, tolerance = 1e-9, label = m)
  }
})

test_that("-150 / +130 multiplicative matches SPEC", {
  p1 <- american_to_implied(-150); p2 <- american_to_implied(130)
  expect_equal(p1, 0.6000, tolerance = 1e-4)
  expect_equal(p2, 0.4348, tolerance = 1e-4)
  expect_equal(devig_multiplicative(p1, p2), 0.5798, tolerance = 1e-4)
  expect_equal(devig_multiplicative(p2, p1), 0.4202, tolerance = 1e-4)
})

test_that("-150 / +130 additive matches SPEC", {
  p1 <- american_to_implied(-150); p2 <- american_to_implied(130)
  expect_equal(devig_additive(p1, p2), 0.5826, tolerance = 1e-4)
  expect_equal(devig_additive(p2, p1), 0.4174, tolerance = 1e-4)
})

test_that("Power method satisfies its defining equation", {
  p1 <- american_to_implied(-150); p2 <- american_to_implied(130)
  fair1 <- devig_power(p1, p2)
  k <- log(fair1) / log(p1)
  expect_equal(p1^k + p2^k, 1, tolerance = 1e-9)
})

test_that("Shin method matches a brute-force solution", {
  # Checked by grid search over z: z = 0.0348, fair = 0.5826 / 0.4174.
  # With two outcomes Shin equals additive (a known result), so this also
  # cross-checks the two implementations against each other.
  p1 <- american_to_implied(-150); p2 <- american_to_implied(130)
  expect_equal(devig_shin(p1, p2), 0.5826, tolerance = 1e-4)
  expect_equal(devig_shin(p2, p1), 0.4174, tolerance = 1e-4)
})

test_that("Power method matches a brute-force solution", {
  # Checked by grid search over k: fair = 0.5840 / 0.4160.
  p1 <- american_to_implied(-150); p2 <- american_to_implied(130)
  expect_equal(devig_power(p1, p2), 0.5840, tolerance = 1e-4)
  expect_equal(devig_power(p2, p1), 0.4160, tolerance = 1e-4)
})

test_that("Every method's two fair probabilities sum to 1", {
  pairs <- list(c(-110, -110), c(-150, 130), c(-300, 240), c(-1000, 650), c(105, -125))
  for (pr in pairs) {
    p1 <- american_to_implied(pr[1]); p2 <- american_to_implied(pr[2])
    for (m in names(methods)) {
      expect_equal(methods[[m]](p1, p2) + methods[[m]](p2, p1), 1,
                   tolerance = 1e-9, label = paste(m, pr[1], pr[2]))
    }
  }
})

test_that("Methods are vectorised over markets", {
  p1 <- american_to_implied(c(-110, -150)); p2 <- american_to_implied(c(-110, 130))
  for (m in names(methods)) {
    out <- methods[[m]](p1, p2)
    expect_length(out, 2)
    expect_equal(out[1], 0.5, tolerance = 1e-9)
  }
})

test_that("Markets without vig are rejected", {
  for (m in names(methods)) {
    expect_error(methods[[m]](0.5, 0.45), label = m)
  }
})

test_that("devig_all returns every method plus the worst case", {
  p1 <- american_to_implied(-150); p2 <- american_to_implied(130)
  out <- devig_all(p1, p2)
  expect_named(out, c("fair_mult", "fair_add", "fair_power", "fair_shin", "fair_worst"))
  expect_equal(out$fair_worst,
               min(out$fair_mult, out$fair_add, out$fair_power, out$fair_shin))
})

test_that("Worst case is the lowest fair probability for the side bet", {
  # From the brute-force values: multiplicative is lowest for the favourite
  # (0.5798) and power is lowest for the dog (0.4160).
  p1 <- american_to_implied(-150); p2 <- american_to_implied(130)
  expect_equal(worst_case_fair(p1, p2), devig_multiplicative(p1, p2))
  expect_equal(worst_case_fair(p2, p1), devig_power(p2, p1))
})
