# Devig methods for two-way markets.
# Each function takes the implied probabilities of side 1 (p1) and side 2 (p2)
# and returns the fair probability of side 1. Call with (p2, p1) for side 2.
# All are vectorised over markets.

check_overround <- function(p1, p2) {
  # A two-way market must carry vig; without it the methods are undefined.
  stopifnot(all(p1 > 0 & p1 < 1), all(p2 > 0 & p2 < 1), all(p1 + p2 > 1))
}

devig_multiplicative <- function(p1, p2) {
  check_overround(p1, p2)
  p1 / (p1 + p2)
}

devig_additive <- function(p1, p2) {
  check_overround(p1, p2)
  p1 - (p1 + p2 - 1) / 2
}

devig_power <- function(p1, p2) {
  check_overround(p1, p2)
  purrr::map2_dbl(p1, p2, function(a, b) {
    # With an overround, k > 1; the sum falls as k grows, so the root is
    # bracketed by [1, 100] for any realistic market.
    k <- uniroot(function(k) a^k + b^k - 1, c(1, 100), tol = 1e-12)$root
    a^k
  })
}

shin_prob <- function(p, z, total) {
  # Shin's fair probability for one outcome, given insider share z.
  (sqrt(z^2 + 4 * (1 - z) * p^2 / total) - z) / (2 * (1 - z))
}

devig_shin <- function(p1, p2) {
  check_overround(p1, p2)
  purrr::map2_dbl(p1, p2, function(a, b) {
    total <- a + b
    # At z = 0 the fair probs sum to sqrt(total) > 1, and the sum falls as z
    # rises, so the root lies in [0, 1).
    gap <- function(z) shin_prob(a, z, total) + shin_prob(b, z, total) - 1
    z <- uniroot(gap, c(0, 0.999), tol = 1e-12)$root
    shin_prob(a, z, total)
  })
}

devig_all <- function(p1, p2) {
  out <- tibble::tibble(
    fair_mult  = devig_multiplicative(p1, p2),
    fair_add   = devig_additive(p1, p2),
    fair_power = devig_power(p1, p2),
    fair_shin  = devig_shin(p1, p2)
  )
  out$fair_worst <- pmin(out$fair_mult, out$fair_add, out$fair_power, out$fair_shin)
  out
}

# Worst-case rule (SPEC section 4): the lowest fair probability across methods.
worst_case_fair <- function(p1, p2) {
  devig_all(p1, p2)$fair_worst
}
