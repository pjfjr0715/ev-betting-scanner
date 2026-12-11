# Odds conversions. All functions are vectorised.

american_to_decimal <- function(american) {
  # American odds between -100 and +100 (exclusive) do not exist.
  stopifnot(all(american >= 100 | american <= -100))
  ifelse(american > 0, 1 + american / 100, 1 + 100 / abs(american))
}

decimal_to_american <- function(decimal) {
  stopifnot(all(decimal > 1))
  # round() removes floating-point noise from the round trip (e.g. 129.9999).
  round(ifelse(decimal >= 2, (decimal - 1) * 100, -100 / (decimal - 1)), 6)
}

decimal_to_implied <- function(decimal) {
  stopifnot(all(decimal > 1))
  1 / decimal
}

implied_to_decimal <- function(prob) {
  stopifnot(all(prob > 0 & prob < 1))
  1 / prob
}

american_to_implied <- function(american) {
  decimal_to_implied(american_to_decimal(american))
}
