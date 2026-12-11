# Expected value and stake sizing. All functions are vectorised.

ev_per_dollar <- function(fair_prob, decimal_odds) {
  fair_prob * (decimal_odds - 1) - (1 - fair_prob)
}

kelly_full <- function(fair_prob, decimal_odds) {
  # Full-Kelly fraction = edge / net odds; never bet a negative amount.
  pmax(ev_per_dollar(fair_prob, decimal_odds) / (decimal_odds - 1), 0)
}

stake_size <- function(fair_prob, decimal_odds, bankroll, kelly_fraction, max_fraction) {
  stake <- bankroll * kelly_fraction * kelly_full(fair_prob, decimal_odds)
  round(pmin(stake, bankroll * max_fraction), 2)
}
