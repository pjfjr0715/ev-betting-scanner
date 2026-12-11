# Match bet-book prices to the sharp book's devigged fair price.

line_key <- function(market, side, home_team, point) {
  # A spread pair has opposite points (home -3 / away +3), so key both rows by
  # the home team's point. Totals pair on the same point; h2h has no point.
  ifelse(market == "spreads" & side != home_team, -point, point)
}

sharp_pairs <- function(odds, sharp_book, now, max_stale_minutes) {
  cutoff <- now - max_stale_minutes * 60
  odds |>
    dplyr::filter(book == sharp_book, commence_time > now) |>
    dplyr::mutate(key = line_key(market, side, home_team, point),
                  implied = american_to_implied(price)) |>
    dplyr::group_by(game_id, market, key) |>
    # Keep only complete two-way pairs where both sides are fresh and carry
    # vig (devig is undefined without an overround).
    dplyr::filter(dplyr::n() == 2, dplyr::n_distinct(side) == 2,
                  all(last_update >= cutoff), sum(implied) > 1) |>
    dplyr::mutate(other_implied = rev(implied)) |>
    dplyr::ungroup()
}

sharp_fair <- function(odds, sharp_book, now, max_stale_minutes) {
  pairs <- sharp_pairs(odds, sharp_book, now, max_stale_minutes)
  fair  <- devig_all(pairs$implied, pairs$other_implied)
  dplyr::bind_cols(
    dplyr::select(pairs, game_id, market, side, point,
                  sharp_price = price, sharp_last_update = last_update),
    fair
  )
}

find_bets <- function(odds, sharp_book = SHARP_BOOK, bet_books = BET_BOOKS,
                      now = Sys.time(), max_stale_minutes = MAX_STALE_MINUTES,
                      min_ev = MIN_EV, bankroll = BANKROLL,
                      kelly_fraction = KELLY_FRACTION, max_fraction = MAX_BET_FRACTION) {
  fair <- sharp_fair(odds, sharp_book, now, max_stale_minutes)
  odds |>
    dplyr::filter(book %in% bet_books) |>
    # Exact match on point, so -3 is never compared with -3.5. h2h has NA
    # points, which match each other.
    dplyr::inner_join(fair, by = c("game_id", "market", "side", "point"),
                      na_matches = "na") |>
    dplyr::mutate(decimal = american_to_decimal(price),
                  ev = ev_per_dollar(fair_worst, decimal)) |>
    # Tolerance so float noise (0.0200000000000000018) can't pass a 0.02 bar.
    dplyr::filter(ev > min_ev + 1e-9) |>
    dplyr::mutate(stake = stake_size(fair_worst, decimal, bankroll,
                                     kelly_fraction, max_fraction)) |>
    dplyr::arrange(dplyr::desc(ev))
}
