# Build a parsed-odds table for tests (same columns as parse_odds()).
test_now <- as.POSIXct("2026-12-11 15:00:00", tz = "UTC")

make_odds <- function(rows, now = test_now) {
  out <- tibble::tribble(
    ~game_id, ~book, ~market, ~side, ~point, ~price, ~mins_ago, ~starts_in_hrs,
    !!!rows
  )
  tibble::tibble(
    game_id       = out$game_id,
    commence_time = now + out$starts_in_hrs * 3600,
    home_team     = "Buffalo Bills",
    away_team     = "Miami Dolphins",
    book          = out$book,
    market        = out$market,
    last_update   = now - out$mins_ago * 60,
    side          = out$side,
    point         = out$point,
    price         = out$price
  )
}

# A standard game: Pinnacle has all three markets, fresh, kicking off in 48h.
pinnacle_rows <- list(
  "g1", "pinnacle", "h2h",     "Buffalo Bills",  NA,   -150, 1, 48,
  "g1", "pinnacle", "h2h",     "Miami Dolphins", NA,    130, 1, 48,
  "g1", "pinnacle", "spreads", "Buffalo Bills",  -3,   -110, 1, 48,
  "g1", "pinnacle", "spreads", "Miami Dolphins",  3,   -110, 1, 48,
  "g1", "pinnacle", "totals",  "Over",           47.5, -110, 1, 48,
  "g1", "pinnacle", "totals",  "Under",          47.5, -110, 1, 48
)
