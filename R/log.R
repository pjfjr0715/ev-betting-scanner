# Append-only log of flagged bets (data/bets.csv). Rows are never rewritten;
# closing lines and results are stored separately, keyed by bet_id.

bet_log_spec <- function() {
  readr::cols(
    bet_id = readr::col_character(), logged_at = readr::col_datetime(),
    game_id = readr::col_character(), game = readr::col_character(),
    commence_time = readr::col_datetime(), market = readr::col_character(),
    side = readr::col_character(), line = readr::col_double(),
    book = readr::col_character(), price = readr::col_double(),
    sharp_price = readr::col_double(), fair_mult = readr::col_double(),
    fair_add = readr::col_double(), fair_power = readr::col_double(),
    fair_shin = readr::col_double(), fair_worst = readr::col_double(),
    ev = readr::col_double(), stake = readr::col_double()
  )
}

bet_log_columns <- function() names(bet_log_spec()$cols)

make_bet_id <- function(game_id, market, side, line, book, price) {
  # Same bet at the same price = same id, so re-runs don't double-log it.
  # A price move is a new opportunity and gets a new id.
  paste(game_id, market, side, line, book, price, sep = "|")
}

format_bet_log <- function(bets, now) {
  bets |>
    dplyr::transmute(
      bet_id    = make_bet_id(game_id, market, side, point, book, price),
      logged_at = now,
      game_id, game = paste(away_team, "@", home_team), commence_time,
      market, side, line = point, book, price, sharp_price,
      fair_mult, fair_add, fair_power, fair_shin, fair_worst, ev, stake
    ) |>
    dplyr::distinct(bet_id, .keep_all = TRUE)
}

read_bet_log <- function(path = BETS_FILE) {
  if (!file.exists(path)) {
    return(readr::read_csv(I(paste(bet_log_columns(), collapse = ",")),
                           col_types = bet_log_spec()))
  }
  readr::read_csv(path, col_types = bet_log_spec(), na = "")
}

log_bets <- function(bets, path = BETS_FILE, now = Sys.time()) {
  new <- format_bet_log(bets, now) |>
    dplyr::filter(!bet_id %in% read_bet_log(path)$bet_id)
  if (nrow(new) == 0) return(0L)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  # Write the header only when creating the file; otherwise append rows.
  readr::write_csv(new, path, append = file.exists(path), na = "")
  nrow(new)
}
