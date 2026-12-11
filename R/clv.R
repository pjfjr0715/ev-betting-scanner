# Closing lines and closing line value (CLV).
# The close is the last sharp snapshot saved in data/raw/ before kickoff,
# devigged exactly as at bet time (all methods, worst case for our side).

clv_value <- function(fair_close, price) {
  fair_close - american_to_implied(price)
}

closing_snapshot <- function(files, kickoff, max_gap_minutes) {
  if (length(files) == 0) return(NA_character_)
  times <- cache_time(files)
  # Snapshots after kickoff hold live odds, so they are never the close.
  ok <- times < kickoff & times >= kickoff - max_gap_minutes * 60
  if (!any(ok)) return(NA_character_)
  files[ok][which.max(times[ok])]
}

snapshot_fair <- function(path, sharp_book) {
  # Staleness doesn't apply at the close: the last posted sharp price is it.
  sharp_fair(parse_odds(read_text(path)), sharp_book, now = cache_time(path),
             max_stale_minutes = Inf) |>
    dplyr::mutate(snapshot = path)
}

empty_closes <- function() {
  tibble::tibble(bet_id = character(), close_status = character(),
                 close_snapshot_at = cache_time(character()), close_price = numeric(),
                 close_fair_mult = numeric(), close_fair_add = numeric(),
                 close_fair_power = numeric(), close_fair_shin = numeric(),
                 close_fair_worst = numeric(), clv = numeric())
}

closing_lines <- function(log, raw_dir = RAW_DIR, sharp_book = SHARP_BOOK,
                          now = Sys.time(), max_gap_minutes = CLOSE_MAX_GAP_MINUTES) {
  if (nrow(log) == 0) return(empty_closes())
  files <- cache_files(raw_dir, "odds")
  kicks <- unique(log$commence_time[log$commence_time <= now])
  snaps <- tibble::tibble(
    commence_time = kicks,
    snapshot = purrr::map_chr(kicks, \(k) closing_snapshot(files, k, max_gap_minutes))
  )
  # Parse each closing snapshot once, however many bets use it.
  paths <- unique(stats::na.omit(snaps$snapshot))
  fair  <- purrr::list_rbind(c(list(snapshot_fair_empty(sharp_book)),
                               purrr::map(paths, snapshot_fair, sharp_book = sharp_book)))

  log |>
    dplyr::select(bet_id, game_id, commence_time, market, side, line, price) |>
    dplyr::left_join(snaps, by = "commence_time") |>
    # Exact line number only: a close at +3.5 is never used for a bet at +3.
    dplyr::left_join(dplyr::rename(fair, line = point),
                     by = c("snapshot", "game_id", "market", "side", "line"),
                     na_matches = "na") |>
    dplyr::transmute(
      bet_id,
      # no_close_line: the closing snapshot has no sharp pair at our number
      # (the line moved, or the market was taken down).
      close_status = dplyr::case_when(commence_time > now ~ "pending",
                                      is.na(snapshot)     ~ "no_snapshot",
                                      is.na(fair_worst)   ~ "no_close_line",
                                      TRUE                ~ "ok"),
      close_snapshot_at = cache_time(snapshot), close_price = sharp_price,
      close_fair_mult = fair_mult, close_fair_add = fair_add,
      close_fair_power = fair_power, close_fair_shin = fair_shin,
      close_fair_worst = fair_worst, clv = clv_value(fair_worst, price)
    )
}

snapshot_fair_empty <- function(sharp_book) {
  # Typed empty table, so joins work when no snapshot qualifies.
  sharp_fair(empty_odds(), sharp_book, Sys.time(), Inf) |>
    dplyr::mutate(snapshot = character())
}
