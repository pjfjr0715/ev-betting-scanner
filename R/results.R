# Final scores, grading and profit. Scores responses are cached in data/raw/
# as scores_<UTC time>.json, just like odds.

build_scores_request <- function(api_key, sport, days_from) {
  httr2::request(ODDS_API_BASE) |>
    httr2::req_url_path_append(sport, "scores") |>
    httr2::req_url_query(apiKey = api_key, daysFrom = days_from, dateFormat = "iso")
}

fetch_scores <- function(raw_dir = RAW_DIR, now = Sys.time(),
                         cache_minutes = CACHE_MINUTES, perform = perform_request,
                         api_key = odds_api_key(), sport = SPORT,
                         days_from = SCORES_DAYS_FROM) {
  cached_fetch(raw_dir, "scores", now, cache_minutes, perform,
               function() build_scores_request(api_key, sport, days_from))
}

empty_scores <- function() {
  tibble::tibble(game_id = character(), home_team = character(),
                 away_team = character(), home_score = numeric(), away_score = numeric())
}

team_score <- function(scores, team) {
  hit <- purrr::keep(scores, \(s) s$name == team)
  as.numeric(hit[[1]]$score)   # the API sends scores as strings
}

parse_score_game <- function(game) {
  if (!isTRUE(game$completed) || length(game$scores) == 0) return(NULL)
  tibble::tibble(game_id = game$id, home_team = game$home_team,
                 away_team = game$away_team,
                 home_score = team_score(game$scores, game$home_team),
                 away_score = team_score(game$scores, game$away_team))
}

parse_scores <- function(json_text) {
  games <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)
  purrr::list_rbind(c(list(empty_scores()), purrr::map(games, parse_score_game)))
}

load_scores <- function(raw_dir = RAW_DIR) {
  files <- cache_files(raw_dir, "scores")
  files <- files[order(cache_time(files), decreasing = TRUE)]   # newest first
  purrr::list_rbind(c(list(empty_scores()), purrr::map(files, \(f) parse_scores(read_text(f))))) |>
    dplyr::distinct(game_id, .keep_all = TRUE)
}

needs_scores <- function(log, scores, now, after_hours = SCORES_AFTER_HOURS,
                         days_from = SCORES_DAYS_FROM) {
  if (nrow(log) == 0) return(FALSE)
  # Only call the API for games that should be over, and still in its window.
  due <- log$commence_time <= now - after_hours * 3600 &
         log$commence_time >= now - days_from * 86400 &
         !log$game_id %in% scores$game_id
  any(due)
}

grade_bet <- function(market, side, line, home_team, away_team, home_score, away_score) {
  side_score <- ifelse(side == home_team, home_score, away_score)
  opp_score  <- ifelse(side == home_team, away_score, home_score)
  total      <- home_score + away_score
  # Margin from the bettor's side: > 0 wins, 0 pushes, < 0 loses.
  margin <- dplyr::case_when(
    market == "h2h"                      ~ side_score - opp_score,  # tie = push
    market == "spreads"                  ~ side_score - opp_score + line,
    market == "totals" & side == "Over"  ~ total - line,
    market == "totals" & side == "Under" ~ line - total
  )
  dplyr::case_when(is.na(margin) ~ NA_character_, margin > 0 ~ "win",
                   margin < 0 ~ "loss", TRUE ~ "push")
}

bet_profit <- function(result, stake, price) {
  round(dplyr::case_when(result == "win"  ~ stake * (american_to_decimal(price) - 1),
                         result == "loss" ~ -stake,
                         result == "push" ~ 0), 2)
}

# --- Outcomes file -----------------------------------------------------------
# data/outcomes.csv is rebuilt from data/raw/ on every run, so it never needs
# editing in place and bets.csv stays append-only.

outcomes_spec <- function() {
  readr::cols(bet_id = readr::col_character(), close_status = readr::col_character(),
              close_snapshot_at = readr::col_datetime(), close_price = readr::col_double(),
              close_fair_mult = readr::col_double(), close_fair_add = readr::col_double(),
              close_fair_power = readr::col_double(), close_fair_shin = readr::col_double(),
              close_fair_worst = readr::col_double(), clv = readr::col_double(),
              home_score = readr::col_double(), away_score = readr::col_double(),
              result = readr::col_character(), profit = readr::col_double())
}

grade_log <- function(log, scores) {
  log |>
    dplyr::select(bet_id, game_id, market, side, line, price, stake) |>
    dplyr::left_join(scores, by = "game_id") |>
    dplyr::mutate(result = grade_bet(market, side, line, home_team, away_team,
                                     home_score, away_score),
                  profit = bet_profit(result, stake, price)) |>
    dplyr::select(bet_id, home_score, away_score, result, profit)
}

update_outcomes <- function(log, raw_dir = RAW_DIR, path = OUTCOMES_FILE,
                            now = Sys.time(), sharp_book = SHARP_BOOK,
                            max_gap_minutes = CLOSE_MAX_GAP_MINUTES) {
  closes <- closing_lines(log, raw_dir, sharp_book, now, max_gap_minutes)
  out <- dplyr::left_join(closes, grade_log(log, load_scores(raw_dir)), by = "bet_id")
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(out, path, na = "")
  out
}

read_outcomes <- function(path = OUTCOMES_FILE) {
  readr::read_csv(path, col_types = outcomes_spec(), na = "")
}
