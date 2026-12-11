# Fetch NFL odds from The Odds API, with a file cache in data/raw/.
# One request covers every game, market and book, so the API is never called
# inside a loop over games or books.

ODDS_API_BASE <- "https://api.the-odds-api.com/v4/sports"

odds_api_key <- function() {
  key <- Sys.getenv("ODDS_API_KEY")
  if (!nzchar(key)) stop("ODDS_API_KEY is not set. Add it to .Renviron and restart R.")
  key
}

build_odds_request <- function(api_key, sport, markets, bookmakers) {
  # Naming books with `bookmakers=` (instead of regions) bills every 10 books
  # as one region, so 4 books x 3 markets costs 3 credits per call.
  httr2::request(ODDS_API_BASE) |>
    httr2::req_url_path_append(sport, "odds") |>
    httr2::req_url_query(
      apiKey     = api_key,
      markets    = paste(markets, collapse = ","),
      bookmakers = paste(bookmakers, collapse = ","),
      oddsFormat = "american",
      dateFormat = "iso"
    )
}

perform_request <- function(req) {
  resp <- httr2::req_perform(req)
  message("Odds API credits used: ", httr2::resp_header(resp, "x-requests-used"),
          ", remaining: ", httr2::resp_header(resp, "x-requests-remaining"))
  httr2::resp_body_string(resp)
}

# --- Cache -------------------------------------------------------------------
# Every response is saved as <prefix>_<UTC time>.json, e.g. odds_... or scores_...

cache_filename <- function(time, prefix = "odds") {
  paste0(prefix, "_", format(time, "%Y%m%dT%H%M%SZ", tz = "UTC"), ".json")
}

cache_time <- function(path) {
  stamp <- sub("^[a-z]+_(.*)\\.json$", "\\1", basename(path))
  as.POSIXct(stamp, format = "%Y%m%dT%H%M%SZ", tz = "UTC")
}

cache_files <- function(raw_dir, prefix = "odds") {
  list.files(raw_dir, pattern = paste0("^", prefix, "_.*\\.json$"), full.names = TRUE)
}

latest_cache_file <- function(raw_dir, prefix = "odds") {
  files <- cache_files(raw_dir, prefix)
  if (length(files) == 0) return(NA_character_)
  files[which.max(cache_time(files))]
}

cache_is_fresh <- function(path, now, max_age_minutes) {
  # The age comes from the filename, not file mtime, which copying can change.
  if (is.na(path)) return(FALSE)
  difftime(now, cache_time(path), units = "mins") < max_age_minutes
}

read_text <- function(path) paste(readLines(path, warn = FALSE), collapse = "\n")

cached_fetch <- function(raw_dir, prefix, now, cache_minutes, perform, make_request) {
  latest <- latest_cache_file(raw_dir, prefix)
  if (cache_is_fresh(latest, now, cache_minutes)) {
    message("Using cached ", prefix, ": ", basename(latest))
    return(read_text(latest))
  }
  # make_request() is only called here, so a cached run needs no API key.
  body <- perform(make_request())
  dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
  writeLines(body, file.path(raw_dir, cache_filename(now, prefix)))
  body
}

fetch_odds <- function(raw_dir = RAW_DIR, now = Sys.time(),
                       cache_minutes = CACHE_MINUTES, perform = perform_request,
                       api_key = odds_api_key(), sport = SPORT, markets = MARKETS,
                       bookmakers = c(SHARP_BOOK, BET_BOOKS)) {
  cached_fetch(raw_dir, "odds", now, cache_minutes, perform,
               function() build_odds_request(api_key, sport, markets, bookmakers))
}

# --- Parse -------------------------------------------------------------------

parse_utc <- function(x) as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

empty_odds <- function() {
  tibble::tibble(
    game_id = character(), commence_time = parse_utc(character()),
    home_team = character(), away_team = character(), book = character(),
    market = character(), last_update = parse_utc(character()),
    side = character(), point = numeric(), price = numeric()
  )
}

parse_market <- function(market, book_update) {
  # Compute every value first: inside tibble(), the new `market` column would
  # shadow the `market` argument.
  key      <- market$key
  updated  <- market$last_update %||% book_update  # fall back to book time
  outcomes <- market$outcomes
  tibble::tibble(
    market      = key,
    last_update = updated,
    side        = purrr::map_chr(outcomes, "name"),
    point       = purrr::map_dbl(outcomes, \(o) o$point %||% NA_real_),
    price       = purrr::map_dbl(outcomes, "price")
  )
}

parse_book <- function(book) {
  key  <- book$key
  rows <- purrr::map(book$markets, parse_market, book_update = book$last_update)
  tibble::tibble(book = key, purrr::list_rbind(rows))
}

parse_game <- function(game) {
  if (length(game$bookmakers) == 0) return(NULL)
  rows <- purrr::list_rbind(purrr::map(game$bookmakers, parse_book))
  tibble::tibble(game_id = game$id, commence_time = game$commence_time,
                 home_team = game$home_team, away_team = game$away_team, rows)
}

parse_odds <- function(json_text) {
  games <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)
  rows <- purrr::list_rbind(purrr::map(games, parse_game))
  if (nrow(rows) == 0) return(empty_odds())
  rows$commence_time <- parse_utc(rows$commence_time)
  rows$last_update   <- parse_utc(rows$last_update)
  rows[names(empty_odds())]
}
