# Build Odds API JSON snapshots and bet logs for CLV/results tests.
kickoff <- as.POSIXct("2026-12-13 18:00:00", tz = "UTC")
iso <- function(t) format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

pin_game <- function(id = "g1", h2h = c(-150, 130), spread = c(-3, -110, -110),
                     total = c(47.5, -105, -105), commence = kickoff, updated = kickoff) {
  home <- "Buffalo Bills"; away <- "Miami Dolphins"
  mk <- function(key, outcomes) list(key = key, last_update = iso(updated), outcomes = outcomes)
  list(id = id, commence_time = iso(commence), home_team = home, away_team = away,
       bookmakers = list(list(key = "pinnacle", last_update = iso(updated), markets = list(
         mk("h2h", list(list(name = home, price = h2h[1]), list(name = away, price = h2h[2]))),
         mk("spreads", list(list(name = home, price = spread[2], point = spread[1]),
                            list(name = away, price = spread[3], point = -spread[1]))),
         mk("totals", list(list(name = "Over", price = total[2], point = total[1]),
                           list(name = "Under", price = total[3], point = total[1])))
       ))))
}

write_snapshot <- function(dir, time, games) {
  json <- jsonlite::toJSON(games, auto_unbox = TRUE)
  writeLines(json, file.path(dir, cache_filename(time)))
}

scores_json <- function(home_score, away_score, id = "g1", completed = TRUE) {
  scores <- if (is.na(home_score)) NULL else list(
    list(name = "Buffalo Bills", score = as.character(home_score)),
    list(name = "Miami Dolphins", score = as.character(away_score)))
  jsonlite::toJSON(list(list(id = id, commence_time = iso(kickoff), completed = completed,
                             home_team = "Buffalo Bills", away_team = "Miami Dolphins",
                             scores = scores)), auto_unbox = TRUE, null = "null")
}

make_log <- function(rows) {
  out <- tibble::tribble(~bet_id, ~market, ~side, ~line, ~price, ~stake, !!!rows)
  out$game_id <- "g1"
  out$commence_time <- kickoff
  out
}
