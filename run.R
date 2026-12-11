# Run the scanner: source("run.R")
source("config.R")
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)
check_settings(CACHE_MINUTES, MAX_STALE_MINUTES)
message("Sport: ", SPORT)

odds <- parse_odds(fetch_odds())
message(sprintf("Loaded %d prices across %d games.",
                nrow(odds), length(unique(odds$game_id))))

bets <- find_bets(odds)
message(sprintf("Flagged %d +EV bets.", nrow(bets)))
if (nrow(bets) > 0) {
  print(dplyr::select(bets, away_team, home_team, market, side, point, book,
                      price, sharp_price, fair_worst, ev, stake))
}

n_logged <- log_bets(bets)
message(sprintf("Logged %d new bets to %s.", n_logged, BETS_FILE))

# Closing lines, CLV and results. Scores are fetched (one call) only when a
# bet's game should be over and has no saved final score.
log <- read_bet_log()
if (needs_scores(log, load_scores(), Sys.time())) fetch_scores()
outcomes <- update_outcomes(log)
message(sprintf("Outcomes: %d bets, %d with CLV, %d graded.",
                nrow(outcomes), sum(outcomes$close_status == "ok"),
                sum(!is.na(outcomes$result))))

summary <- write_report(log, outcomes)
print(summary)
message("Report saved to ", REPORT_DIR, "/")
