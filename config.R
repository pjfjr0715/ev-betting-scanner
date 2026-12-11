# Settings for the +EV scanner. The API key is NOT here: it is read from
# ODDS_API_KEY in .Renviron.

# --- Odds data ---
# The Odds API sport key, e.g. "basketball_nba" or "americanfootball_nfl".
# Each sport keeps its own data/ and reports/ folder.
SPORT      <- "basketball_nba"
MARKETS    <- c("h2h", "spreads", "totals")
SHARP_BOOK <- "pinnacle"
BET_BOOKS  <- c("draftkings", "fanduel", "betmgm")
DATA_DIR   <- file.path("data", SPORT)
RAW_DIR    <- file.path(DATA_DIR, "raw")

# Reuse the last saved response if it is younger than this (saves API credits).
# Must be less than MAX_STALE_MINUTES (checked when run.R starts).
CACHE_MINUTES <- 4

# Skip a market if the sharp line was last updated longer ago than this.
MAX_STALE_MINUTES <- 5

# --- Betting ---
MIN_EV           <- 0.015  # minimum EV per $1 to flag a bet
KELLY_FRACTION   <- 0.25
BANKROLL         <- 1000   # placeholder: set to your real bankroll
MAX_BET_FRACTION <- 0.01   # cap each bet at 1% of bankroll

# --- Files ---
BETS_FILE <- file.path(DATA_DIR, "bets.csv")

# --- Closing lines and results ---
OUTCOMES_FILE <- file.path(DATA_DIR, "outcomes.csv")

# The closing line is the last sharp snapshot before the game starts; it only
# counts if taken within this many minutes of the start. Run run.R shortly
# before games.
CLOSE_MAX_GAP_MINUTES <- 60

# Ask for scores once a game started this many hours ago. The scores
# endpoint only reaches back SCORES_DAYS_FROM days (API maximum is 3).
SCORES_AFTER_HOURS <- 4
SCORES_DAYS_FROM   <- 3

# --- Report ---
REPORT_DIR <- file.path("reports", SPORT)
