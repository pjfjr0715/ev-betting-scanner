# Settings for the NFL +EV scanner. The API key is NOT here: it is read from
# ODDS_API_KEY in .Renviron.

# --- Odds data ---
SPORT      <- "americanfootball_nfl"
MARKETS    <- c("h2h", "spreads", "totals")
SHARP_BOOK <- "pinnacle"
BET_BOOKS  <- c("draftkings", "fanduel", "betmgm")
RAW_DIR    <- file.path("data", "raw")

# Reuse the last saved response if it is younger than this (saves API credits).
CACHE_MINUTES <- 10

# Skip a market if the sharp line was last updated longer ago than this.
MAX_STALE_MINUTES <- 5

# --- Betting ---
MIN_EV           <- 0.02   # minimum EV per $1 to flag a bet
KELLY_FRACTION   <- 0.25
BANKROLL         <- 1000   # placeholder: set to your real bankroll
MAX_BET_FRACTION <- 0.01   # cap each bet at 1% of bankroll

# --- Files ---
BETS_FILE <- file.path("data", "bets.csv")

# --- Closing lines and results ---
OUTCOMES_FILE <- file.path("data", "outcomes.csv")

# The closing line is the last sharp snapshot before kickoff; it only counts if
# taken within this many minutes of kickoff. Run run.R shortly before games.
CLOSE_MAX_GAP_MINUTES <- 60

# Ask for scores once a game kicked off this many hours ago. The scores
# endpoint only reaches back SCORES_DAYS_FROM days (API maximum is 3).
SCORES_AFTER_HOURS <- 4
SCORES_DAYS_FROM   <- 3

# --- Report ---
REPORT_DIR <- "reports"
