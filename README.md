# +EV Sports Betting Scanner

Finds sportsbook prices that beat the true odds. It removes the bookmaker's
margin ("vig") from a sharp book's line to estimate a fair probability, compares
every price at the books I bet with against it, and flags only bets that are
positive expected value under **every** devig method. Each flagged bet is logged
and later scored by **closing line value (CLV)**, the standard measure of
whether an edge is real.

Written in R (dplyr, purrr, httr2, testthat, ggplot2) against
[The Odds API](https://the-odds-api.com). Currently scanning the NBA; the sport
is one setting.

---

## Why I built it

I started +EV betting in November 2025 by building my own odds screener. The
real-time odds data it needed cost more than I could justify, so I switched to
a commercial odds screener and kept betting. This project is me going back and
rebuilding the screener properly, **within the Odds API's free tier**. That
budget drove most of the design: one API call fetches every game, market and
book for 3 credits, and every response is cached and reused.

## My track record (personal betting, not this scanner)

> **Read this first:** these are my own bets, placed with a commercial odds
> screener and tracked in Pikkit. They are **not** output from this project,
> which began running in December 2026. They show that the method this scanner
> automates has worked for me with real money.

<img src="docs/pikkit-results.png" alt="Pikkit profit chart, 11/18/25 to 12/10/26: profit $7,390.99, ROI +8.64%, record 1392-5370-302" width="420">

| | |
|---|---|
| Period | Nov 18, 2025 to Dec 10, 2026 |
| Bets | 7,064 (1,392 W / 5,370 L / 302 P) |
| Profit | **$7,390.99** on about $85.5k wagered |
| ROI | **+8.64%** |
| Win rate (excl. pushes) | 20.6%, mostly long-odds bets (about +427 average if stakes were roughly equal) |

A losing record with a profit is what +EV betting on long odds looks like: the
prices pay enough to make up for the misses. As a rough check on luck, treating
stakes as equal, an 8.64% ROI over 6,762 graded bets at those odds is about
**3.3 standard errors above zero**. That's a back-of-the-envelope figure, not a
formal test, but it's unlikely to be chance.

---

## How it works

```mermaid
flowchart LR
    API["The Odds API<br/>1 call: all games,<br/>markets and books"] --> RAW[("data/&lt;sport&gt;/raw<br/>timestamped JSON")]
    RAW --> PARSE["parse_odds()"]
    PARSE --> FAIR["sharp_fair()<br/>devig Pinnacle<br/>4 methods"]
    PARSE --> PRICES["DraftKings, FanDuel,<br/>BetMGM prices"]
    FAIR --> FIND["find_bets()<br/>exact-line match<br/>worst-case EV, Kelly stake"]
    PRICES --> FIND
    FIND --> LOG[("bets.csv<br/>append-only")]
    LOG --> CLOSE["closing_lines()<br/>+ scores, grading"]
    RAW --> CLOSE
    CLOSE --> OUT[("outcomes.csv<br/>rebuilt each run")]
    OUT --> REPORT["weekly summary<br/>+ cumulative CLV chart"]
```

1. **Fetch.** One request gets every game, market (moneyline, spread, total)
   and book. Naming the four books in the request bills them as a single region,
   so a call costs 3 credits instead of 6. Raw responses are saved with a UTC
   timestamp before anything else happens.
2. **Fair price.** Pinnacle's two sides of each market are devigged four ways.
   Markets are skipped if a side is missing, the line is more than 5 minutes
   old, or the game has started.
3. **Find bets.** Each bet-book price is joined to the fair price on game,
   market, side **and exact line number**, so -3 is never compared with -3.5.
   EV is calculated with the most conservative fair probability, and stakes use
   quarter Kelly capped at 1% of bankroll.
4. **Log.** Flagged bets are appended to `bets.csv`. Existing rows are never
   rewritten, and the same bet at the same price is never logged twice.
5. **Close and grade.** After the game starts, the last Pinnacle snapshot
   before tip-off becomes the closing line, devigged the same way, and CLV is
   computed. Final scores grade each bet and give its profit.
6. **Report.** A weekly summary (bets, average EV, average CLV, share of bets
   beating the close, profit) and a cumulative CLV chart.

## The math, and the rule that keeps it honest

Devig methods for a two-way market with implied probabilities `p1 + p2 > 1`:

| Method | Fair probability for side 1 |
|---|---|
| Multiplicative | `p1 / (p1 + p2)` |
| Additive | `p1 - (p1 + p2 - 1) / 2` |
| Power | `p1^k`, with `k` solved so `p1^k + p2^k = 1` |
| Shin | Shin's insider-trading model, solved numerically for `z` |

They disagree, and not in a consistent direction. For a -150 / +130 market:

| | Favourite (-150) | Underdog (+130) |
|---|---|---|
| Multiplicative | **0.5798** | 0.4202 |
| Additive | 0.5826 | 0.4174 |
| Power | 0.5840 | **0.4160** |
| Shin | 0.5826 | 0.4174 |

**Worst-case rule:** a bet's fair probability is the *lowest* of the four. With
a 2% bar, an underdog at +144 shows +2.5% EV under multiplicative but only
+1.5% under power, so it is **not** flagged. This rules out "edges" that exist
only because of which devig model you picked.

**CLV over win/loss:** results take thousands of bets to separate skill from
variance. CLV (fair probability at the close minus the implied probability of
the price taken) tells you much sooner whether you're consistently beating the
market's final price.

## Engineering decisions worth noting

- **API budget as a constraint.** Never call the API in a loop over games or
  books. Responses are cached for 4 minutes, and `check_settings()` stops the
  run if the cache lifetime isn't shorter than the 5-minute stale limit.
  Otherwise a reused response would quietly flag nothing.
- **Raw data is the source of truth.** Closing lines and results are rebuilt
  from the saved JSON on every run, so `outcomes.csv` never needs editing in
  place and a bug there can't corrupt the bet log.
- **Exact-line matching everywhere**, including closing lines. If the close
  moved to a different number, CLV is left blank with status `no_close_line`
  rather than computed against the wrong number.
- **Time zones.** Everything is stored in UTC. Report weeks use US Eastern dates,
  so a 10:30pm ET tip-off (the next day in UTC) stays in the right week.

## Tests

Written before the code for anything involving odds math: **96 tests, 270
checks**, none of which touch the network (API calls use a fake request
function and saved sample JSON).

```r
testthat::test_dir("tests")
```

Highlights: every example from the spec; power and Shin checked against a
separate brute-force grid search; fair probabilities summing to 1 across
markets; the worst-case rule; line-number mismatches never matching; stale and
one-sided markets skipped; append-only logging; grading of pushes on key
numbers; and week boundaries for late games.

Two things the tests caught while building:

- **Shin equals additive for two-way markets.** My first expected value for Shin
  was wrong; the brute-force check showed the two methods agree exactly with two
  outcomes, which is a known result.
- **No single devig method is always the strictest.** Multiplicative is lowest
  for favourites and power for underdogs, which is why the worst-case rule needs
  all of them.

## Status

Live since December 2026. Early runs confirmed the pipeline end to end: one NFL
scan matched 168 prices on the same line across 14 games and flagged one bet
(FanDuel +450 against Pinnacle +375, +1.97% worst-case EV). CLV results will be
added here as bets close.

## Running it

Requires R 4.4+ with dplyr, tidyr, purrr, readr, httr2, jsonlite, ggplot2 and
testthat, plus a free [Odds API](https://the-odds-api.com) key.

1. Create `.Renviron` in the project folder (it's git-ignored):
   ```
   ODDS_API_KEY=your_key_here
   ```
2. Set your sport, books and bankroll in `config.R`.
3. From the project folder: `source("run.R")`

Run it within an hour before games start so closing lines are captured, and at
least every 3 days so final scores aren't missed.

## Layout

```
config.R        settings (sport, books, thresholds, bankroll)
run.R           fetch -> match -> log -> close/grade -> report
R/odds.R        odds conversions
R/devig.R       four devig methods + worst case
R/fetch.R       API requests, caching, JSON parsing
R/match.R       sharp fair prices, line matching
R/ev.R          EV and Kelly staking
R/log.R         append-only bet log
R/clv.R         closing lines and CLV
R/results.R     scores, grading, profit, outcomes file
R/report.R      weekly summary and CLV chart
R/settings.R    config sanity checks
tests/          testthat suite and fixtures
```

## Limitations

- Two-way markets only (moneyline, spread, total); no props or three-way markets.
- Pinnacle doesn't post every game early, so games without a Pinnacle line are skipped.
- Closing lines are only as good as the last snapshot, so runs need to happen near game time.
- Assumes the flagged price is still available when you go to bet it.
