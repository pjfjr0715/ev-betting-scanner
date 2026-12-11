# +EV Scanner: Spec

## Goal
Find bets where a sportsbook's price beats the fair price, after removing the vig from a sharp book's line. Track every flagged bet and measure closing line value (CLV), so it's clear whether the edge is real.

## 1. Odds data
- Source: The Odds API. The sport is `SPORT` in `config.R` (currently `basketball_nba`; `americanfootball_nfl` also supported). Each sport keeps its own `data/<sport>/` and `reports/<sport>/` folders.
- Markets: moneyline (`h2h`), spreads and totals.
- Fair-price book: **Pinnacle** (`pinnacle`), confirmed available on my API plan.
- Books to bet at: **DraftKings, FanDuel, BetMGM** (`draftkings`, `fanduel`, `betmgm`).
- Save each raw API response to `data/<sport>/raw/` with a timestamp before processing it.

## 2. Odds conversions
- American to decimal, decimal to implied probability, and back.
- Test cases: -110 is 1.9091 decimal and 52.38% implied; +150 is 2.50 and 40.00%.

## 3. Devig methods (two-way markets)
Let `p1` and `p2` be the implied probabilities of the two sides, with `p1 + p2 > 1`.
- **Multiplicative:** `p1 / (p1 + p2)`
- **Additive:** `p1 - (p1 + p2 - 1) / 2`
- **Power:** find `k` so that `p1^k + p2^k = 1`; fair = `p1^k`
- **Shin:** solve for the insider share `z`; fair = Shin's formula

Test cases:
- -110 / -110 gives exactly 0.5 under every method.
- -150 / +130 (implied 0.6000 / 0.4348): multiplicative gives 0.5798 / 0.4202; additive gives 0.5826 / 0.4174.
- Every method's two fair probabilities sum to 1.

## 4. Worst-case fair price
For the side being bet, take the **lowest** fair probability across the four methods. That is the fair probability used for EV.

## 5. Finding bets
- Match each bet-book price to the sharp book's line for the same game, market and line number.
- EV per $1 = `fair_prob * (decimal_odds - 1) - (1 - fair_prob)`
- Flag the bet if EV is above `MIN_EV` in `config.R` (start at 0.02).
- Skip a market if the sharp line is missing, or older than `MAX_STALE_MINUTES`.

## 6. Stake size
Fractional Kelly using the worst-case fair probability. `KELLY_FRACTION` starts at 0.25. Cap each bet at 1% of `BANKROLL`.

## 7. Log and CLV
Append every flagged bet to `data/<sport>/bets.csv`: timestamp, game, market, side, line, book, price, fair probability (each method and worst case), EV and stake.

After the game starts, record the sharp book's closing line for each bet, devig it the same way, and calculate:
- **CLV** = fair probability at close minus implied probability of the price taken
- Result and profit, once the game is final

## 8. Report
A weekly summary (NFL weeks run Tuesday-Monday; other sports Monday-Sunday, US Eastern dates): number of bets, average EV at bet time, average CLV, share of bets with positive CLV, and profit. Include a chart of cumulative CLV.

## Build order
1. Conversions and devig functions, with tests
2. Odds API fetch with caching
3. Line matching and EV
4. Logging
5. Closing lines and CLV
6. Report
