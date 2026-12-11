# Project rules for Claude Code

This project finds +EV bets (the sport is set by `SPORT` in `config.R`, currently NBA) by comparing sportsbook prices to a devigged fair price. Read `SPEC.md` before starting any task.

## How to work
- Plan first. For any change bigger than a few lines, describe the plan and wait for my OK.
- Write the test before the code for anything involving odds math.
- Run every test after every change, and show me the result.
- Keep functions small, with one job each. Explain any non-obvious choice in a short comment.
- When you finish a task, tell me what changed and suggest a commit message. I make the commits.

## Hard rules
- Never put the API key in any file. Read it with `Sys.getenv("ODDS_API_KEY")`. It lives in `.Renviron`, which must stay in `.gitignore`.
- Never change the devig or EV math without a test proving the new result is right.
- Never compare prices on different line numbers (for example, -3 at one book and -3.5 at another).
- Never treat a bet as +EV unless it beats the fair price under every devig method (the worst-case rule in SPEC.md).
- Don't use win/loss results to judge the system until there are thousands of bets. Use closing line value (CLV).
- Keep API usage low: cache responses, and never call the API inside a loop over games or books.

## Tech
- R, using dplyr, tidyr, purrr, readr, httr2 and testthat.
- Settings go in `config.R`. Run everything with `source("run.R")`. Tests are in `tests/`.
