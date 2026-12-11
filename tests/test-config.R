test_that("cache must be shorter than the stale limit", {
  # A cached response ages while it is reused; if it can outlive the stale
  # limit, every sharp line in it is dropped and nothing can ever be flagged.
  expect_error(check_settings(cache_minutes = 10, max_stale_minutes = 5), "CACHE_MINUTES")
  expect_error(check_settings(cache_minutes = 5,  max_stale_minutes = 5), "CACHE_MINUTES")
  expect_silent(check_settings(cache_minutes = 4, max_stale_minutes = 5))
})

test_that("the shipped config.R passes check_settings", {
  env <- new.env()
  sys.source(file.path("..", "config.R"), envir = env)
  expect_silent(check_settings(env$CACHE_MINUTES, env$MAX_STALE_MINUTES))
})

test_that("data and report folders are separate per sport", {
  env <- new.env()
  sys.source(file.path("..", "config.R"), envir = env)
  for (p in c(env$RAW_DIR, env$BETS_FILE, env$OUTCOMES_FILE, env$REPORT_DIR)) {
    expect_match(p, env$SPORT, fixed = TRUE)
  }
})
