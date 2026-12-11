# Sanity checks on config.R, run at the start of run.R.

check_settings <- function(cache_minutes, max_stale_minutes) {
  # A reused response keeps ageing; if it can be older than the stale limit,
  # every sharp line in it is dropped and no bet can be flagged. Strictly
  # less, because the line was already a little old when it was fetched.
  if (cache_minutes >= max_stale_minutes) {
    stop(sprintf("CACHE_MINUTES (%s) must be less than MAX_STALE_MINUTES (%s).",
                 cache_minutes, max_stale_minutes))
  }
  invisible(TRUE)
}
