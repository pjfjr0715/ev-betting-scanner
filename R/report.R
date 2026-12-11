# Weekly summary and cumulative CLV chart.

nfl_week_start <- function(time) {
  # NFL weeks run Thursday-Monday; start each week on Tuesday in US Eastern
  # time, so Monday Night Football (Tuesday ~01:15 UTC) stays in its week.
  local <- as.Date(format(time, "%Y-%m-%d", tz = "America/New_York"))
  wday  <- as.POSIXlt(local)$wday            # 0 = Sunday, 2 = Tuesday
  local - (wday - 2) %% 7
}

report_data <- function(log, outcomes) {
  log |>
    dplyr::select(bet_id, logged_at, commence_time, ev, stake) |>
    dplyr::left_join(dplyr::select(outcomes, bet_id, clv, result, profit), by = "bet_id") |>
    dplyr::mutate(week = nfl_week_start(commence_time))
}

safe_mean <- function(x) {
  # Mean of the known values; NA (not NaN) when there are none.
  x <- x[!is.na(x)]
  if (length(x) == 0) NA_real_ else mean(x)
}

summarise_bets <- function(data) {
  dplyr::summarise(data,
    bets          = dplyr::n(),
    avg_ev        = safe_mean(ev),
    bets_with_clv = sum(!is.na(clv)),
    avg_clv       = safe_mean(clv),
    pct_pos_clv   = safe_mean(clv > 0),
    graded        = sum(!is.na(result)),
    profit        = sum(profit, na.rm = TRUE)
  )
}

weekly_summary <- function(data) {
  weeks <- data |>
    dplyr::group_by(week) |>
    summarise_bets() |>
    dplyr::mutate(week = as.character(week))
  total <- dplyr::mutate(summarise_bets(dplyr::ungroup(data)), week = "Total")
  dplyr::bind_rows(weeks, total) |> dplyr::relocate(week)
}

cumulative_clv <- function(data) {
  data |>
    dplyr::filter(!is.na(clv)) |>
    dplyr::arrange(commence_time, logged_at, bet_id) |>
    dplyr::mutate(bet_number = dplyr::row_number(), cum_clv = cumsum(clv))
}

# Chart tokens from the dataviz reference palette (light surface).
CHART <- list(series = "#257de0", text = "#191919", text_2 = "#666666",
              grid = "#e7e7e7", surface = "#ffffff")

plot_cumulative_clv <- function(cum) {
  last <- dplyr::slice_tail(cum, n = 1)
  ggplot2::ggplot(cum, ggplot2::aes(bet_number, cum_clv * 100)) +
    # Zero reference: above it, bets are beating the close on aggregate.
    ggplot2::geom_hline(yintercept = 0, colour = CHART$text_2, linewidth = 0.4,
                        linetype = "64") +
    # Label at the right, under the line: every series starts near zero, so a
    # left-hand label would sit on the data.
    ggplot2::annotate("text", x = Inf, y = 0, label = "Break-even (0 pp)",
                      hjust = 1.05, vjust = 1.6, size = 3.2, colour = CHART$text_2) +
    ggplot2::geom_line(colour = CHART$series, linewidth = 0.7,
                       lineend = "round", linejoin = "round") +
    ggplot2::geom_point(data = last, colour = CHART$series, size = 2.5) +
    ggplot2::geom_text(data = last, ggplot2::aes(label = sprintf("%+.1f pp", cum_clv * 100)),
                       hjust = -0.25, size = 3.6, colour = CHART$text) +
    ggplot2::scale_x_continuous(breaks = scales::breaks_pretty(),
                                expand = ggplot2::expansion(mult = c(0.02, 0.12))) +
    ggplot2::labs(
      title = "Cumulative closing line value",
      subtitle = sprintf("Sum of CLV over %d bets in kickoff order; a rising line means beating the close",
                         nrow(cum)),
      x = "Bets (kickoff order)", y = "Cumulative CLV (percentage points)"
    ) +
    clv_theme()
}

clv_theme <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      plot.background    = ggplot2::element_rect(fill = CHART$surface, colour = NA),
      panel.grid.minor   = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = CHART$grid, linewidth = 0.25),
      plot.title         = ggplot2::element_text(colour = CHART$text, face = "bold"),
      plot.subtitle      = ggplot2::element_text(colour = CHART$text_2),
      axis.title         = ggplot2::element_text(colour = CHART$text_2),
      axis.text          = ggplot2::element_text(colour = CHART$text_2)
    )
}

write_report <- function(log, outcomes, dir = REPORT_DIR) {
  data    <- report_data(log, outcomes)
  summary <- weekly_summary(data)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(summary, file.path(dir, "weekly_summary.csv"), na = "")
  cum <- cumulative_clv(data)
  if (nrow(cum) > 0) {
    ggplot2::ggsave(file.path(dir, "cumulative_clv.png"), plot_cumulative_clv(cum),
                    width = 8, height = 4.5, dpi = 150, bg = CHART$surface)
  }
  invisible(summary)
}
