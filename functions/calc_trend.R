# Yearly percent change for every year in a score series.
#
# data columns: rgn_id, year, score.
#
# One region at a time. Inside a region, one year at a time, oldest to newest.
# For each year, fit a line to that year and the years just before it.
# The slope of that line, divided by the oldest score in the window, times 100,
# is the average percent change per year.
#
# n_trend_years is how long the window is.
# With n_trend_years = 5 and the year 2025, the window is 2021 through 2025.
# min_years is the smallest number of scores that still get a trend.
# Fewer scores, or an oldest score of 0, returns NA.

calc_trend <- function(data, n_trend_years = 5, min_years = 3) {
  rows <- list()
  regions <- sort(unique(data$rgn_id))

  for (region in regions) {
    region_scores <- data %>%
      filter(rgn_id == region) %>%
      arrange(year)

    years <- sort(unique(region_scores$year))

    for (end_year in years) {
      window_start <- end_year - n_trend_years + 1

      # Keep only the scores that fall inside this window.
      window <- region_scores %>%
        filter(year >= window_start, year <= end_year, !is.na(score))

      rows[[length(rows) + 1]] <- tibble(
        rgn_id = region,
        year = end_year,
        score = yearly_percent_change(window, min_years),
        n_years = nrow(window)
      )
    }
  }

  if (length(rows) == 0) {
    return(tibble(
      rgn_id = character(),
      year = double(),
      score = double(),
      n_years = integer()
    ))
  }

  bind_rows(rows)
}

# Turn one window of scores into one percent.
yearly_percent_change <- function(window, min_years) {
  # Not enough scores, or every score is in the same year.
  if (nrow(window) < min_years || dplyr::n_distinct(window$year) < 2) {
    return(NA_real_)
  }

  # The slope is the average change in the score per year.
  fit <- lm(score ~ year, data = window)
  slope <- coef(fit)[["year"]]

  # Divide by the oldest score so the slope becomes a percent.
  # A starting score of 0 cannot be turned into a percent.
  oldest_score <- window$score[which.min(window$year)]
  if (is.na(oldest_score) || oldest_score == 0) {
    return(NA_real_)
  }

  slope / oldest_score * 100
}
