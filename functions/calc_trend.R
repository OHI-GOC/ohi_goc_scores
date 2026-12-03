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
#
# The same line also returns:
#   p_val: the two-sided p-value of the slope. This asks whether the
#          yearly change is distinguishable from zero.
#   trend_range: the first and last year that entered the line, such as "2018-2021".
# When the trend score is NA, p_val and trend_range are NA too.
# write_trend_significance() adds significant: "y" when p_val is 0.05 or
# smaller, "n" when a p-value is above 0.05, and NA when p_val is NA.
#
# Goal functions keep using score only. write_trend_significance() is what
# saves p_val and trend_range.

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
      
      result <- yearly_percent_change(window, min_years)
      
      rows[[length(rows) + 1]] <- tibble(
        rgn_id = region,
        year = end_year,
        score = result$score,
        p_val = result$p_val,
        trend_range = result$trend_range,
        n_years = nrow(window)
      )
    }
  }
  
  if (length(rows) == 0) {
    return(tibble(
      rgn_id = character(),
      year = double(),
      score = double(),
      p_val = double(),
      trend_range = character(),
      n_years = integer()
    ))
  }
  
  bind_rows(rows)
}

# Turn one window of scores into a percent, a p-value, and the years used.
# Any window that does not get a trend returns NA for all three.
yearly_percent_change <- function(window, min_years) {
  # Not enough scores, or every score is in the same year.
  if (nrow(window) < min_years || dplyr::n_distinct(window$year) < 2) {
    return(empty_trend_result())
  }
  
  # The slope is the average change in the score per year.
  fit <- lm(score ~ year, data = window)
  slope <- coef(fit)[["year"]]
  
  # Divide by the oldest score so the slope becomes a percent.
  # A starting score of 0 cannot be turned into a percent.
  oldest_score <- window$score[which.min(window$year)]
  if (is.na(oldest_score) || oldest_score == 0 || is.na(slope)) {
    return(empty_trend_result())
  }
  
  tibble(
    score = slope / oldest_score * 100,
    p_val = slope_p_value(fit),
    trend_range = sprintf("%d-%d", min(window$year), max(window$year))
  )
}

# Two-sided p-value for the year slope. NA when the line cannot support a test,
# which happens when the scores do not vary.
slope_p_value <- function(fit) {
  # A perfect line makes summary() warn. The p-value is still the one we want.
  coef_table <- suppressWarnings(summary(fit)$coefficients)
  if (!"year" %in% rownames(coef_table) || !"Pr(>|t|)" %in% colnames(coef_table)) {
    return(NA_real_)
  }
  
  p_val <- coef_table["year", "Pr(>|t|)"]
  if (length(p_val) != 1 || is.na(p_val)) {
    return(NA_real_)
  }
  
  p_val
}

empty_trend_result <- function() {
  tibble(
    score = NA_real_,
    p_val = NA_real_,
    trend_range = NA_character_
  )
}

# Write trend_significance.csv from the scores already saved in scores.csv.
#
# One row for every trend row. score is that saved trend score.
# p_val and trend_range come from calc_trend() on the saved status scores.
# Both are NA when the trend score is NA.
# significant is "y" when p_val is 0.05 or smaller, "n" when it is larger,
# and NA when p_val is NA.
#
# BD, PRO, FIL, SEQ, and HS for region_1 through region_9 are not calculated
# from status. Those rows keep the saved trend score, and p_val and
# trend_range stay NA. region_0 for those goals is calculated from its
# region_0 status scores, so those rows do get a p-value.
#
# scores.csv is not changed.
write_trend_significance <- function(
    scores_file = here::here("scores.csv"),
    significance_file = here::here("trend_significance.csv"),
    n_trend_years = 5,
    min_years = 3,
    supplied_trend_goals = c("BD", "PRO", "FIL", "SEQ", "HS")
) {
  if (!file.exists(scores_file)) {
    stop("Scores were not found at ", scores_file, call. = FALSE)
  }
  
  scores <- read_csv(scores_file, show_col_types = FALSE) %>%
    mutate(
      year = as.numeric(year),
      score = as.numeric(score)
    )
  
  trend <- scores %>%
    filter(dimension == "trend") %>%
    transmute(goal, year, region, dimension, score)
  
  status <- scores %>%
    filter(dimension == "status") %>%
    transmute(goal, region, year, status_score = score)
  
  # One regression per goal and region, skipping trends that were supplied.
  calculated <- trend %>%
    filter(!(goal %in% supplied_trend_goals & region != "region_0")) %>%
    distinct(goal, region)
  
  fitted <- list()
  for (i in seq_len(nrow(calculated))) {
    this_goal <- calculated$goal[i]
    this_region <- calculated$region[i]
    
    goal_status <- status %>%
      filter(goal == this_goal, region == this_region) %>%
      transmute(rgn_id = region, year = year, score = status_score)
    
    fitted[[length(fitted) + 1]] <- calc_trend(
      goal_status,
      n_trend_years = n_trend_years,
      min_years = min_years
    ) %>%
      transmute(
        goal = this_goal,
        year = year,
        region = rgn_id,
        p_val = p_val,
        trend_range = trend_range
      )
  }
  
  if (length(fitted) == 0) {
    fitted <- tibble(
      goal = character(),
      year = double(),
      region = character(),
      p_val = double(),
      trend_range = character()
    )
  } else {
    fitted <- bind_rows(fitted)
  }
  
  # Keep the saved trend score. Attach the test only where a line was fit.
  # A blank trend score keeps a blank p-value and a blank year range.
  significance <- trend %>%
    left_join(fitted, by = c("goal", "year", "region")) %>%
    mutate(
      p_val = as.numeric(p_val),
      trend_range = as.character(trend_range),
      p_val = if_else(is.na(score), NA_real_, p_val),
      trend_range = if_else(is.na(score), NA_character_, trend_range),
      significant = case_when(
        is.na(p_val) ~ NA_character_,
        p_val <= 0.05 ~ "y",
        TRUE ~ "n"
      )
    ) %>%
    select(goal, year, region, dimension, score, p_val, trend_range, significant)
  
  write_csv(significance, significance_file)
  message(
    "Saved ", nrow(significance), " trend rows to ", significance_file, ". ",
    sum(!is.na(significance$p_val)), " rows have a p-value."
  )
  invisible(significance)
}
