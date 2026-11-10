# Index scores and the region_0 averages.
#
# Rows added to scores.csv:
#   INDEX status and trend for region_1 through region_9.
#   Status and trend for region_0, for every goal and subgoal.
#   INDEX status and trend for region_0.
#
# INDEX uses only the nine goals: AO, BD, CW, FP, HS, LE, NP, SP, and TR.
# region_0 is calculated for those goals and for every subgoal as well.
# A missing status score is left out of the mean. If every score is missing, the mean is NA.
# Trend is the yearly percent change of the status scores just calculated.
# Fewer than 3 scores, or an oldest score of 0, gives NA.
#
# The existing region_1 through region_9 goal scores are left as they are.
# Running this function replaces the INDEX rows and the region_0 rows.
# It returns a table of warnings for status scores that were missing.

scores_index <- function(
  start_scenario_year,
  scenario_year,
  n_trend_years = 5,
  index_goals = c("AO", "BD", "CW", "FP", "HS", "LE", "NP", "SP", "TR"),
  scores_file = here::here("scores.csv")
) {
  if (!file.exists(scores_file)) {
    stop("Scores were not found at ", scores_file, call. = FALSE)
  }

  scores <- read_csv(scores_file, show_col_types = FALSE) %>%
    mutate(
      year = as.numeric(year),
      score = as.numeric(score)
    )

  regions <- paste0("region_", 1:9)
  scenario_years <- seq(start_scenario_year, scenario_year)
  # Every goal and subgoal already saved for the nine regions. INDEX is calculated below.
  all_goals <- scores %>%
    filter(region %in% regions, dimension == "status", goal != "INDEX") %>%
    distinct(goal) %>%
    arrange(goal) %>%
    pull(goal)
  warnings <- list()

  # 1. INDEX status for each region and year: the mean of the nine goal scores.
  index_status_rows <- list()
  for (region in regions) {
    for (this_year in scenario_years) {
      goal_scores <- c()
      for (goal_name in index_goals) {
        goal_score <- index_one_score(scores, goal_name, region, this_year)
        goal_scores <- c(goal_scores, goal_score)
        if (is.na(goal_score)) {
          warnings[[length(warnings) + 1]] <- index_warning(
            "INDEX", this_year, region,
            paste(goal_name, "is missing for this region")
          )
        }
      }
      index_status_rows[[length(index_status_rows) + 1]] <- index_row(
        "INDEX", this_year, region, "status", index_mean(goal_scores)
      )
    }
  }
  index_status <- bind_rows(index_status_rows)

  # 2. INDEX trend for each region, from that region's INDEX status scores.
  index_trend <- index_add_trend(index_status, "INDEX", n_trend_years)

  # 3. region_0 status for every goal and subgoal: the mean of the nine regions.
  region0_status_rows <- list()
  for (goal_name in all_goals) {
    for (this_year in scenario_years) {
      region_scores <- c()
      for (region in regions) {
        region_scores <- c(region_scores, index_one_score(scores, goal_name, region, this_year))
      }
      region0_status_rows[[length(region0_status_rows) + 1]] <- index_row(
        goal_name, this_year, "region_0", "status", index_mean(region_scores)
      )
    }
  }
  region0_status <- bind_rows(region0_status_rows)

  # 4. region_0 trend for every goal and subgoal, from its region_0 status scores.
  region0_trend_rows <- list()
  for (goal_name in all_goals) {
    one_goal <- region0_status %>%
      filter(goal == goal_name)
    region0_trend_rows[[length(region0_trend_rows) + 1]] <- index_add_trend(
      one_goal, goal_name, n_trend_years
    )
  }
  region0_trend <- bind_rows(region0_trend_rows)

  # 5. region_0 INDEX status: the mean of the nine region_0 goal scores.
  # Subgoal region_0 scores are saved, and they are not part of this mean.
  region0_index_rows <- list()
  for (this_year in scenario_years) {
    these_goals <- index_goals
    this_status <- region0_status %>%
      filter(year == this_year, goal %in% these_goals)
    region0_index_rows[[length(region0_index_rows) + 1]] <- index_row(
      "INDEX", this_year, "region_0", "status", index_mean(this_status$score)
    )
  }
  region0_index_status <- bind_rows(region0_index_rows)

  # 6. region_0 INDEX trend, from the region_0 INDEX status scores.
  region0_index_trend <- index_add_trend(region0_index_status, "INDEX", n_trend_years)

  new_scores <- bind_rows(
    index_status,
    index_trend,
    region0_status,
    region0_trend,
    region0_index_status,
    region0_index_trend
  ) %>%
    mutate(score = round(score, 2)) %>%
    arrange(goal, region, year, dimension)

  save_index_scores(new_scores, scores_file)
  message("Saved INDEX and region_0 scores to ", scores_file)

  report <- bind_rows(warnings)
  if (nrow(report) == 0) {
    message("No INDEX warnings.")
    return(empty_index_warning())
  }

  message(nrow(report), " INDEX warning(s).")
  report %>% arrange(year, region, warning)
}

# One goal's status score for one region and year.
index_one_score <- function(scores, goal_name, region_name, this_year) {
  this_goal <- goal_name
  this_region <- region_name
  match <- scores %>%
    filter(
      goal == this_goal,
      region == this_region,
      year == this_year,
      dimension == "status"
    )

  if (nrow(match) == 0 || is.na(match$score[1])) {
    return(NA_real_)
  }

  match$score[1]
}

# The mean of the scores. NA scores are left out.
# If every score is NA, the result is NA.
index_mean <- function(values) {
  if (length(values) == 0 || all(is.na(values))) {
    return(NA_real_)
  }
  mean(values, na.rm = TRUE)
}

index_row <- function(goal, this_year, region, dimension, score) {
  tibble(
    goal = goal,
    year = this_year,
    region = region,
    dimension = dimension,
    score = score
  )
}

# Trend for every region in a status table.
# The status table has columns goal, year, region, dimension, score.
index_add_trend <- function(status, goal_name, n_trend_years) {
  calc_trend(
    status %>% transmute(rgn_id = region, year = year, score = score),
    n_trend_years = n_trend_years,
    min_years = 3
  ) %>%
    transmute(
      goal = goal_name,
      year = year,
      region = rgn_id,
      dimension = "trend",
      score = score
    )
}

# Replace INDEX rows and region_0 rows. Leave the other scores as they are.
save_index_scores <- function(new_scores, scores_file) {
  existing <- read_csv(scores_file, show_col_types = FALSE)
  if ("goal" %in% names(existing)) {
    existing <- existing %>%
      filter(goal != "INDEX", region != "region_0") %>%
      select(any_of(c("goal", "year", "region", "dimension", "score")))
    new_scores <- bind_rows(existing, new_scores)
  }

  new_scores %>%
    select(goal, year, region, dimension, score) %>%
    write_csv(scores_file)
}

index_warning <- function(goal, year, region, warning) {
  tibble(
    goal = as.character(goal),
    year = as.numeric(year),
    region = as.character(region),
    warning = warning
  )
}

empty_index_warning <- function() {
  tibble(
    goal = character(),
    year = double(),
    region = character(),
    warning = character()
  )
}
