# Food provisioning scores for every region and scenario year.
#
# Goals written to scores.csv: FIS, MAR, and FP.
# Columns: goal, year, region, dimension, score.
# year is the scenario year. Data years are used only to look up the inputs.
#
# For one region and one scenario year:
#   1. FIS status is the fisheries score in the fisheries data year.
#   2. MAR status is the mariculture score in the mariculture data year.
#   3. The fisheries weight is the score in FP_fis_weights, in the weights data year.
#      The mariculture weight is 1 minus that score.
#   4. If both scores exist and the weight exists,
#      FP = fisheries x fisheries weight + mariculture x mariculture weight.
#      If one score is NA, FP is the score that remains.
#      If both scores are NA, FP is NA.
#      If the weight is NA while both scores exist, FP is NA.
#   5. Trend is the yearly percent change of that goal's status scores.
#      Fewer than 3 scores, or an oldest score of 0, gives NA.
#
# Only scenario years from start_scenario_year through scenario_year are saved.
# A later year on the scenario sheet, such as 2026, is not calculated.
#
# Running this function replaces the FIS, MAR, and FP rows in scores.csv.
# It returns a table of warnings to check.

scores_fp <- function(
  start_scenario_year,
  scenario_year,
  n_trend_years = 5,
  fisheries_layer = "FIS_scores",
  mariculture_layer = "MAR_scores",
  weights_layer = "FP_fis_weights",
  layers_dir = here::here("layers"),
  scenario_file = here::here("scenario_data_years.csv"),
  scores_file = here::here("scores.csv")
) {
  if (!file.exists(scenario_file)) {
    stop("Scenario years were not found at ", scenario_file, call. = FALSE)
  }

  scenario <- read_csv(scenario_file, show_col_types = FALSE) %>%
    mutate(
      data_year = suppressWarnings(as.numeric(data_year)),
      scenario_year = as.numeric(scenario_year)
    )

  # Read each layer. A missing file is a warning, and its scores stay NA.
  fisheries <- read_goal_layer(fisheries_layer, layers_dir)
  mariculture <- read_goal_layer(mariculture_layer, layers_dir)
  weights <- read_goal_layer(weights_layer, layers_dir)

  warnings <- list()
  if (is.null(fisheries)) {
    warnings[[length(warnings) + 1]] <- fp_warning("FIS", NA, NA, "layer file was not found")
  }
  if (is.null(mariculture)) {
    warnings[[length(warnings) + 1]] <- fp_warning("MAR", NA, NA, "layer file was not found")
  }
  if (is.null(weights)) {
    warnings[[length(warnings) + 1]] <- fp_warning("FP", NA, NA, "layer file was not found")
  }

  regions <- paste0("region_", 1:9)
  scenario_years <- seq(start_scenario_year, scenario_year)
  status_rows <- list()

  # Check the scenario table once per year, before walking the regions.
  for (this_year in scenario_years) {
    warnings[[length(warnings) + 1]] <- year_warnings(
      scenario, this_year,
      fisheries, fisheries_layer, "FIS",
      mariculture, mariculture_layer, "MAR",
      weights, weights_layer
    )
  }

  # --- status: one region, then one scenario year ---
  for (region in regions) {
    for (this_year in scenario_years) {
      fisheries_year <- data_year_for(scenario, fisheries_layer, this_year)
      mariculture_year <- data_year_for(scenario, mariculture_layer, this_year)
      weights_year <- data_year_for(scenario, weights_layer, this_year)

      fisheries_score <- score_in_year(fisheries, region, fisheries_year)
      mariculture_score <- score_in_year(mariculture, region, mariculture_year)
      fisheries_weight <- score_in_year(weights, region, weights_year)

      food_score <- food_status(fisheries_score, mariculture_score, fisheries_weight)

      status_rows[[length(status_rows) + 1]] <- status_row(region, this_year, "FIS", fisheries_score)
      status_rows[[length(status_rows) + 1]] <- status_row(region, this_year, "MAR", mariculture_score)
      status_rows[[length(status_rows) + 1]] <- status_row(region, this_year, "FP", food_score)

      warnings[[length(warnings) + 1]] <- score_warnings(
        region, this_year,
        fisheries_score, mariculture_score, fisheries_weight, food_score
      )
    }
  }

  status <- bind_rows(status_rows)

  # Trend uses the status scores only. Years before start_scenario_year are not added.
  trend <- bind_rows(
    add_fp_trend(status, "FIS", n_trend_years),
    add_fp_trend(status, "MAR", n_trend_years),
    add_fp_trend(status, "FP", n_trend_years)
  )

  scores <- bind_rows(status, trend) %>%
    mutate(score = round(score, 2)) %>%
    arrange(match(goal, c("FIS", "MAR", "FP")), region, year, dimension)

  save_goal_scores(scores, scores_file, c("FIS", "MAR", "FP"))
  message("Saved FIS, MAR, and FP scores to ", scores_file)

  report <- bind_rows(warnings)
  if (nrow(report) == 0) {
    message("No food provisioning warnings.")
    return(empty_fp_warning())
  }

  message(nrow(report), " food provisioning warning(s).")
  report %>% arrange(goal, year, region)
}

# One copied layer, or NULL when the file is missing.
read_goal_layer <- function(layer_id, layers_dir) {
  path <- file.path(layers_dir, paste0(layer_id, ".csv"))
  if (!file.exists(path)) {
    return(NULL)
  }

  read_csv(path, show_col_types = FALSE) %>%
    transmute(
      rgn_id = as.character(rgn_id),
      year = as.numeric(year),
      score = as.numeric(score)
    )
}

# The data year this layer uses for one scenario year.
# NA means the scenario sheet has no year for it.
data_year_for <- function(scenario, layer_id, this_year) {
  this_layer <- layer_id
  match <- scenario %>%
    filter(layer_id == this_layer, scenario_year == this_year)

  if (nrow(match) == 0 || is.na(match$data_year[1])) {
    return(NA_real_)
  }

  match$data_year[1]
}

# One score for one region in one data year.
score_in_year <- function(data, region, data_year) {
  if (is.null(data) || is.na(data_year)) {
    return(NA_real_)
  }

  match <- data %>%
    filter(rgn_id == region, year == data_year)

  if (nrow(match) == 0 || is.na(match$score[1])) {
    return(NA_real_)
  }

  match$score[1]
}

# FP status from the two scores and the fisheries weight.
food_status <- function(fisheries_score, mariculture_score, fisheries_weight) {
  if (is.na(fisheries_score) && is.na(mariculture_score)) {
    return(NA_real_)
  }
  if (is.na(fisheries_score)) {
    return(mariculture_score)
  }
  if (is.na(mariculture_score)) {
    return(fisheries_score)
  }
  if (is.na(fisheries_weight)) {
    return(NA_real_)
  }

  mariculture_weight <- 1 - fisheries_weight
  fisheries_score * fisheries_weight + mariculture_score * mariculture_weight
}

status_row <- function(region, this_year, goal, score) {
  tibble(
    goal = goal,
    year = this_year,
    region = region,
    dimension = "status",
    score = score
  )
}

# Keep one goal's status rows and add a trend row for each scenario year.
add_fp_trend <- function(status, goal_name, n_trend_years) {
  goal_status <- status %>%
    filter(goal == goal_name) %>%
    transmute(rgn_id = region, year = year, score = score)

  calc_trend(goal_status, n_trend_years = n_trend_years, min_years = 3) %>%
    transmute(
      goal = goal_name,
      year = year,
      region = rgn_id,
      dimension = "trend",
      score = score
    )
}

# Warnings that apply once per scenario year, not once per region.
year_warnings <- function(
  scenario, this_year,
  fisheries, fisheries_layer, fisheries_goal,
  mariculture, mariculture_layer, mariculture_goal,
  weights, weights_layer
) {
  bind_rows(
    layer_year_warning(scenario, fisheries, fisheries_layer, fisheries_goal, this_year),
    layer_year_warning(scenario, mariculture, mariculture_layer, mariculture_goal, this_year),
    layer_year_warning(scenario, weights, weights_layer, "FP", this_year)
  )
}

layer_year_warning <- function(scenario, data, layer_id, goal, this_year) {
  # The file itself is already reported. Do not also list every year.
  if (is.null(data)) {
    return(empty_fp_warning())
  }

  data_year <- data_year_for(scenario, layer_id, this_year)
  if (is.na(data_year)) {
    return(fp_warning(goal, this_year, NA, paste(layer_id, "has no data year")))
  }
  if (!(data_year %in% data$year)) {
    return(fp_warning(
      goal, this_year, NA,
      paste0(layer_id, " data year ", data_year, " is not in the layer file")
    ))
  }

  empty_fp_warning()
}

# A score outside 0 to 100, or a weight outside 0 to 1.
score_warnings <- function(
  region, this_year,
  fisheries_score, mariculture_score, fisheries_weight, food_score
) {
  rows <- list()

  rows[[length(rows) + 1]] <- range_warning("FIS", this_year, region, fisheries_score, 0, 100)
  rows[[length(rows) + 1]] <- range_warning("MAR", this_year, region, mariculture_score, 0, 100)
  rows[[length(rows) + 1]] <- range_warning("FP", this_year, region, food_score, 0, 100)

  if (!is.na(fisheries_score) && !is.na(mariculture_score) && is.na(fisheries_weight)) {
    rows[[length(rows) + 1]] <- fp_warning(
      "FP", this_year, region,
      "both scores exist, but the fisheries weight is NA"
    )
  }
  if (!is.na(fisheries_weight) && (fisheries_weight < 0 || fisheries_weight > 1)) {
    rows[[length(rows) + 1]] <- fp_warning(
      "FP", this_year, region,
      paste("fisheries weight is outside 0 to 1:", fisheries_weight)
    )
  }

  bind_rows(rows)
}

range_warning <- function(goal, this_year, region, score, low, high) {
  if (is.na(score) || (score >= low && score <= high)) {
    return(empty_fp_warning())
  }

  fp_warning(
    goal, this_year, region,
    paste0("score is outside ", low, " to ", high, ": ", round(score, 2))
  )
}

# Replace only these goals. Leave every other goal in scores.csv as it is.
save_goal_scores <- function(new_scores, scores_file, goals) {
  if (file.exists(scores_file)) {
    existing <- read_csv(scores_file, show_col_types = FALSE)
    if ("goal" %in% names(existing)) {
      existing <- existing %>%
        filter(!goal %in% goals) %>%
        select(any_of(c("goal", "year", "region", "dimension", "score")))
      new_scores <- bind_rows(existing, new_scores)
    }
  }

  new_scores %>%
    select(goal, year, region, dimension, score) %>%
    write_csv(scores_file)
}

fp_warning <- function(goal, year, region, warning) {
  tibble(
    goal = as.character(goal),
    year = as.numeric(year),
    region = as.character(region),
    warning = warning
  )
}

empty_fp_warning <- function() {
  tibble(
    goal = character(),
    year = double(),
    region = character(),
    warning = character()
  )
}
