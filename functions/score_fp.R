# Food provisioning for every scenario year.
#
# scores.csv columns:
#   rgn_id, scenario_year, goal, dimension, score, n_years
#
# Data years are used only while looking up the input scores.
# They are not written out. One scenario year can use one data year for
# fisheries and a different data year for mariculture, so there is no
# single data year to store on the combined row.
#
# The loop is region, then scenario year. For each of those:
#   1. Look up the data year that fisheries uses for this scenario year.
#   2. Take that region's fisheries score in that data year.
#   3. Do the same for mariculture.
#   4. If both scores are present, add fisheries x its weight and
#      mariculture x its weight. Each weight comes from the same data year
#      as that sector's score. If only one score is present, use that score.
# After every status is filled in, the trend walks those scenario years
# again. See calc_trend().

if (!exists("calc_trend", mode = "function")) {
  source(here::here("functions", "calc_trend.R"))
}
if (!exists("standard_rgn_id", mode = "function")) {
  source(here::here("functions", "sync_layers.R"))
}

score_fp <- function(
  fisheries_layer = "fp_fisheries",
  mariculture_layer = "fp_mariculture",
  weights_layer = "fp_weights",
  n_trend_years = 5,
  min_years = 3,
  layers_registry = here::here("layers.csv"),
  layers_dir = here::here("layers"),
  scenario_file = here::here("scenario_data_years.csv")
) {
  needed <- c(fisheries_layer, mariculture_layer, weights_layer)
  found <- layer_paths(needed, layers_registry, layers_dir)
  missing <- needed[!needed %in% found$layer_id]

  if (length(missing) > 0) {
    message(
      "These layers are not in ", layers_registry, " with a file in ", layers_dir, ": ",
      paste(missing, collapse = ", ")
    )
    return(score_table())
  }
  if (!file.exists(scenario_file)) {
    message("Scenario years were not found at ", scenario_file)
    return(score_table())
  }

  scenario_map <- read_csv(scenario_file, show_col_types = FALSE) %>%
    mutate(
      data_year = suppressWarnings(as.numeric(data_year)),
      scenario_year = as.numeric(scenario_year)
    )

  fisheries <- read_layer_score(found, fisheries_layer)
  mariculture <- read_layer_score(found, mariculture_layer)
  weights <- read_layer_weights(found, weights_layer)

  # Report every scenario year listed for the goal or either sector.
  scenario_years <- scenario_map %>%
    filter(layer %in% c("fp", fisheries_layer, mariculture_layer)) %>%
    distinct(scenario_year) %>%
    arrange(scenario_year) %>%
    pull(scenario_year)

  regions <- sort(union(fisheries$rgn_id, mariculture$rgn_id))

  if (length(regions) == 0 || length(scenario_years) == 0) {
    return(score_table())
  }

  # --- status: one pass through each region and each scenario year ---
  status_rows <- list()

  for (region in regions) {
    for (this_scenario_year in scenario_years) {
      fisheries_score <- score_in_scenario_year(
        fisheries, scenario_map, fisheries_layer, region, this_scenario_year
      )
      mariculture_score <- score_in_scenario_year(
        mariculture, scenario_map, mariculture_layer, region, this_scenario_year
      )
      food_score <- combined_score_in_scenario_year(
        fisheries, mariculture, weights, scenario_map,
        fisheries_layer, mariculture_layer,
        region, this_scenario_year
      )

      status_rows[[length(status_rows) + 1]] <- status_row(region, this_scenario_year, "FIS", fisheries_score)
      status_rows[[length(status_rows) + 1]] <- status_row(region, this_scenario_year, "MAR", mariculture_score)
      status_rows[[length(status_rows) + 1]] <- status_row(region, this_scenario_year, "FP", food_score)
    }
  }

  status <- bind_rows(status_rows)

  # --- trend: a second pass, using the status scores just calculated ---
  bind_rows(
    add_trend(status, "FIS", n_trend_years, min_years),
    add_trend(status, "MAR", n_trend_years, min_years),
    add_trend(status, "FP", n_trend_years, min_years)
  )
}

# Fisheries or mariculture status for one region and one scenario year.
# The scenario table names the data year. The score file has the value.
score_in_scenario_year <- function(series, scenario_map, layer_id, region, this_scenario_year) {
  data_year <- data_year_for(scenario_map, layer_id, this_scenario_year)
  value_in_year(series, region, data_year, "score")
}

# Food provisioning status for one region and one scenario year.
#
# Both subgoals have a score:
#   fisheries score x w_fisheries, using the fisheries data year
#   plus
#   mariculture score x w_mariculture, using the mariculture data year
# Only fisheries has a score: the status is the fisheries score.
# Only mariculture has a score: the status is the mariculture score.
# Neither has a score: the status is NA.
combined_score_in_scenario_year <- function(
  fisheries,
  mariculture,
  weights,
  scenario_map,
  fisheries_layer,
  mariculture_layer,
  region,
  this_scenario_year
) {
  fisheries_score <- score_in_scenario_year(
    fisheries, scenario_map, fisheries_layer, region, this_scenario_year
  )
  mariculture_score <- score_in_scenario_year(
    mariculture, scenario_map, mariculture_layer, region, this_scenario_year
  )

  if (is.na(fisheries_score) && is.na(mariculture_score)) {
    return(NA_real_)
  }
  if (is.na(mariculture_score)) {
    return(fisheries_score)
  }
  if (is.na(fisheries_score)) {
    return(mariculture_score)
  }

  fisheries_data_year <- data_year_for(scenario_map, fisheries_layer, this_scenario_year)
  mariculture_data_year <- data_year_for(scenario_map, mariculture_layer, this_scenario_year)
  fisheries_weight <- value_in_year(weights, region, fisheries_data_year, "w_fisheries")
  mariculture_weight <- value_in_year(weights, region, mariculture_data_year, "w_mariculture")

  fisheries_part <- fisheries_score * fisheries_weight
  mariculture_part <- mariculture_score * mariculture_weight

  if (is.na(fisheries_part) && is.na(mariculture_part)) {
    return(NA_real_)
  }

  sum(c(fisheries_part, mariculture_part), na.rm = TRUE)
}

# Which data year does this layer use for this scenario year?
# A blank cell, or no row, means there is no data.
data_year_for <- function(scenario_map, layer_id, this_scenario_year) {
  match <- scenario_map %>%
    filter(layer == layer_id, scenario_year == this_scenario_year)

  if (nrow(match) == 0 || is.na(match$data_year[[1]])) {
    return(NA_real_)
  }

  match$data_year[[1]]
}

# One number from a layer, for one region and one data year.
value_in_year <- function(series, region, data_year, column) {
  if (is.na(data_year)) {
    return(NA_real_)
  }

  match <- series %>%
    filter(rgn_id == region, year == data_year)

  if (nrow(match) == 0 || is.na(match[[column]][[1]])) {
    return(NA_real_)
  }

  match[[column]][[1]]
}

status_row <- function(region, this_scenario_year, goal, score) {
  tibble(
    rgn_id = region,
    scenario_year = this_scenario_year,
    goal = goal,
    dimension = "status",
    score = score,
    n_years = NA_integer_
  )
}

# Keep the status rows for one goal, and add a trend row for each scenario year.
# The trend is the percent change of that goal's own status series.
add_trend <- function(status, goal_name, n_trend_years, min_years) {
  goal_status <- status %>%
    filter(goal == goal_name)

  trend <- goal_status %>%
    transmute(rgn_id, year = scenario_year, score) %>%
    calc_trend(n_trend_years = n_trend_years, min_years = min_years) %>%
    transmute(
      rgn_id,
      scenario_year = year,
      goal = goal_name,
      dimension = "trend",
      score,
      n_years
    )

  bind_rows(goal_status, trend)
}

score_table <- function() {
  tibble(
    rgn_id = character(),
    scenario_year = double(),
    goal = character(),
    dimension = character(),
    score = double(),
    n_years = integer()
  )
}

layer_paths <- function(layer_ids, layers_registry, layers_dir) {
  registry <- read_csv(layers_registry, show_col_types = FALSE)
  registry %>%
    filter(layer_id %in% layer_ids) %>%
    mutate(path = file.path(layers_dir, paste0(layer_id, ".csv"))) %>%
    filter(file.exists(path))
}

# Copied layers already use rgn_id, year, and score. See standardize_layer().
read_layer_score <- function(found, layer_id) {
  this_layer <- layer_id
  info <- found %>% filter(layer_id == this_layer)
  data <- read_csv(info$path, show_col_types = FALSE)
  missing <- setdiff(c("rgn_id", "year", "score"), names(data))

  if (length(missing) > 0) {
    stop(
      layer_id, " is missing ", paste(missing, collapse = ", "),
      ". Columns are: ", paste(names(data), collapse = ", "),
      call. = FALSE
    )
  }

  data %>%
    transmute(
      rgn_id = standard_rgn_id(rgn_id),
      year = year,
      score = score
    )
}

read_layer_weights <- function(found, layer_id) {
  this_layer <- layer_id
  info <- found %>% filter(layer_id == this_layer)
  data <- read_csv(info$path, show_col_types = FALSE)
  missing <- setdiff(c("rgn_id", "year", "w_fisheries", "w_mariculture"), names(data))

  if (length(missing) > 0) {
    stop(
      layer_id, " is missing ", paste(missing, collapse = ", "),
      ". Columns are: ", paste(names(data), collapse = ", "),
      call. = FALSE
    )
  }

  data %>%
    transmute(
      rgn_id = standard_rgn_id(rgn_id),
      year = year,
      w_fisheries = w_fisheries,
      w_mariculture = w_mariculture
    )
}
