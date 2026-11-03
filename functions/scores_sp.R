# Sense of place scores for every region and scenario year.
#
# Goals written to scores.csv: ICO, LSP, CCE, and SP.
# Columns: goal, year, region, dimension, score.
# year is the scenario year. Data years are used only to look up the inputs.
#
# Each subgoal is the score in its own layer and data year:
#   ICO from SP_ICO_scores, LSP from SP_LSP_scores, CCE from SP_CCE_scores.
# SP is the mean of those three scores.
# A missing score is left out of the mean, and that region is listed in the warnings.
# A layer with no file, or a blank data year, is still a missing score.
# If all three are NA, SP is NA.
# Trend is calculated separately for each subgoal and for SP.
# Fewer than 3 scores, or an oldest score of 0, gives NA.
#
# Only scenario years from start_scenario_year through scenario_year are saved.
# A later year on the scenario sheet, such as 2026, is not calculated.
#
# Running this function replaces only the ICO, LSP, CCE, and SP rows in scores.csv.
# It returns a table of warnings to check.

scores_sp <- function(
  start_scenario_year,
  scenario_year,
  n_trend_years = 5,
  sp_layers = c(
    ICO = "SP_ICO_scores",
    LSP = "SP_LSP_scores",
    CCE = "SP_CCE_scores"
  ),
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

  # Read the three layers. A missing file is a warning.
  sp_data <- list()
  warnings <- list()
  for (goal_name in names(sp_layers)) {
    layer_id <- sp_layers[[goal_name]]
    sp_data[[layer_id]] <- read_sp_layer(layer_id, layers_dir)
    if (is.null(sp_data[[layer_id]])) {
      warnings[[length(warnings) + 1]] <- sp_warning(goal_name, NA, NA, paste(layer_id, "was not found"))
    }
  }

  regions <- paste0("region_", 1:9)
  scenario_years <- seq(start_scenario_year, scenario_year)
  status_rows <- list()

  for (this_year in scenario_years) {
    for (goal_name in names(sp_layers)) {
      layer_id <- sp_layers[[goal_name]]
      warnings[[length(warnings) + 1]] <- sp_year_warning(
        scenario, sp_data[[layer_id]], layer_id, goal_name, this_year
      )
    }

    for (region in regions) {
      # One score from each layer, using that layer's data year.
      layer_scores <- c()
      for (goal_name in names(sp_layers)) {
        layer_id <- sp_layers[[goal_name]]
        data_year <- sp_data_year(scenario, layer_id, this_year)
        layer_score <- sp_score_in_year(sp_data[[layer_id]], region, data_year)
        layer_scores <- c(layer_scores, layer_score)

        status_rows[[length(status_rows) + 1]] <- sp_status_row(
          region, this_year, goal_name, layer_score
        )

        # A blank score, a missing file, or a blank data year.
        if (is.na(layer_score)) {
          warnings[[length(warnings) + 1]] <- sp_warning(
            goal_name, this_year, region,
            paste(layer_id, "is missing for this region")
          )
        }
        if (!is.na(layer_score) && (layer_score < 0 || layer_score > 100)) {
          warnings[[length(warnings) + 1]] <- sp_warning(
            goal_name, this_year, region,
            paste("score is outside 0 to 100:", round(layer_score, 2))
          )
        }
      }

      status_score <- sp_mean(layer_scores)
      status_rows[[length(status_rows) + 1]] <- sp_status_row(region, this_year, "SP", status_score)

      if (!is.na(status_score) && (status_score < 0 || status_score > 100)) {
        warnings[[length(warnings) + 1]] <- sp_warning(
          "SP", this_year, region,
          paste("score is outside 0 to 100:", round(status_score, 2))
        )
      }
    }
  }

  status <- bind_rows(status_rows)

  # A separate trend for each subgoal, and one for the SP mean.
  trend_rows <- list()
  for (goal_name in c(names(sp_layers), "SP")) {
    trend_rows[[length(trend_rows) + 1]] <- add_sp_trend(status, goal_name, n_trend_years)
  }
  trend <- bind_rows(trend_rows)

  scores <- bind_rows(status, trend) %>%
    mutate(score = round(score, 2)) %>%
    arrange(region, year, dimension)

  save_sp_scores(scores, scores_file, goals = c(names(sp_layers), "SP"))
  message("Saved ICO, LSP, CCE, and SP scores to ", scores_file)

  report <- bind_rows(warnings)
  if (nrow(report) == 0) {
    message("No sense of place warnings.")
    return(empty_sp_warning())
  }

  message(nrow(report), " sense of place warning(s).")
  report %>% arrange(year, region)
}

# The mean of the three scores. NA scores are left out.
# If every score is NA, the result is NA.
sp_mean <- function(layer_scores) {
  if (all(is.na(layer_scores))) {
    return(NA_real_)
  }
  mean(layer_scores, na.rm = TRUE)
}

read_sp_layer <- function(layer_id, layers_dir) {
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

sp_data_year <- function(scenario, layer_id, this_year) {
  this_layer <- layer_id
  match <- scenario %>%
    filter(layer_id == this_layer, scenario_year == this_year)

  if (nrow(match) == 0 || is.na(match$data_year[1])) {
    return(NA_real_)
  }

  match$data_year[1]
}

sp_score_in_year <- function(data, region, data_year) {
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

sp_status_row <- function(region, this_year, goal, score) {
  tibble(
    goal = goal,
    year = this_year,
    region = region,
    dimension = "status",
    score = score
  )
}

# Keep one goal's status rows and add a trend row for each scenario year.
add_sp_trend <- function(status, goal_name, n_trend_years) {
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

sp_year_warning <- function(scenario, data, layer_id, goal_name, this_year) {
  data_year <- sp_data_year(scenario, layer_id, this_year)
  if (is.na(data_year)) {
    return(sp_warning(goal_name, this_year, NA, paste(layer_id, "has no data year")))
  }
  if (is.null(data)) {
    return(empty_sp_warning())
  }
  if (!(data_year %in% data$year)) {
    return(sp_warning(
      goal_name, this_year, NA,
      paste0(layer_id, " data year ", data_year, " is not in the layer file")
    ))
  }

  empty_sp_warning()
}

# Replace only these goals. Leave every other goal as it is.
save_sp_scores <- function(new_scores, scores_file, goals) {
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

sp_warning <- function(goal, year, region, warning) {
  tibble(
    goal = as.character(goal),
    year = as.numeric(year),
    region = as.character(region),
    warning = warning
  )
}

empty_sp_warning <- function() {
  tibble(
    goal = character(),
    year = double(),
    region = character(),
    warning = character()
  )
}
