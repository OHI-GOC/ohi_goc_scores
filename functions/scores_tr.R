# Tourism and recreation scores for every region and scenario year.
#
# Goal written to scores.csv: TR.
# Columns: goal, year, region, dimension, score.
# year is the scenario year. Data years are used only to look up the inputs.
# The three components are not written as their own goals.
#
# TR status is the mean of three layers. Each layer uses its own data year:
#   TR_QUAN_scores, TR_QUAL_scores, TR_SUST_scores.
# A missing score is left out of the mean, and that region is listed in the warnings.
# If all three are NA, TR is NA.
# Trend is the yearly percent change of those TR status scores.
# Fewer than 3 scores, or an oldest score of 0, gives NA.
#
# Only scenario years from start_scenario_year through scenario_year are saved.
# A later year on the scenario sheet, such as 2026, is not calculated.
#
# Running this function replaces only the TR rows in scores.csv.
# It returns a table of warnings to check.

scores_tr <- function(
  start_scenario_year,
  scenario_year,
  n_trend_years = 5,
  tr_layers = c(
    "TR_QUAN_scores",
    "TR_QUAL_scores",
    "TR_SUST_scores"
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
  tr_data <- list()
  warnings <- list()
  for (layer_id in tr_layers) {
    tr_data[[layer_id]] <- read_tr_layer(layer_id, layers_dir)
    if (is.null(tr_data[[layer_id]])) {
      warnings[[length(warnings) + 1]] <- tr_warning("TR", NA, NA, paste(layer_id, "was not found"))
    }
  }

  regions <- paste0("region_", 1:9)
  scenario_years <- seq(start_scenario_year, scenario_year)
  status_rows <- list()

  for (this_year in scenario_years) {
    for (layer_id in tr_layers) {
      warnings[[length(warnings) + 1]] <- tr_year_warning(
        scenario, tr_data[[layer_id]], layer_id, this_year
      )
    }

    for (region in regions) {
      # One score from each layer, using that layer's data year.
      layer_scores <- c()
      for (layer_id in tr_layers) {
        data_year <- tr_data_year(scenario, layer_id, this_year)
        layer_score <- tr_score_in_year(tr_data[[layer_id]], region, data_year)
        layer_scores <- c(layer_scores, layer_score)

        # A blank score for this region. A missing file or data year is already reported.
        if (is.na(layer_score) && tr_component_was_expected(tr_data[[layer_id]], data_year)) {
          warnings[[length(warnings) + 1]] <- tr_warning(
            "TR", this_year, region,
            paste(layer_id, "is missing for this region")
          )
        }
      }

      status_score <- tr_mean(layer_scores)
      status_rows[[length(status_rows) + 1]] <- tr_status_row(region, this_year, status_score)

      if (!is.na(status_score) && (status_score < 0 || status_score > 100)) {
        warnings[[length(warnings) + 1]] <- tr_warning(
          "TR", this_year, region,
          paste("score is outside 0 to 100:", round(status_score, 2))
        )
      }
    }
  }

  status <- bind_rows(status_rows)

  # Trend uses only these status scores. Earlier scenario years are not added.
  trend <- calc_trend(
    status %>% transmute(rgn_id = region, year = year, score = score),
    n_trend_years = n_trend_years,
    min_years = 3
  ) %>%
    transmute(
      goal = "TR",
      year = year,
      region = rgn_id,
      dimension = "trend",
      score = score
    )

  scores <- bind_rows(status, trend) %>%
    mutate(score = round(score, 2)) %>%
    arrange(region, year, dimension)

  save_tr_scores(scores, scores_file)
  message("Saved TR scores to ", scores_file)

  report <- bind_rows(warnings)
  if (nrow(report) == 0) {
    message("No tourism and recreation warnings.")
    return(empty_tr_warning())
  }

  message(nrow(report), " tourism and recreation warning(s).")
  report %>% arrange(year, region)
}

# TRUE when this layer and data year were available, so a blank region score is a gap.
tr_component_was_expected <- function(data, data_year) {
  !is.null(data) && !is.na(data_year) && data_year %in% data$year
}

# The mean of the three scores. NA scores are left out.
# If every score is NA, the result is NA.
tr_mean <- function(layer_scores) {
  if (all(is.na(layer_scores))) {
    return(NA_real_)
  }
  mean(layer_scores, na.rm = TRUE)
}

# The copied TR layer, or NULL when the file is missing.
read_tr_layer <- function(layer_id, layers_dir) {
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

# The data year one layer uses for one scenario year.
tr_data_year <- function(scenario, layer_id, this_year) {
  this_layer <- layer_id
  match <- scenario %>%
    filter(layer_id == this_layer, scenario_year == this_year)

  if (nrow(match) == 0 || is.na(match$data_year[1])) {
    return(NA_real_)
  }

  match$data_year[1]
}

# One region's score in one data year.
tr_score_in_year <- function(data, region, data_year) {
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

tr_status_row <- function(region, this_year, score) {
  tibble(
    goal = "TR",
    year = this_year,
    region = region,
    dimension = "status",
    score = score
  )
}

# Warn once when this scenario year has no data year, or the year is not in the file.
tr_year_warning <- function(scenario, data, layer_id, this_year) {
  if (is.null(data)) {
    return(empty_tr_warning())
  }

  data_year <- tr_data_year(scenario, layer_id, this_year)
  if (is.na(data_year)) {
    return(tr_warning("TR", this_year, NA, paste(layer_id, "has no data year")))
  }
  if (!(data_year %in% data$year)) {
    return(tr_warning(
      "TR", this_year, NA,
      paste0(layer_id, " data year ", data_year, " is not in the layer file")
    ))
  }

  empty_tr_warning()
}

# Replace only the TR rows. Leave every other goal as it is.
save_tr_scores <- function(new_scores, scores_file) {
  if (file.exists(scores_file)) {
    existing <- read_csv(scores_file, show_col_types = FALSE)
    if ("goal" %in% names(existing)) {
      existing <- existing %>%
        filter(goal != "TR") %>%
        select(any_of(c("goal", "year", "region", "dimension", "score")))
      new_scores <- bind_rows(existing, new_scores)
    }
  }

  new_scores %>%
    select(goal, year, region, dimension, score) %>%
    write_csv(scores_file)
}

tr_warning <- function(goal, year, region, warning) {
  tibble(
    goal = as.character(goal),
    year = as.numeric(year),
    region = as.character(region),
    warning = warning
  )
}

empty_tr_warning <- function() {
  tibble(
    goal = character(),
    year = double(),
    region = character(),
    warning = character()
  )
}
