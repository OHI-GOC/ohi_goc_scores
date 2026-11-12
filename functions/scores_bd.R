# Biodiversity scores for every region and scenario year.
#
# Goal written to scores.csv: BD.
# Columns: goal, year, region, dimension, score.
# year is the scenario year. Data years are used only to look up the inputs.
# The habitats are not written as their own goals.
#
# The habitats are MANG, WETL, SEAG, CORL, ROKR, OCEA, RHOD, CSOF, and DSOF.
# Each habitat is read from {habitat}_condition and {habitat}_trend.
#
# BD status is the mean of the habitat condition scores.
# Each habitat uses its own data year.
# BD trend is the mean of the habitat trend scores for those same habitats.
# The trend values are used directly. The status series is not used to calculate trend.
# A missing score is left out of the mean, and that region is listed in the warnings.
# If every habitat is NA, BD is NA.
# Area is not used. A habitat with an area of 0 still counts when it has a score.
#
# Only scenario years from start_scenario_year through scenario_year are saved.
# A later year on the scenario sheet, such as 2026, is not calculated.
#
# Running this function replaces only the BD rows in scores.csv.
# It returns a table of warnings to check.

scores_bd <- function(
  start_scenario_year,
  scenario_year,
  habitats = list(
    MANG = c(condition = "MANG_condition", trend = "MANG_trend"),
    WETL = c(condition = "WETL_condition", trend = "WETL_trend"),
    SEAG = c(condition = "SEAG_condition", trend = "SEAG_trend"),
    CORL = c(condition = "CORL_condition", trend = "CORL_trend"),
    ROKR = c(condition = "ROKR_condition", trend = "ROKR_trend"),
    OCEA = c(condition = "OCEA_condition", trend = "OCEA_trend"),
    RHOD = c(condition = "RHOD_condition", trend = "RHOD_trend"),
    CSOF = c(condition = "CSOF_condition", trend = "CSOF_trend"),
    DSOF = c(condition = "DSOF_condition", trend = "DSOF_trend")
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

  # Read condition and trend for each habitat. A missing file is a warning.
  habitat_data <- list()
  warnings <- list()
  for (habitat in names(habitats)) {
    for (kind in c("condition", "trend")) {
      layer_id <- habitats[[habitat]][[kind]]
      habitat_data[[layer_id]] <- read_bd_layer(layer_id, layers_dir)
      if (is.null(habitat_data[[layer_id]])) {
        warnings[[length(warnings) + 1]] <- bd_warning(
          "BD", NA, NA, paste(layer_id, "was not found")
        )
      }
    }
  }

  regions <- paste0("region_", 1:9)
  scenario_years <- seq(start_scenario_year, scenario_year)
  score_rows <- list()

  for (this_year in scenario_years) {
    for (habitat in names(habitats)) {
      for (kind in c("condition", "trend")) {
        layer_id <- habitats[[habitat]][[kind]]
        warnings[[length(warnings) + 1]] <- bd_year_warning(
          scenario, habitat_data[[layer_id]], layer_id, this_year
        )
      }
    }

    for (region in regions) {
      condition_scores <- c()
      trend_scores <- c()

      for (habitat in names(habitats)) {
        for (kind in c("condition", "trend")) {
          layer_id <- habitats[[habitat]][[kind]]
          data_year <- bd_data_year(scenario, layer_id, this_year)
          layer_score <- bd_score_in_year(habitat_data[[layer_id]], region, data_year)

          if (kind == "condition") {
            condition_scores <- c(condition_scores, layer_score)
          } else {
            trend_scores <- c(trend_scores, layer_score)
          }

          # A blank score for this region. A missing file or data year is already reported.
          if (is.na(layer_score) && bd_score_was_expected(habitat_data[[layer_id]], data_year)) {
            warnings[[length(warnings) + 1]] <- bd_warning(
              "BD", this_year, region,
              paste(layer_id, "is missing for this region")
            )
          }
        }
      }

      status_score <- bd_mean(condition_scores)
      trend_score <- bd_mean(trend_scores)
      score_rows[[length(score_rows) + 1]] <- bd_score_row(
        region, this_year, "status", status_score
      )
      score_rows[[length(score_rows) + 1]] <- bd_score_row(
        region, this_year, "trend", trend_score
      )

      if (!is.na(status_score) && (status_score < 0 || status_score > 100)) {
        warnings[[length(warnings) + 1]] <- bd_warning(
          "BD", this_year, region,
          paste("score is outside 0 to 100:", round(status_score, 2))
        )
      }
    }
  }

  scores <- bind_rows(score_rows) %>%
    mutate(score = round(score, 2)) %>%
    arrange(region, year, dimension)

  save_bd_scores(scores, scores_file)
  message("Saved BD scores to ", scores_file)

  report <- bind_rows(warnings)
  if (nrow(report) == 0) {
    message("No biodiversity warnings.")
    return(empty_bd_warning())
  }

  message(nrow(report), " biodiversity warning(s).")
  report %>% arrange(year, region)
}

# TRUE when this layer and data year were available, so a blank region score is a gap.
bd_score_was_expected <- function(data, data_year) {
  !is.null(data) && !is.na(data_year) && data_year %in% data$year
}

# The mean of the habitat scores. NA scores are left out.
# If every score is NA, the result is NA.
bd_mean <- function(habitat_scores) {
  if (all(is.na(habitat_scores))) {
    return(NA_real_)
  }
  mean(habitat_scores, na.rm = TRUE)
}

read_bd_layer <- function(layer_id, layers_dir) {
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

bd_data_year <- function(scenario, layer_id, this_year) {
  this_layer <- layer_id
  match <- scenario %>%
    filter(layer_id == this_layer, scenario_year == this_year)

  if (nrow(match) == 0 || is.na(match$data_year[1])) {
    return(NA_real_)
  }

  match$data_year[1]
}

bd_score_in_year <- function(data, region, data_year) {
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

bd_score_row <- function(region, this_year, dimension, score) {
  tibble(
    goal = "BD",
    year = this_year,
    region = region,
    dimension = dimension,
    score = score
  )
}

bd_year_warning <- function(scenario, data, layer_id, this_year) {
  data_year <- bd_data_year(scenario, layer_id, this_year)
  if (is.na(data_year)) {
    return(bd_warning("BD", this_year, NA, paste(layer_id, "has no data year")))
  }
  if (is.null(data)) {
    return(empty_bd_warning())
  }
  if (!(data_year %in% data$year)) {
    return(bd_warning(
      "BD", this_year, NA,
      paste0(layer_id, " data year ", data_year, " is not in the layer file")
    ))
  }

  empty_bd_warning()
}

# Replace only the BD rows. Leave every other goal as it is.
save_bd_scores <- function(new_scores, scores_file) {
  if (file.exists(scores_file)) {
    existing <- read_csv(scores_file, show_col_types = FALSE)
    if ("goal" %in% names(existing)) {
      existing <- existing %>%
        filter(goal != "BD") %>%
        select(any_of(c("goal", "year", "region", "dimension", "score")))
      new_scores <- bind_rows(existing, new_scores)
    }
  }

  new_scores %>%
    select(goal, year, region, dimension, score) %>%
    write_csv(scores_file)
}

bd_warning <- function(goal, year, region, warning) {
  tibble(
    goal = as.character(goal),
    year = as.numeric(year),
    region = as.character(region),
    warning = warning
  )
}

empty_bd_warning <- function() {
  tibble(
    goal = character(),
    year = double(),
    region = character(),
    warning = character()
  )
}
