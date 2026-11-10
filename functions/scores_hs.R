# Habitat services scores for every region and scenario year.
#
# Goals written to scores.csv: PRO, FIL, SEQ, and HS.
# Columns: goal, year, region, dimension, score.
# year is the scenario year.
#
# Four habitats are used: MANG, WETL, SEAG, and CORL.
# Each habitat has a condition layer, an area layer, and a trend layer.
#
# PRO, FIL, and SEQ use the same formula:
#   sum(value * weight * area) / sum(weight * area)
# Status uses habitat condition. Trend uses habitat trend.
# The weights come from habitat_service_weights, matched by habitat and service.
# Area does not change with the scenario year. Each area file has one year,
# and that area is used for every scenario year.
#
# A habitat is left out of both the top and the bottom when:
#   its weight is NA (this habitat is not part of the service),
#   its area is 0,
#   its area is missing,
#   or its condition or trend is missing.
# A missing area, condition, or trend is listed in the warnings.
# A blank weight is expected and is not a warning.
# An area of 0 or NA that still has a condition or trend score is a warning.
# Those area warnings are returned first.
# If no habitat remains, the score is NA.
#
# HS status is the mean of the PRO, FIL, and SEQ status scores.
# HS trend is the mean of the PRO, FIL, and SEQ trend scores.
# A missing subgoal is left out of that mean. If all three are NA, HS is NA.
#
# Only scenario years from start_scenario_year through scenario_year are saved.
# A later year on the scenario sheet, such as 2026, is not calculated.
#
# Running this function replaces only the PRO, FIL, SEQ, and HS rows.
# It returns a table of warnings to check.

scores_hs <- function(
  start_scenario_year,
  scenario_year,
  habitats = list(
    MANG = c(condition = "MANG_condition", area = "MANG_area", trend = "MANG_trend"),
    WETL = c(condition = "WETL_condition", area = "WETL_area", trend = "WETL_trend"),
    SEAG = c(condition = "SEAG_condition", area = "SEAG_area", trend = "SEAG_trend"),
    CORL = c(condition = "CORL_condition", area = "CORL_area", trend = "CORL_trend")
  ),
  services = c("PRO", "FIL", "SEQ"),
  weights_layer = "habitat_service_weights",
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

  # Weights are habitat by service. They are the same for every region.
  warnings <- list()
  weights <- read_hs_weights(weights_layer, layers_dir)
  if (is.null(weights)) {
    warnings[[length(warnings) + 1]] <- hs_warning(
      "HS", NA, NA, paste(weights_layer, "was not found")
    )
  }

  # Read condition, area, and trend for each habitat. A missing file is a warning.
  habitat_data <- list()
  for (habitat in names(habitats)) {
    for (kind in c("condition", "area", "trend")) {
      layer_id <- habitats[[habitat]][[kind]]
      habitat_data[[layer_id]] <- read_hs_layer(layer_id, layers_dir)
      if (is.null(habitat_data[[layer_id]])) {
        warnings[[length(warnings) + 1]] <- hs_warning(
          "HS", NA, NA, paste(layer_id, "was not found")
        )
      }
    }
  }

  regions <- paste0("region_", 1:9)
  scenario_years <- seq(start_scenario_year, scenario_year)
  # These are listed before the other warnings.
  area_warnings <- hs_area_score_warnings(
    habitat_data, habitats, scenario, regions, scenario_years
  )
  score_rows <- list()

  for (this_year in scenario_years) {
    # Condition and trend use a data year. Area does not.
    for (habitat in names(habitats)) {
      for (kind in c("condition", "trend")) {
        layer_id <- habitats[[habitat]][[kind]]
        warnings[[length(warnings) + 1]] <- hs_year_warning(
          scenario, habitat_data[[layer_id]], layer_id, this_year
        )
      }
    }

    for (region in regions) {
      service_status <- c()
      service_trend <- c()

      for (service in services) {
        status_result <- hs_service_score(
          habitat_data, habitats, weights, scenario,
          service, region, this_year, "condition"
        )
        trend_result <- hs_service_score(
          habitat_data, habitats, weights, scenario,
          service, region, this_year, "trend"
        )

        warnings <- c(warnings, status_result$warnings, trend_result$warnings)
        service_status <- c(service_status, status_result$score)
        service_trend <- c(service_trend, trend_result$score)

        score_rows[[length(score_rows) + 1]] <- hs_score_row(
          region, this_year, service, "status", status_result$score
        )
        score_rows[[length(score_rows) + 1]] <- hs_score_row(
          region, this_year, service, "trend", trend_result$score
        )

        status_shown <- round(status_result$score, 2)
        if (!is.na(status_shown) && (status_shown < 0 || status_shown > 100)) {
          warnings[[length(warnings) + 1]] <- hs_warning(
            service, this_year, region,
            paste("score is outside 0 to 100:", status_shown)
          )
        }
      }

      # HS is the mean of the three services. A missing service is left out.
      hs_status <- hs_mean(service_status)
      hs_trend <- hs_mean(service_trend)
      score_rows[[length(score_rows) + 1]] <- hs_score_row(
        region, this_year, "HS", "status", hs_status
      )
      score_rows[[length(score_rows) + 1]] <- hs_score_row(
        region, this_year, "HS", "trend", hs_trend
      )

      hs_shown <- round(hs_status, 2)
      if (!is.na(hs_shown) && (hs_shown < 0 || hs_shown > 100)) {
        warnings[[length(warnings) + 1]] <- hs_warning(
          "HS", this_year, region,
          paste("score is outside 0 to 100:", hs_shown)
        )
      }
    }
  }

  scores <- bind_rows(score_rows) %>%
    mutate(score = round(score, 2)) %>%
    arrange(region, year, dimension)

  save_hs_scores(scores, scores_file, goals = c(services, "HS"))
  message("Saved PRO, FIL, SEQ, and HS scores to ", scores_file)

  other_warnings <- bind_rows(warnings) %>%
    distinct() %>%
    arrange(year, region)
  report <- bind_rows(area_warnings, other_warnings)
  if (nrow(report) == 0) {
    message("No habitat services warnings.")
    return(empty_hs_warning())
  }

  message(nrow(report), " habitat services warning(s).")
  report
}

# One service score for one region and scenario year.
# value_kind is "condition" for status and "trend" for trend.
hs_service_score <- function(
  habitat_data, habitats, weights, scenario,
  service, region, this_year, value_kind
) {
  products <- c()
  weight_areas <- c()
  warnings <- list()

  for (habitat in names(habitats)) {
    value_layer <- habitats[[habitat]][[value_kind]]
    area_layer <- habitats[[habitat]][["area"]]
    weight <- hs_weight(weights, habitat, service)

    # This habitat is not part of this service.
    if (is.na(weight)) {
      next
    }

    area <- hs_area(habitat_data[[area_layer]], region)
    if (is.na(area)) {
      # The status pass records this. The trend pass uses the same area.
      if (value_kind == "condition") {
        warnings[[length(warnings) + 1]] <- hs_warning(
          service, this_year, region,
          paste(area_layer, "is missing for this region")
        )
      }
      next
    }

    # An area of 0 adds nothing to this service in this region.
    if (area == 0) {
      next
    }

    data_year <- hs_data_year(scenario, value_layer, this_year)
    value <- hs_score_in_year(habitat_data[[value_layer]], region, data_year)
    if (is.na(value)) {
      warnings[[length(warnings) + 1]] <- hs_warning(
        service, this_year, region,
        paste(value_layer, "is missing for this region")
      )
      next
    }

    products <- c(products, value * weight * area)
    weight_areas <- c(weight_areas, weight * area)
  }

  if (length(weight_areas) == 0 || sum(weight_areas) == 0) {
    return(list(score = NA_real_, warnings = warnings))
  }

  list(score = sum(products) / sum(weight_areas), warnings = warnings)
}

# A habitat whose area is 0 or missing, but which still has a condition or trend score.
# One row per habitat, region, and layer. These rows are shown before the other warnings.
hs_area_score_warnings <- function(
  habitat_data, habitats, scenario, regions, scenario_years
) {
  warnings <- list()

  for (habitat in names(habitats)) {
    area_layer <- habitats[[habitat]][["area"]]

    for (region in regions) {
      area <- hs_area(habitat_data[[area_layer]], region)
      if (!is.na(area) && area != 0) {
        next
      }

      area_text <- if (is.na(area)) "is missing" else "is 0"

      for (kind in c("condition", "trend")) {
        layer_id <- habitats[[habitat]][[kind]]
        years_with_score <- c()

        for (this_year in scenario_years) {
          data_year <- hs_data_year(scenario, layer_id, this_year)
          value <- hs_score_in_year(habitat_data[[layer_id]], region, data_year)
          if (!is.na(value)) {
            years_with_score <- c(years_with_score, this_year)
          }
        }

        if (length(years_with_score) == 0) {
          next
        }

        warnings[[length(warnings) + 1]] <- hs_warning(
          "HS", NA, region,
          paste0(
            area_layer, " ", area_text, " but ", layer_id,
            " has a score in ", paste(years_with_score, collapse = ", ")
          )
        )
      }
    }
  }

  bind_rows(warnings)
}

# The mean of the service scores. NA scores are left out.
# If every score is NA, the result is NA.
hs_mean <- function(service_scores) {
  if (all(is.na(service_scores))) {
    return(NA_real_)
  }
  mean(service_scores, na.rm = TRUE)
}

read_hs_layer <- function(layer_id, layers_dir) {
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

# habitat, service, and the weight stored in the score column.
read_hs_weights <- function(layer_id, layers_dir) {
  path <- file.path(layers_dir, paste0(layer_id, ".csv"))
  if (!file.exists(path)) {
    return(NULL)
  }

  read_csv(path, show_col_types = FALSE) %>%
    transmute(
      habitat = as.character(habitat),
      service = as.character(service),
      weight = as.numeric(score)
    )
}

hs_weight <- function(weights, habitat_name, service_name) {
  if (is.null(weights)) {
    return(NA_real_)
  }

  this_habitat <- habitat_name
  this_service <- service_name
  match <- weights %>%
    filter(habitat == this_habitat, service == this_service)

  if (nrow(match) == 0 || is.na(match$weight[1])) {
    return(NA_real_)
  }

  match$weight[1]
}

# The one area for this region. The year in the area file is not used.
hs_area <- function(data, region) {
  if (is.null(data)) {
    return(NA_real_)
  }

  match <- data %>%
    filter(rgn_id == region)

  if (nrow(match) == 0 || is.na(match$score[1])) {
    return(NA_real_)
  }

  match$score[1]
}

hs_data_year <- function(scenario, layer_id, this_year) {
  this_layer <- layer_id
  match <- scenario %>%
    filter(layer_id == this_layer, scenario_year == this_year)

  if (nrow(match) == 0 || is.na(match$data_year[1])) {
    return(NA_real_)
  }

  match$data_year[1]
}

hs_score_in_year <- function(data, region, data_year) {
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

hs_score_row <- function(region, this_year, goal, dimension, score) {
  tibble(
    goal = goal,
    year = this_year,
    region = region,
    dimension = dimension,
    score = score
  )
}

hs_year_warning <- function(scenario, data, layer_id, this_year) {
  data_year <- hs_data_year(scenario, layer_id, this_year)
  if (is.na(data_year)) {
    return(hs_warning("HS", this_year, NA, paste(layer_id, "has no data year")))
  }
  if (is.null(data)) {
    return(empty_hs_warning())
  }
  if (!(data_year %in% data$year)) {
    return(hs_warning(
      "HS", this_year, NA,
      paste0(layer_id, " data year ", data_year, " is not in the layer file")
    ))
  }

  empty_hs_warning()
}

# Replace only these goals. Leave every other goal as it is.
save_hs_scores <- function(new_scores, scores_file, goals) {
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

hs_warning <- function(goal, year, region, warning) {
  tibble(
    goal = as.character(goal),
    year = as.numeric(year),
    region = as.character(region),
    warning = warning
  )
}

empty_hs_warning <- function() {
  tibble(
    goal = character(),
    year = double(),
    region = character(),
    warning = character()
  )
}
