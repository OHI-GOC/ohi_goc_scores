# Natural products scores for every region and scenario year.
#
# Goal written to scores.csv: NP.
# Columns: goal, year, region, dimension, score.
# year is the scenario year. Data years are used only to look up the inputs.
# The four products are not written as their own goals.
#
# NP status is the mean of four product layers. Each product uses its own data year:
#   NP_FOFM_scores, NP_ORNA_scores, NP_RESD_scores, NP_MINE_scores.
# A product with no score is not in that region, so it is left out of the mean.
# That is not a warning. A score of 0 is a real score and is included.
# If every product is NA, NP is NA.
# Trend is the yearly percent change of those NP status scores.
# Fewer than 3 scores, or an oldest score of 0, gives NA.
#
# Only scenario years from start_scenario_year through scenario_year are saved.
# A later year on the scenario sheet, such as 2026, is not calculated.
#
# Running this function replaces only the NP rows in scores.csv.
# It returns a table of warnings to check.

scores_np <- function(
  start_scenario_year,
  scenario_year,
  n_trend_years = 5,
  np_layers = c(
    "NP_FOFM_scores",
    "NP_ORNA_scores",
    "NP_RESD_scores",
    "NP_MINE_scores"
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

  # Read the four product layers. A missing file is a warning.
  np_data <- list()
  warnings <- list()
  for (layer_id in np_layers) {
    np_data[[layer_id]] <- read_np_layer(layer_id, layers_dir)
    if (is.null(np_data[[layer_id]])) {
      warnings[[length(warnings) + 1]] <- np_warning(
        "NP", NA, NA, paste(layer_id, "was not found")
      )
    }
  }

  regions <- paste0("region_", 1:9)
  scenario_years <- seq(start_scenario_year, scenario_year)
  status_rows <- list()

  for (this_year in scenario_years) {
    for (layer_id in np_layers) {
      warnings[[length(warnings) + 1]] <- np_year_warning(
        scenario, np_data[[layer_id]], layer_id, this_year
      )
    }

    for (region in regions) {
      # One score from each product, using that product's data year.
      # A blank score means the product is not in this region, so it is left out.
      product_scores <- c()
      for (layer_id in np_layers) {
        data_year <- np_data_year(scenario, layer_id, this_year)
        product_score <- np_score_in_year(np_data[[layer_id]], region, data_year)
        product_scores <- c(product_scores, product_score)
      }

      status_score <- np_mean(product_scores)
      status_rows[[length(status_rows) + 1]] <- np_status_row(region, this_year, status_score)

      if (is.na(status_score)) {
        warnings[[length(warnings) + 1]] <- np_warning(
          "NP", this_year, region, "no products in this region"
        )
      }

      if (!is.na(status_score) && (status_score < 0 || status_score > 100)) {
        warnings[[length(warnings) + 1]] <- np_warning(
          "NP", this_year, region,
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
      goal = "NP",
      year = year,
      region = rgn_id,
      dimension = "trend",
      score = score
    )

  scores <- bind_rows(status, trend) %>%
    mutate(score = round(score, 2)) %>%
    arrange(region, year, dimension)

  save_np_scores(scores, scores_file)
  message("Saved NP scores to ", scores_file)

  report <- bind_rows(warnings)
  if (nrow(report) == 0) {
    message("No natural products warnings.")
    return(empty_np_warning())
  }

  message(nrow(report), " natural products warning(s).")
  report %>% arrange(year, region)
}

# The mean of the product scores. Products with no score are left out.
# If every product is NA, the result is NA.
np_mean <- function(product_scores) {
  if (all(is.na(product_scores))) {
    return(NA_real_)
  }
  mean(product_scores, na.rm = TRUE)
}

# The copied product layer, or NULL when the file is missing.
read_np_layer <- function(layer_id, layers_dir) {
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

# The data year one product uses for one scenario year.
np_data_year <- function(scenario, layer_id, this_year) {
  this_layer <- layer_id
  match <- scenario %>%
    filter(layer_id == this_layer, scenario_year == this_year)

  if (nrow(match) == 0 || is.na(match$data_year[1])) {
    return(NA_real_)
  }

  match$data_year[1]
}

# One region's product score in one data year.
np_score_in_year <- function(data, region, data_year) {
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

np_status_row <- function(region, this_year, score) {
  tibble(
    goal = "NP",
    year = this_year,
    region = region,
    dimension = "status",
    score = score
  )
}

# Warn once when this scenario year has no data year, or the year is not in the file.
np_year_warning <- function(scenario, data, layer_id, this_year) {
  if (is.null(data)) {
    return(empty_np_warning())
  }

  data_year <- np_data_year(scenario, layer_id, this_year)
  if (is.na(data_year)) {
    return(np_warning("NP", this_year, NA, paste(layer_id, "has no data year")))
  }
  if (!(data_year %in% data$year)) {
    return(np_warning(
      "NP", this_year, NA,
      paste0(layer_id, " data year ", data_year, " is not in the layer file")
    ))
  }

  empty_np_warning()
}

# Replace only the NP rows. Leave every other goal as it is.
save_np_scores <- function(new_scores, scores_file) {
  if (file.exists(scores_file)) {
    existing <- read_csv(scores_file, show_col_types = FALSE)
    if ("goal" %in% names(existing)) {
      existing <- existing %>%
        filter(goal != "NP") %>%
        select(any_of(c("goal", "year", "region", "dimension", "score")))
      new_scores <- bind_rows(existing, new_scores)
    }
  }

  new_scores %>%
    select(goal, year, region, dimension, score) %>%
    write_csv(scores_file)
}

np_warning <- function(goal, year, region, warning) {
  tibble(
    goal = as.character(goal),
    year = as.numeric(year),
    region = as.character(region),
    warning = warning
  )
}

empty_np_warning <- function() {
  tibble(
    goal = character(),
    year = double(),
    region = character(),
    warning = character()
  )
}
