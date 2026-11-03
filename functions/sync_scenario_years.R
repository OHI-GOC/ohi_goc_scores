# Read the scenario sheet and save scenario_data_years.csv.
#
# Then check two things and return every problem:
#   1. layers.csv and the scenario sheet list the same layer ids.
#   2. Each data_year named in the scenario sheet is a year that layer file has.
#   3. Which layer ids have no data year filled in.
# Extra years in a data layer are ignored.
# An empty table means nothing to fix.

sync_scenario_years <- function(
  scenario_url,
  path = here::here("scenario_data_years.csv"),
  layers_registry = here::here("layers.csv"),
  layers_dir = here::here("layers")
) {
  scenario <- read_csv(scenario_url, show_col_types = FALSE)
  names(scenario) <- str_trim(names(scenario))

  scenario <- scenario %>%
    mutate(
      layer_id = as.character(layer_id),
      data_year = suppressWarnings(as.numeric(data_year)),
      scenario_year = as.numeric(scenario_year)
    ) %>%
    filter(!is.na(scenario_year))

  write_csv(scenario, path)
  message("Saved ", nrow(scenario), " rows to ", path)

  id_check <- compare_layer_ids(scenario, layers_registry)
  missing_years <- layers_without_data_years(scenario)
  year_check <- compare_data_years(scenario, layers_dir)
  report <- bind_rows(id_check, missing_years, year_check)

  if (nrow(report) == 0) {
    message("The scenario sheet matches the layer list, and each data year is in the layer file.")
    return(empty_scenario_report())
  }

  message("These scenario rows need to be fixed.")
  report
}

# Layer ids that are in one list but not the other.
compare_layer_ids <- function(scenario, layers_registry) {
  note <- "The scenario sheet and layers.csv should list the same layer ids."

  if (!file.exists(layers_registry)) {
    return(scenario_problem(
      NA_character_, NA_real_, NA_real_,
      paste("layers.csv was not found at", layers_registry)
    ))
  }

  registry <- read_csv(layers_registry, show_col_types = FALSE)
  registry_ids <- listed_ids(registry$layer_id)
  scenario_ids <- listed_ids(scenario$layer_id)

  only_registry <- setdiff(registry_ids, scenario_ids)
  only_scenario <- setdiff(scenario_ids, registry_ids)

  mismatches <- bind_rows(
    scenario_problem(
      only_registry, NA_real_, NA_real_,
      "in layers.csv but not in the scenario sheet"
    ),
    scenario_problem(
      only_scenario, NA_real_, NA_real_,
      "in the scenario sheet but not in layers.csv"
    )
  )

  n_blank <- sum(is.na(scenario$layer_id) | scenario$layer_id == "")
  if (n_blank > 0) {
    mismatches <- bind_rows(
      mismatches,
      scenario_problem(
        "", NA_real_, NA_real_,
        "layer id is blank in the scenario sheet"
      )
    )
  }

  mismatches
}

# Layer ids whose data year is blank on every row.
layers_without_data_years <- function(scenario) {
  filled <- scenario %>%
    filter(!is.na(layer_id), layer_id != "") %>%
    group_by(layer_id) %>%
    summarise(n_filled = sum(!is.na(data_year)), .groups = "drop") %>%
    filter(n_filled == 0)

  scenario_problem(
    filled$layer_id, NA_real_, NA_real_,
    "no data year"
  )
}

# A scenario data year that the layer file does not contain.
# Years that are in the file but never used by a scenario are not reported.
compare_data_years <- function(scenario, layers_dir) {
  asked <- scenario %>%
    filter(!is.na(layer_id), layer_id != "", !is.na(data_year))

  reports <- list()
  layer_ids <- unique(asked$layer_id)

  for (id in layer_ids) {
    available <- years_in_layer_file(id, layers_dir)
    this_layer <- asked %>% filter(layer_id == id)

    # No file: one note for the layer, not one note for every scenario year.
    if (is.null(available)) {
      reports[[length(reports) + 1]] <- scenario_problem(
        id, NA_real_, NA_real_,
        "layer file was not found, so the data year could not be checked"
      )
      next
    }

    # One row per layer, listing every data year the file does not have.
    missing_years <- this_layer$data_year[!(this_layer$data_year %in% available)]
    missing_years <- sort(unique(missing_years))
    if (length(missing_years) == 0) {
      next
    }

    reports[[length(reports) + 1]] <- scenario_problem(
      id,
      NA_real_,
      NA_real_,
      paste0("missing data years: ", paste(missing_years, collapse = ", "))
    )
  }

  bind_rows(reports)
}

# The years in layers/{layer_id}.csv.
# NULL means the file is not there. A numeric vector means the file was read.
years_in_layer_file <- function(layer_id, layers_dir) {
  path <- file.path(layers_dir, paste0(layer_id, ".csv"))
  if (!file.exists(path)) {
    return(NULL)
  }

  data <- read_csv(path, show_col_types = FALSE)
  if (!"year" %in% names(data)) {
    return(numeric())
  }

  years <- suppressWarnings(as.numeric(data$year))
  sort(unique(years[!is.na(years)]))
}

listed_ids <- function(layer_id) {
  layer_id <- as.character(layer_id)
  layer_id <- layer_id[!is.na(layer_id) & layer_id != ""]
  sort(unique(layer_id))
}

scenario_problem <- function(layer_id, scenario_year, data_year, problem) {
  if (length(layer_id) == 0) {
    return(empty_scenario_report())
  }

  tibble(
    layer_id = as.character(layer_id),
    scenario_year = as.numeric(scenario_year),
    data_year = as.numeric(data_year),
    problem = problem
  )
}

empty_scenario_report <- function() {
  tibble(
    layer_id = character(),
    scenario_year = double(),
    data_year = double(),
    problem = character()
  )
}
