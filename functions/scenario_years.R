# Read the scenario-year sheet and save scenario_data_years.csv.
# Columns: layer, data_year, scenario_year.
# A blank data year means that scenario year has no data for that layer.
#
# The scenario sheet and layers.csv should list the same layer ids.
# The returned table is every layer that is in one list but not the other.
# Those rows need to be fixed. An empty table means the two lists match.

sync_scenario_years <- function(
  scenario_url,
  path = here::here("scenario_data_years.csv"),
  layers_registry = here::here("layers.csv")
) {
  years <- read_csv(scenario_url, show_col_types = FALSE)
  names(years) <- str_trim(names(years))

  years <- years %>%
    transmute(
      layer = as.character(layer),
      data_year = suppressWarnings(as.numeric(data_year)),
      scenario_year = as.numeric(scenario_year)
    ) %>%
    filter(!is.na(scenario_year))

  write_csv(years, path)
  message("Saved ", nrow(years), " rows to ", path)

  layer_check <- compare_layer_lists(years, layers_registry)
  if (nrow(layer_check) == 0) {
    message("The scenario sheet and layers.csv list the same data layers.")
  } else {
    message(
      "These data layers need to be fixed. ",
      "The scenario sheet and layers.csv should list the same layers."
    )
  }

  layer_check
}

# Layers that are missing from one of the two lists.
compare_layer_lists <- function(years, layers_registry) {
  note <- "This needs to be fixed. The scenario sheet and layers.csv should list the same layers."
  empty <- tibble(layer = character(), problem = character(), note = character())

  if (!file.exists(layers_registry)) {
    return(tibble(
      layer = NA_character_,
      problem = paste("layers.csv was not found at", layers_registry),
      note = note
    ))
  }

  registry <- read_csv(layers_registry, show_col_types = FALSE)
  registry_layers <- listed_layers(registry$layer_id)
  scenario_layers <- listed_layers(years$layer)

  only_scenario <- setdiff(scenario_layers, registry_layers)
  only_registry <- setdiff(registry_layers, scenario_layers)

  discrepancies <- bind_rows(
    tibble(
      layer = only_scenario,
      problem = "in the scenario sheet but not in layers.csv"
    ),
    tibble(
      layer = only_registry,
      problem = "in layers.csv but not in the scenario sheet"
    )
  )

  n_blank <- sum(is.na(years$layer) | years$layer == "")
  if (n_blank > 0) {
    discrepancies <- bind_rows(
      discrepancies,
      tibble(
        layer = "",
        problem = "layer id is blank in the scenario sheet"
      )
    )
  }

  if (nrow(discrepancies) == 0) {
    return(empty)
  }

  discrepancies %>%
    mutate(note = note) %>%
    arrange(problem, layer)
}

listed_layers <- function(layer) {
  layer <- as.character(layer)
  layer <- layer[!is.na(layer) & layer != ""]
  sort(unique(layer))
}
