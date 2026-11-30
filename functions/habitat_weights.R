# Build the biodiversity habitat presence weights.
#
# Each habitat is present in a region when its most recent status score
# is filled, or its most recent area is greater than 0. An area of 0 is
# absence. A missing layer file is skipped.
#
# subtidal_sb is present when either the coastal or the deep soft-bottom
# layer has a score. Those files use region ids 1 through 9 as well as
# region_1 through region_9. A bare digit is rewritten to region_1 form,
# and a filled score wins over a blank row for the same region.
#
# Saved file: layers/habitat_weight.csv
# Columns: rgn_id, habitat, weight
#   weight is 1 or 0.
# A row is also added to layers.csv.
# sync_layers() deletes the file and rewrites layers.csv.
# Run habitat_weights() after it.

habitat_weights <- function(layers_dir = here::here("layers")) {
  sources <- tibble(
    habitat = c(
      "seagrass", "seagrass",
      "mangrove", "mangrove",
      "wetland", "wetland",
      "coral", "coral",
      "rhodo",
      "rocky_reef",
      "subtidal_sb", "subtidal_sb",
      "open_ocean"
    ),
    layer_id = c(
      "SEAG_condition", "SEAG_area",
      "MANG_condition", "MANG_area",
      "WETL_condition", "WETL_area",
      "CORL_condition", "CORL_area",
      "RHOD_condition",
      "ROKR_condition",
      "CSOF_condition", "DSOF_condition",
      "OCEA_condition"
    ),
    kind = c(
      "status", "area",
      "status", "area",
      "status", "area",
      "status", "area",
      "status",
      "status",
      "status", "status",
      "status"
    )
  )

  presence <- sources %>%
    rowwise() %>%
    group_split() %>%
    lapply(function(source) {
      layer_region_present(
        file.path(layers_dir, paste0(source$layer_id, ".csv")),
        source$habitat,
        source$kind,
        source$layer_id
      )
    }) %>%
    bind_rows()

  present_by_habitat <- presence %>%
    group_by(rgn_id, habitat) %>%
    summarise(present = any(present), .groups = "drop")

  habitat_order <- unique(sources$habitat)

  weights <- expand_grid(
    rgn_id = goc_regions(),
    habitat = habitat_order
  ) %>%
    left_join(present_by_habitat, by = c("rgn_id", "habitat")) %>%
    mutate(
      weight = as.integer(!is.na(present) & present),
      habitat = factor(habitat, levels = habitat_order)
    ) %>%
    arrange(habitat, rgn_id) %>%
    mutate(habitat = as.character(habitat)) %>%
    select(rgn_id, habitat, weight)

  destination <- file.path(layers_dir, "habitat_weight.csv")
  write_csv(weights, destination)
  message("Saved ", nrow(weights), " rows to ", destination)
  register_weight_layer(
    "habitat_weight",
    "Habitat presence weights",
    "1 when the habitat has a status score or an area greater than 0 in the latest year."
  )

  weights
}

# TRUE when this layer's latest year has a usable score for the region.
# A missing file contributes no regions.
layer_region_present <- function(path, habitat, kind, layer_id) {
  if (!file.exists(path)) {
    message(layer_id, " was not found and was skipped.")
    return(tibble(rgn_id = character(), habitat = character(), present = logical()))
  }

  data <- read_csv(path, show_col_types = FALSE)
  names(data) <- str_trim(names(data))

  if (!all(c("rgn_id", "year", "score") %in% names(data))) {
    message(layer_id, " is missing rgn_id, year, or score and was skipped.")
    return(tibble(rgn_id = character(), habitat = character(), present = logical()))
  }

  data <- data %>%
    mutate(
      rgn_id = standard_pressure_rgn_id(rgn_id),
      year = as_year(year),
      score = suppressWarnings(as.numeric(score))
    ) %>%
    filter(!is.na(rgn_id), rgn_id != "", !is.na(year))

  if (nrow(data) == 0) {
    return(tibble(rgn_id = character(), habitat = character(), present = logical()))
  }

  latest <- max(data$year)
  data %>%
    filter(year == latest) %>%
    group_by(rgn_id) %>%
    summarise(
      present = if (kind == "area") {
        any(!is.na(score) & score > 0)
      } else {
        any(!is.na(score))
      },
      .groups = "drop"
    ) %>%
    mutate(habitat = habitat)
}
