# Build habitat-service weights for carbon storage, coastal protection,
# and filtration.
#
# First combine the three parts:
#   service score x habitat presence x habitat area
# The service score comes from habitat_service_weights.
# Presence comes from habitat_weight: 1 when the habitat is in the region,
# 0 when it is not.
# Area is the latest area score, in km2, from the habitat area layer.
# A missing area is treated as 0.
# A blank service score means the habitat is not part of that service, so it is
# left out of the file.
#
# The saved weight divides that product by the sum of the products in the
# same region. The habitats in one region then sum to 1.
# A region whose products are all 0 keeps weight 0 for every habitat.
#
# Carbon storage is SEQ in the pressure matrix and in the service file.
# Coastal protection is PRO in the pressure matrix and in the service file.
# The weight files keep the names cst_weight and cpr_weight.
#
# Saved files:
#   layers/cst_weight.csv
#   layers/cpr_weight.csv
#   layers/fil_weight.csv
# Columns: rgn_id, habitat, weight
# A row for each file is added to layers.csv.
# sync_layers() deletes the files and rewrites layers.csv.
# Run hs_weights() after it, and after habitat_weights().

hs_weights <- function(layers_dir = here::here("layers")) {
  presence_path <- file.path(layers_dir, "habitat_weight.csv")
  service_path <- file.path(layers_dir, "habitat_service_weights.csv")

  if (!file.exists(presence_path)) {
    habitat_weights(layers_dir)
  }
  if (!file.exists(service_path)) {
    stop("habitat_service_weights.csv was not found in ", layers_dir, call. = FALSE)
  }

  presence <- read_csv(presence_path, show_col_types = FALSE) %>%
    transmute(
      rgn_id = as.character(rgn_id),
      habitat = as.character(habitat),
      present = as.integer(weight)
    )

  service_scores <- read_csv(service_path, show_col_types = FALSE) %>%
    transmute(
      habitat_code = as.character(habitat),
      service = as.character(service),
      service_score = as.numeric(score),
      service_units = as.character(units)
    )

  # Matrix order. Names match the habitat sectors in the pressure matrix.
  sources <- tibble(
    layer_id = c(
      "cst_weight", "cst_weight",
      "cpr_weight", "cpr_weight", "cpr_weight", "cpr_weight",
      "fil_weight", "fil_weight", "fil_weight"
    ),
    layer_name = c(
      "Carbon storage weights", "Carbon storage weights",
      "Coastal protection weights", "Coastal protection weights",
      "Coastal protection weights", "Coastal protection weights",
      "Filtration weights", "Filtration weights", "Filtration weights"
    ),
    service_label = c(
      "carbon storage", "carbon storage",
      "coastal protection", "coastal protection",
      "coastal protection", "coastal protection",
      "filtration", "filtration", "filtration"
    ),
    service = c(
      "SEQ", "SEQ",
      "PRO", "PRO", "PRO", "PRO",
      "FIL", "FIL", "FIL"
    ),
    habitat_code = c(
      "WETL", "MANG",
      "WETL", "MANG", "CORL", "SEAG",
      "WETL", "MANG", "SEAG"
    ),
    habitat = c(
      "wetland", "mangrove",
      "wetland", "mangrove", "coral", "seagrass",
      "wetland", "mangrove", "seagrass"
    ),
    area_layer = c(
      "WETL_area", "MANG_area",
      "WETL_area", "MANG_area", "CORL_area", "SEAG_area",
      "WETL_area", "MANG_area", "SEAG_area"
    )
  )

  areas <- sources %>%
    distinct(habitat, area_layer) %>%
    rowwise() %>%
    group_split() %>%
    lapply(function(source) {
      latest_layer_score(
        file.path(layers_dir, paste0(source$area_layer, ".csv")),
        source$area_layer
      ) %>%
        mutate(habitat = source$habitat)
    }) %>%
    bind_rows() %>%
    transmute(rgn_id, habitat, area = if_else(is.na(score), 0, score))

  scored <- sources %>%
    left_join(service_scores, by = c("habitat_code", "service"))

  missing_score <- scored %>% filter(is.na(service_score))
  if (nrow(missing_score) > 0) {
    message(
      "No service score for ",
      paste(missing_score$habitat, missing_score$service, sep = " ", collapse = ", "),
      ". Those habitats were left out."
    )
    scored <- scored %>% filter(!is.na(service_score))
  }

  files <- split(scored, scored$layer_id)
  weights <- lapply(files, function(service_rows) {
    habitat_order <- unique(service_rows$habitat)
    one_file <- expand_grid(
      rgn_id = goc_regions(),
      habitat = habitat_order
    ) %>%
      left_join(
        service_rows %>% select(habitat, service_score),
        by = "habitat"
      ) %>%
      left_join(presence, by = c("rgn_id", "habitat")) %>%
      left_join(areas, by = c("rgn_id", "habitat")) %>%
      mutate(
        present = if_else(is.na(present), 0L, present),
        area = if_else(is.na(area), 0, area),
        product = service_score * present * area
      ) %>%
      group_by(rgn_id) %>%
      mutate(
        region_total = sum(product),
        weight = if_else(region_total == 0, 0, product / region_total)
      ) %>%
      ungroup() %>%
      mutate(
        weight = round(weight, 6),
        habitat = factor(habitat, levels = habitat_order)
      ) %>%
      arrange(habitat, rgn_id) %>%
      mutate(habitat = as.character(habitat)) %>%
      select(rgn_id, habitat, weight)

    layer_id <- service_rows$layer_id[1]
    destination <- file.path(layers_dir, paste0(layer_id, ".csv"))
    write_csv(one_file, destination)
    message("Saved ", nrow(one_file), " rows to ", destination)

    register_weight_layer(
      layer_id,
      service_rows$layer_name[1],
      paste(
        "Share of",
        service_rows$service_label[1],
        "within the region. Each habitat is its service score times its presence times its area, divided by the regional sum."
      ),
      units = "share of region",
      score_range = paste(min(one_file$weight), "to", max(one_file$weight))
    )

    one_file
  })

  weights
}

# The score in the latest year of a standardized layer.
# A missing file or a region with no score contributes no row.
latest_layer_score <- function(path, layer_id) {
  if (!file.exists(path)) {
    message(layer_id, " was not found. Area for that habitat is 0.")
    return(tibble(rgn_id = character(), score = numeric()))
  }

  data <- read_csv(path, show_col_types = FALSE)
  names(data) <- str_trim(names(data))
  if (!all(c("rgn_id", "year", "score") %in% names(data))) {
    message(layer_id, " is missing rgn_id, year, or score. Area for that habitat is 0.")
    return(tibble(rgn_id = character(), score = numeric()))
  }

  data <- data %>%
    mutate(
      rgn_id = standard_pressure_rgn_id(rgn_id),
      year = as_year(year),
      score = suppressWarnings(as.numeric(score))
    ) %>%
    filter(!is.na(rgn_id), rgn_id != "", !is.na(year))

  if (nrow(data) == 0) {
    return(tibble(rgn_id = character(), score = numeric()))
  }

  latest <- max(data$year)
  data %>%
    filter(year == latest) %>%
    group_by(rgn_id) %>%
    summarise(score = {
      filled <- score[!is.na(score)]
      if (length(filled) == 0) NA_real_ else filled[1]
    }, .groups = "drop")
}
