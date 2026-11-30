# Long pressure table for the goals named in goals.
# Saved file: pressures.csv, next to scores.csv.
#
# One row for each region, scenario year, and pressure that has a layer.
# A pressure with no file, such as UV, is left out.
# Years run from start_scenario_year through scenario_year.
# A missing year uses the next available pressure score.
# score is vulnerability times the pressure score.
# Ecological scores are then divided by 3.
# A vulnerability of 0, or a blank vulnerability, gives a blank score.
# A blank pressure score also gives a blank score.
#
# Three summary rows are added for each region and year.
# category ecological, pressure quadratic_mean: quadratic mean of the
# ecological scores with a vulnerability above 0. A blank score is left
# out of that mean. A score of 0 stays in.
# category social, pressure mean: sum of the social scores divided by the
# number of social pressures with a vulnerability above 0 in the matrix.
# A missing social layer adds nothing to the sum and stays in that count.
# category score, pressure mean: average of those two summary scores.
# That average is written to scores.csv with dimension "pressure".
# Status and trend rows are left as they are.
#
# Biodiversity habitats use habitat_weight. A habitat with weight 0 has
# blank summary scores and is left out of the biodiversity average.
# The biodiversity average is one more score row, with sector left blank.
#
# Fisheries groups use FIS_pressure_weightings.csv. A group with weight 0,
# or a group missing from that region, has blank summary scores. The
# fisheries pressure is the weighted mean of the groups that remain.
# It is saved with subgoal FIS and sector left blank, and written to
# scores.csv as goal FIS.
# Mariculture sectors use MAR_pressure_weightings.csv in the same way.
# The mariculture pressure is written to scores.csv as goal MAR.
# Food provision is the fisheries pressure times the fisheries weight in
# FP_fis_weights, plus the mariculture pressure times one minus that weight.
# It is saved with subgoal and sector left blank, and written to scores.csv
# as goal FP.
# Clean waters has four sectors, each with weight 1. The clean-waters
# pressure is their unweighted mean, saved with sector left blank.
#
# Artisanal fishing opportunities (AO, subgoal AFO) has blank ecological
# cells. Its ecological score is the catch-weighted mean of the fisheries
# ecological scores, using the same weights as the fisheries goal. Its
# social score uses the social vulnerabilities marked on AFO. The pressure
# is the average of those two. It is written to scores.csv as goal AFO.
# Coastal access (LCA) is saved with a blank pressure until it is scored.
# The AO pressure is the average of AFO and LCA. A blank subgoal is left
# out, so AO currently equals AFO. Both are written to scores.csv under
# those names.
#
# Habitat services (HS) use the ecological score of each habitat. The
# social score uses the social pressures marked on that service. The
# habitat pressure is the average of those two. Carbon storage (CST),
# coastal protection (CPR), and filtration (FIL) then weight habitats
# with cst_weight, cpr_weight, and fil_weight. A weight of 0 is left out.
# The HS pressure is the equal mean of the three services. A blank service
# is left out. In scores.csv, CST is SEQ, CPR is PRO, and FIL stays FIL.
#
# Rows for the goals it builds are replaced.

build_pressures <- function(
  goals = c("TR", "BD", "FP", "CW", "AO", "HS"),
  fis_weights_file = file.path(
    dirname(here::here()),
    "ohi_goc_prep/FP/v2026/FP_Scores_1.1/FIS_Scores_1.1/FIS_pressure_weightings.csv"
  ),
  mar_weights_file = file.path(
    dirname(here::here()),
    "ohi_goc_prep/FP/v2026/FP_Scores_1.1/MAR_Scores_1.1/MAR_pressure_weightings.csv"
  ),
  start_year = NULL,
  end_year = NULL,
  matrix_file = here::here("pressure_vulnerability_matrix.csv"),
  layers_dir = here::here("layers"),
  pressures_file = here::here("pressures.csv"),
  scores_file = here::here("scores.csv")
) {
  if (is.null(start_year)) {
    start_year <- get0("start_scenario_year", envir = parent.frame(), inherits = TRUE)
  }
  if (is.null(end_year)) {
    end_year <- get0("scenario_year", envir = parent.frame(), inherits = TRUE)
  }
  years <- seq(as.integer(start_year), as.integer(end_year))

  matrix <- read_csv(matrix_file, show_col_types = FALSE) %>%
    filter(goal %in% goals) %>%
    # Coastal access is added later as a blank score. CAO is its old name.
    filter(!(goal == "AO" & subgoal %in% c("CAO", "LCA"))) %>%
    transmute(
      goal = as.character(goal),
      subgoal = as.character(subgoal),
      sector = as.character(sector),
      category = str_to_lower(str_trim(as.character(category))),
      pressure = as.character(pressure_id),
      vulnerability = suppressWarnings(as.numeric(sensitivity)),
      weight_source = as.character(weight_source)
    )

  layer_path <- file.path(layers_dir, paste0(matrix$pressure, ".csv"))
  matrix <- matrix %>%
    mutate(has_layer = file.exists(layer_path))

  skipped <- matrix %>%
    filter(!has_layer) %>%
    distinct(pressure) %>%
    arrange(pressure)
  if (nrow(skipped) > 0) {
    message(
      "Left out ", nrow(skipped), " pressures with no layer: ",
      paste(skipped$pressure, collapse = ", ")
    )
  }

  kept <- matrix %>% filter(has_layer)
  filled <- kept %>%
    distinct(pressure) %>%
    rowwise() %>%
    group_split() %>%
    lapply(function(one) {
      raw <- read_csv(
        file.path(layers_dir, paste0(one$pressure, ".csv")),
        show_col_types = FALSE
      )
      gapfill_pressure_years(raw, years, layer_id = one$pressure) %>%
        rename(pressure = layer_id, pressure_score = score)
    }) %>%
    bind_rows()

  pressures <- kept %>%
    select(goal, subgoal, sector, category, pressure, vulnerability) %>%
    expand_grid(rgn_id = goc_regions(), year = years) %>%
    left_join(filled, by = c("pressure", "rgn_id", "year")) %>%
    mutate(
      score = case_when(
        is.na(vulnerability) | vulnerability == 0 ~ NA_real_,
        is.na(pressure_score) ~ NA_real_,
        category == "ecological" ~ round(pressure_score * vulnerability / 3, 6),
        category == "social" ~ round(pressure_score * vulnerability, 6),
        TRUE ~ NA_real_
      )
    ) %>%
    select(
      rgn_id, goal, subgoal, sector, year, category, pressure,
      vulnerability, pressure_score, score, data_year
    ) %>%
    arrange(rgn_id, year, category, pressure)

  pressures <- pressures %>%
    mutate(
      subgoal_key = if_else(is.na(subgoal), "", subgoal),
      sector_key = if_else(is.na(sector), "", sector)
    )

  social_counts <- matrix %>%
    filter(category == "social", !is.na(vulnerability), vulnerability > 0) %>%
    mutate(
      subgoal_key = if_else(is.na(subgoal), "", subgoal),
      sector_key = if_else(is.na(sector), "", sector)
    ) %>%
    distinct(goal, subgoal_key, sector_key, pressure) %>%
    count(goal, subgoal_key, sector_key, name = "n_social")

  summary <- pressures %>%
    group_by(rgn_id, goal, subgoal, sector, subgoal_key, sector_key, year) %>%
    summarise(
      ecological = quadratic_mean(score[
        category == "ecological" & !is.na(vulnerability) & vulnerability > 0
      ]),
      social_sum = sum(
        score[category == "social" & !is.na(vulnerability) & vulnerability > 0],
        na.rm = TRUE
      ),
      .groups = "drop"
    ) %>%
    left_join(social_counts, by = c("goal", "subgoal_key", "sector_key")) %>%
    mutate(
      social = round(if_else(is.na(n_social) | n_social == 0, NA_real_, social_sum / n_social), 6),
      ecological = round(ecological, 6),
      pressure_mean = round((ecological + social) / 2, 6)
    )

  summary <- apply_habitat_presence(summary, matrix, layers_dir)
  summary <- apply_fishery_weights(summary, matrix, fis_weights_file, mar_weights_file)
  summary <- apply_artisanal_ecology(summary, pressures_file, fis_weights_file)
  summary <- add_blank_coastal_access(summary)
  summary <- apply_service_ecology(summary, pressures_file)
  summary <- apply_service_weights(summary, layers_dir)

  goal_pressure <- summary %>%
    group_by(rgn_id, goal, subgoal, year) %>%
    summarise(
      weight_source = weight_source[1],
      pressure_mean = combine_pressure(pressure_mean, component_weight, weight_source),
      .groups = "drop"
    ) %>%
    mutate(subgoal = if_else(
      uses_sector_weights(weight_source) | goal %in% c("AO", "HS"),
      subgoal,
      NA_character_
    )) %>%
    select(-weight_source)

  goal_pressure <- bind_rows(
    goal_pressure,
    food_provision_pressure(goal_pressure, layers_dir),
    artisanal_opportunity_pressure(goal_pressure),
    habitat_services_pressure(goal_pressure)
  )

  pressures <- bind_rows(
    pressures %>% select(rgn_id, goal, subgoal, sector, year, category, pressure, score),
    summary_pressure_rows(summary),
    goal_pressure_rows(summary, goal_pressure)
  ) %>%
    arrange(rgn_id, goal, year, sector, category, pressure)

  if (file.exists(pressures_file)) {
    existing <- read_csv(pressures_file, show_col_types = FALSE) %>%
      filter(!goal %in% goals)
    if (nrow(existing) > 0) {
      existing <- existing %>%
        mutate(across(any_of(c("subgoal", "sector")), as.character))
      pressures <- bind_rows(existing, pressures) %>%
        arrange(rgn_id, year, goal, category, pressure)
    }
  }

  pressures <- pressures %>%
    select(rgn_id, goal, subgoal, sector, year, category, pressure, score)

  write_csv(pressures, pressures_file)
  message(
    "Saved ", nrow(pressures %>% filter(goal %in% goals)),
    " ", paste(goals, collapse = ", "),
    " rows to ", pressures_file
  )
  save_pressure_scores(goal_pressure, scores_file)
  pressures %>% filter(goal %in% goals)
}

# One row for each summary score.
summary_pressure_rows <- function(summary) {
  bind_rows(
    summary %>% transmute(
      rgn_id, goal, subgoal, sector, year,
      category = "ecological",
      pressure = "quadratic_mean",
      score = ecological
    ),
    summary %>% transmute(
      rgn_id, goal, subgoal, sector, year,
      category = "social",
      pressure = "mean",
      score = social
    ),
    summary %>% transmute(
      rgn_id, goal, subgoal, sector, year,
      category = "score",
      pressure = "mean",
      score = pressure_mean
    )
  )
}

# A habitat with weight 0 is left out. Its summary scores become blank.
# Components that do not use habitat_weight are unchanged.
apply_habitat_presence <- function(summary, matrix, layers_dir) {
  component_weights <- matrix %>%
    mutate(
      subgoal_key = if_else(is.na(subgoal), "", subgoal),
      sector_key = if_else(is.na(sector), "", sector)
    ) %>%
    distinct(goal, subgoal_key, sector_key, weight_source)

  summary <- summary %>%
    left_join(component_weights, by = c("goal", "subgoal_key", "sector_key"))

  if (!any(summary$weight_source == "habitat_weight", na.rm = TRUE)) {
    return(summary %>% select(-weight_source))
  }

  weight_path <- file.path(layers_dir, "habitat_weight.csv")
  if (!file.exists(weight_path)) {
    stop("habitat_weight.csv was not found in ", layers_dir, call. = FALSE)
  }

  presence <- read_csv(weight_path, show_col_types = FALSE) %>%
    transmute(
      rgn_id = as.character(rgn_id),
      sector = as.character(habitat),
      present = as.integer(weight)
    )

  summary %>%
    left_join(presence, by = c("rgn_id", "sector")) %>%
    mutate(
      ecological = if_else(habitat_absent(weight_source, present), NA_real_, ecological),
      social = if_else(habitat_absent(weight_source, present), NA_real_, social),
      pressure_mean = if_else(habitat_absent(weight_source, present), NA_real_, pressure_mean)
    ) %>%
    select(-present, -weight_source)
}

habitat_absent <- function(weight_source, present) {
  !is.na(weight_source) & weight_source == "habitat_weight" & (is.na(present) | present == 0)
}

# The goal score is one row with sector left blank.
# A goal that already has one component, such as tourism, keeps the
# component row and does not get a second copy.
goal_pressure_rows <- function(summary, goal_pressure) {
  several <- summary %>%
    group_by(goal) %>%
    summarise(n_sectors = n_distinct(sector_key), .groups = "drop") %>%
    filter(n_sectors > 1)

  goal_pressure %>%
    filter(goal %in% several$goal | (goal == "AO" & is.na(subgoal))) %>%
    transmute(
      rgn_id, goal, subgoal,
      sector = NA_character_,
      year,
      category = "score",
      pressure = "mean",
      score = pressure_mean
    )
}

# Fishery and mariculture weights are one value per region and sector.
# A weight of 0, or a sector with no row, is left out of the average.
apply_fishery_weights <- function(summary, matrix, fis_weights_file, mar_weights_file) {
  component_weights <- matrix %>%
    mutate(
      subgoal_key = if_else(is.na(subgoal), "", subgoal),
      sector_key = if_else(is.na(sector), "", sector)
    ) %>%
    distinct(goal, subgoal_key, sector_key, weight_source)

  summary <- summary %>%
    left_join(component_weights, by = c("goal", "subgoal_key", "sector_key"))

  if (!any(uses_sector_weights(summary$weight_source))) {
    return(summary %>% mutate(component_weight = NA_real_))
  }

  weights <- bind_rows(
    read_sector_weights(fis_weights_file, "fis_weights", "fis_category", "fis_weight"),
    read_sector_weights(mar_weights_file, "mar_weights", "mar_category", "mar_weight")
  )

  summary %>%
    left_join(weights, by = c("rgn_id", "sector", "weight_source")) %>%
    mutate(
      sector_out = uses_sector_weights(weight_source) &
        (is.na(component_weight) | component_weight == 0),
      ecological = if_else(sector_out, NA_real_, ecological),
      social = if_else(sector_out, NA_real_, social),
      pressure_mean = if_else(sector_out, NA_real_, pressure_mean),
      component_weight = if_else(sector_out, 0, component_weight)
    ) %>%
    select(-sector_out)
}

read_sector_weights <- function(path, source_name, category_col, weight_col) {
  if (!file.exists(path)) {
    stop("Weights were not found at ", path, call. = FALSE)
  }
  read_csv(path, show_col_types = FALSE) %>%
    transmute(
      rgn_id = standard_pressure_rgn_id(rgn_id),
      sector = as.character(.data[[category_col]]),
      weight_source = source_name,
      component_weight = as.numeric(.data[[weight_col]])
    )
}

uses_sector_weights <- function(weight_source) {
  !is.na(weight_source) & weight_source %in% c("fis_weights", "mar_weights")
}

# Coastal access is kept as a blank component. Its pressure is not calculated yet.
add_blank_coastal_access <- function(summary) {
  if (!any(summary$goal == "AO" & summary$subgoal == "AFO", na.rm = TRUE)) {
    return(summary)
  }
  if (any(summary$goal == "AO" & summary$subgoal == "LCA", na.rm = TRUE)) {
    return(summary)
  }

  blank <- summary %>%
    filter(goal == "AO", subgoal == "AFO") %>%
    mutate(
      subgoal = "LCA",
      subgoal_key = "LCA",
      ecological = NA_real_,
      social_sum = NA_real_,
      n_social = NA_integer_,
      social = NA_real_,
      pressure_mean = NA_real_
    )

  bind_rows(summary, blank)
}

# AO is the average of artisanal fishing and coastal access.
# A blank subgoal is left out of the average.
artisanal_opportunity_pressure <- function(goal_pressure) {
  if (!any(goal_pressure$goal == "AO" & goal_pressure$subgoal == "AFO", na.rm = TRUE)) {
    return(goal_pressure[0, ])
  }

  goal_pressure %>%
    filter(goal == "AO", subgoal %in% c("AFO", "LCA")) %>%
    group_by(rgn_id, year) %>%
    summarise(
      pressure_mean = mean_present(pressure_mean),
      .groups = "drop"
    ) %>%
    transmute(
      rgn_id,
      goal = "AO",
      subgoal = NA_character_,
      year = year,
      pressure_mean = pressure_mean
    )
}

# Habitat services take the ecological score from the same habitat.
# The social score is already the one marked on CST, CPR, or FIL.
# The habitat pressure is the average of those two scores.
apply_service_ecology <- function(summary, pressures_file) {
  if (!any(summary$goal == "HS", na.rm = TRUE)) {
    return(summary)
  }

  ecology <- habitat_ecological_score(summary, pressures_file)

  summary %>%
    left_join(ecology, by = c("rgn_id", "year", "sector")) %>%
    mutate(
      use_habitat = goal == "HS",
      ecological = if_else(use_habitat, habitat_ecological, ecological),
      pressure_mean = if_else(
        use_habitat,
        round((ecological + social) / 2, 6),
        pressure_mean
      )
    ) %>%
    select(-habitat_ecological, -use_habitat)
}

# Ecological quadratic mean for each biodiversity habitat.
habitat_ecological_score <- function(summary, pressures_file) {
  habitat <- summary %>%
    filter(goal == "BD", subgoal == "HAB") %>%
    transmute(
      rgn_id = as.character(rgn_id),
      year = as.integer(year),
      sector = as.character(sector),
      habitat_ecological = as.numeric(ecological)
    )

  if (nrow(habitat) == 0 && file.exists(pressures_file)) {
    habitat <- read_csv(pressures_file, show_col_types = FALSE) %>%
      filter(
        goal == "BD",
        subgoal == "HAB",
        category == "ecological",
        pressure == "quadratic_mean"
      ) %>%
      transmute(
        rgn_id = as.character(rgn_id),
        year = as.integer(year),
        sector = as.character(sector),
        habitat_ecological = as.numeric(score)
      )
  }

  if (nrow(habitat) == 0) {
    stop(
      "Habitat ecological scores are needed before habitat services can be scored.",
      call. = FALSE
    )
  }

  habitat
}

# A habitat with weight 0, or no weight row, is left out of the service.
apply_service_weights <- function(summary, layers_dir) {
  if (!any(summary$goal == "HS", na.rm = TRUE)) {
    return(summary)
  }

  weights <- read_service_weights(layers_dir)

  summary %>%
    left_join(weights, by = c("rgn_id", "subgoal", "sector")) %>%
    mutate(
      service_out = goal == "HS" & (is.na(service_weight) | service_weight == 0),
      ecological = if_else(service_out, NA_real_, ecological),
      social = if_else(service_out, NA_real_, social),
      pressure_mean = if_else(service_out, NA_real_, pressure_mean),
      component_weight = if_else(goal == "HS", if_else(service_out, 0, service_weight), component_weight)
    ) %>%
    select(-service_weight, -service_out)
}

read_service_weights <- function(layers_dir) {
  files <- c(
    CST = "cst_weight.csv",
    CPR = "cpr_weight.csv",
    FIL = "fil_weight.csv"
  )

  bind_rows(lapply(names(files), function(service) {
    path <- file.path(layers_dir, files[[service]])
    if (!file.exists(path)) {
      stop(files[[service]], " was not found in ", layers_dir, call. = FALSE)
    }
    read_csv(path, show_col_types = FALSE) %>%
      transmute(
        subgoal = service,
        rgn_id = as.character(rgn_id),
        sector = as.character(habitat),
        service_weight = as.numeric(weight)
      )
  }))
}

# Habitat services is the equal mean of carbon storage, coastal protection,
# and filtration. A blank service is left out.
habitat_services_pressure <- function(goal_pressure) {
  if (!any(goal_pressure$goal == "HS" & goal_pressure$subgoal %in% c("CST", "CPR", "FIL"), na.rm = TRUE)) {
    return(goal_pressure[0, ])
  }

  goal_pressure %>%
    filter(goal == "HS", subgoal %in% c("CST", "CPR", "FIL")) %>%
    group_by(rgn_id, year) %>%
    summarise(
      pressure_mean = mean_present(pressure_mean),
      .groups = "drop"
    ) %>%
    transmute(
      rgn_id,
      goal = "HS",
      subgoal = NA_character_,
      year = year,
      pressure_mean = pressure_mean
    )
}

# Artisanal fishing takes its ecological score from the fisheries groups.
# The social score already comes from the vulnerabilities marked on AFO.
# The pressure is the average of those two scores.
apply_artisanal_ecology <- function(summary, pressures_file, fis_weights_file) {
  if (!any(summary$goal == "AO" & summary$subgoal == "AFO", na.rm = TRUE)) {
    return(summary)
  }

  ecology <- fisheries_ecological_score(summary, pressures_file, fis_weights_file)

  summary %>%
    left_join(ecology, by = c("rgn_id", "year")) %>%
    mutate(
      use_fisheries = goal == "AO" & subgoal == "AFO",
      ecological = if_else(use_fisheries, fis_ecological, ecological),
      pressure_mean = if_else(
        use_fisheries,
        round((ecological + social) / 2, 6),
        pressure_mean
      )
    ) %>%
    select(-fis_ecological, -use_fisheries)
}

# Catch-weighted mean of the fisheries ecological scores.
# Groups with no score, or a weight of 0, are left out.
fisheries_ecological_score <- function(summary, pressures_file, fis_weights_file) {
  fis <- summary %>%
    filter(goal == "FP", subgoal == "FIS") %>%
    transmute(
      rgn_id = as.character(rgn_id),
      year = as.integer(year),
      sector = as.character(sector),
      ecological = as.numeric(ecological)
    )

  if (nrow(fis) == 0 && file.exists(pressures_file)) {
    fis <- read_csv(pressures_file, show_col_types = FALSE) %>%
      filter(
        goal == "FP",
        subgoal == "FIS",
        category == "ecological",
        pressure == "quadratic_mean"
      ) %>%
      transmute(
        rgn_id = as.character(rgn_id),
        year = as.integer(year),
        sector = as.character(sector),
        ecological = as.numeric(score)
      )
  }

  if (nrow(fis) == 0) {
    stop(
      "Fisheries ecological scores are needed before artisanal fishing can be scored.",
      call. = FALSE
    )
  }

  weights <- read_sector_weights(
    fis_weights_file, "fis_weights", "fis_category", "fis_weight"
  ) %>%
    select(rgn_id, sector, component_weight)

  fis %>%
    left_join(weights, by = c("rgn_id", "sector")) %>%
    group_by(rgn_id, year) %>%
    summarise(
      fis_ecological = weighted_mean_present(ecological, component_weight),
      .groups = "drop"
    )
}

# Food provision combines the fisheries and mariculture pressures.
# The weight is the fisheries share. Mariculture receives the rest.
# A missing pressure leaves the other one as the score.
food_provision_pressure <- function(goal_pressure, layers_dir) {
  weight_path <- file.path(layers_dir, "FP_fis_weights.csv")
  if (!file.exists(weight_path)) {
    stop("FP_fis_weights.csv was not found in ", layers_dir, call. = FALSE)
  }
  if (!any(goal_pressure$goal == "FP")) {
    return(goal_pressure[0, ])
  }

  weights <- read_csv(weight_path, show_col_types = FALSE) %>%
    transmute(
      rgn_id = as.character(rgn_id),
      year = as.integer(year),
      fisheries_weight = as.numeric(score)
    )

  goal_pressure %>%
    filter(goal == "FP", subgoal %in% c("FIS", "MAR")) %>%
    select(rgn_id, year, subgoal, pressure_mean) %>%
    pivot_wider(names_from = subgoal, values_from = pressure_mean) %>%
    left_join(weights, by = c("rgn_id", "year")) %>%
    transmute(
      rgn_id,
      goal = "FP",
      subgoal = NA_character_,
      year = year,
      pressure_mean = food_pressure(FIS, MAR, fisheries_weight)
    )
}

food_pressure <- function(fisheries_score, mariculture_score, fisheries_weight) {
  both_missing <- is.na(fisheries_score) & is.na(mariculture_score)
  only_mar <- is.na(fisheries_score) & !is.na(mariculture_score)
  only_fis <- !is.na(fisheries_score) & is.na(mariculture_score)
  weight_missing <- !both_missing & !only_mar & !only_fis & is.na(fisheries_weight)
  combined <- fisheries_score * fisheries_weight + mariculture_score * (1 - fisheries_weight)

  round(case_when(
    both_missing | weight_missing ~ NA_real_,
    only_mar ~ mariculture_score,
    only_fis ~ fisheries_score,
    TRUE ~ combined
  ), 6)
}

# Fisheries, mariculture, and habitat services are weighted means.
# Other goals are an unweighted mean of the components that have a score.
combine_pressure <- function(score, weight, source) {
  if (any(uses_sector_weights(source)) || any(source == "weighted", na.rm = TRUE)) {
    return(weighted_mean_present(score, weight))
  }
  mean_present(score)
}

weighted_mean_present <- function(score, weight) {
  keep <- !is.na(score) & !is.na(weight) & weight > 0
  if (!any(keep)) {
    return(NA_real_)
  }
  round(sum(score[keep] * weight[keep]) / sum(weight[keep]), 6)
}

# The mean of the values that are present. No values gives a blank result.
mean_present <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) {
    return(NA_real_)
  }
  round(mean(x), 6)
}

# Square the scores, average them, then take the square root.
# A blank score is left out. No scores gives a blank result.
quadratic_mean <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) {
    return(NA_real_)
  }
  sqrt(mean(x^2))
}

# Add the pressure dimension for these region-years.
# Leave status, trend, and every other goal unchanged.
save_pressure_scores <- function(summary, scores_file) {
  new_scores <- summary %>%
    transmute(
      goal = case_when(
        goal == "FP" & subgoal == "FIS" ~ "FIS",
        goal == "FP" & subgoal == "MAR" ~ "MAR",
        goal == "AO" & subgoal == "AFO" ~ "AFO",
        goal == "AO" & subgoal == "LCA" ~ "LCA",
        goal == "HS" & subgoal == "CST" ~ "SEQ",
        goal == "HS" & subgoal == "CPR" ~ "PRO",
        goal == "HS" & subgoal == "FIL" ~ "FIL",
        TRUE ~ goal
      ),
      year = year,
      region = rgn_id,
      dimension = "pressure",
      score = pressure_mean
    )

  if (file.exists(scores_file)) {
    existing <- read_csv(scores_file, show_col_types = FALSE)
    existing <- existing %>%
      filter(!(goal %in% unique(new_scores$goal) & dimension == "pressure"))
    new_scores <- bind_rows(existing, new_scores)
  }

  new_scores %>%
    select(goal, year, region, dimension, score) %>%
    arrange(goal, region, year, dimension) %>%
    write_csv(scores_file)

  message("Saved pressure scores to ", scores_file)
}
