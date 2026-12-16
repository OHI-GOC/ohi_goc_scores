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
# Fisheries groups use layers/fis_weights.csv. A group with weight 0,
# or a group missing from that region, has blank summary scores. The
# fisheries pressure is the weighted mean of the groups that remain.
# It is saved with subgoal FIS and sector left blank, and written to
# scores.csv as goal FIS.
# Mariculture sectors use layers/mar_weights.csv in the same way.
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
# Habitat services (HS) copy the ecological vulnerabilities from the
# matching biodiversity habitat, then calculate each pressure score from
# those values. The social score uses the social pressures marked on that
# service. The habitat pressure is the average of the ecological quadratic
# mean and the social mean. Carbon storage (SEQ), coastal protection (PRO),
# and filtration (FIL) then weight habitats with cst_weight, cpr_weight,
# and fil_weight. A weight of 0 leaves that habitat blank and out of the
# score. The HS pressure is the equal mean of the three services. A blank
# service is left out. scores.csv uses the same names: SEQ, PRO, and FIL.
#
# Iconic species (SP, subgoal ICO) copies ecological vulnerabilities from
# the fisheries group or biodiversity habitat named in pressure_source.
# Social scores use the pressures marked on iconic species. Pelagic,
# benthic, and coastal fish are scored from those copied vulnerabilities,
# then averaged into one fish sector. A fisheries group with no catch in
# that region is left out of the fish average. The three fish groups are
# not saved. layers/ico_weight.csv then keeps groups with present 1 and
# leaves out present 0. The iconic-species pressure is the equal mean of
# the groups that remain. It is written to scores.csv as goal ICO.
# Lasting special places (SP, subgoal LSP) copy ecological vulnerabilities
# from the biodiversity habitat named in pressure_source. Dive averages
# coral, rocky reef, and the human rows into one dive sector. A habitat
# that is absent from the region is left out of that average. Protected
# areas have no ecological vulnerabilities, so their pressure is the social
# score. Fishing places use the catch-weighted fisheries ecological score,
# and the individual fishing rows stay blank. Social scores use the
# pressures marked on each lasting-special-place type. layers/lsp_weight.csv
# keeps types marked yes and leaves out types marked no, as an equal mean.
# The type "other" is not in the matrix and is left out. Coastal community
# engagement (CCE) is saved with a blank pressure until it is scored. Sense of
# place is the equal mean of iconic species and lasting special places. A blank
# subgoal is left out, so CCE does not change that average. Sense of place
# is written to scores.csv as goal SP, lasting special places as goal LSP,
# and coastal community engagement as goal CCE.
#
# Economies (LE, subgoal ECO) copies ecological vulnerabilities from
# tourism for the marine tourism sector. Food provisioning uses the food
# provision pressure score as its ecological score, and the individual
# food rows stay blank. Infrastructure uses the ecological vulnerabilities
# in the matrix. Social scores use the pressures marked on economies.
# layers/eco_weight.csv weights the three sectors. A weight of 0, or a
# missing weight, leaves that sector out. A scenario year uses the latest
# census year that is not after it. The economies pressure is written to
# scores.csv as goal ECO. Livelihoods (LE, subgoal LIV) are scored the
# same way. Infrastructure copies the economies infrastructure
# vulnerabilities. layers/liv_weight.csv weights the three sectors. The
# livelihoods pressure is written to scores.csv as goal LIV. Livelihoods
# and economies is the equal mean of those two scores, written as goal LE.
#
# Natural products (NP) copies ecological vulnerabilities from fisheries
# small pelagics for fish oil and fish meal. Ornamentals, fish residues,
# and coastal mining use the ecological vulnerabilities in the matrix.
# Fish residues have no ecological vulnerability above 0, so that product's
# pressure is the social score. Social scores use the pressures marked on
# natural products. layers/np_weight.csv keeps products with weight 1 and
# leaves out weight 0. The natural-products pressure is the equal mean of
# the products that remain. It is written to scores.csv as goal NP.
#
# Rows for the goals it builds are replaced.

build_pressures <- function(
  goals = c("TR", "BD", "FP", "CW", "AO", "HS", "SP", "LE", "NP"),
  fis_weights_file = here::here("layers", "fis_weights.csv"),
  mar_weights_file = here::here("layers", "mar_weights.csv"),
  ico_weights_file = here::here("layers", "ico_weight.csv"),
  lsp_weights_file = here::here("layers", "lsp_weight.csv"),
  eco_weights_file = here::here("layers", "eco_weight.csv"),
  liv_weights_file = here::here("layers", "liv_weight.csv"),
  np_weights_file = here::here("layers", "np_weight.csv"),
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
    # Coastal community engagement is saved later as a blank score.
    filter(goal != "SP" | subgoal %in% c("ICO", "LSP")) %>%
    transmute(
      goal = as.character(goal),
      subgoal = as.character(subgoal),
      sector = as.character(sector),
      category = str_to_lower(str_trim(as.character(category))),
      pressure = as.character(pressure_id),
      pressure_source = as.character(pressure_source),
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

  kept <- matrix %>%
    filter(has_layer) %>%
    copy_habitat_vulnerability(matrix_file) %>%
    copy_iconic_vulnerability(matrix_file) %>%
    copy_economy_tourism(matrix_file) %>%
    copy_livelihood_infrastructure(matrix_file) %>%
    copy_natural_product_pelagics(matrix_file) %>%
    mutate(score_sector = iconic_score_sector(goal, subgoal, sector, pressure_source))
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
    select(goal, subgoal, sector, score_sector, category, pressure, vulnerability) %>%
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
      rgn_id, goal, subgoal, sector, score_sector, year, category, pressure,
      vulnerability, pressure_score, score, data_year
    ) %>%
    arrange(rgn_id, year, category, pressure)

  pressures <- collapse_lasting_dive(pressures, layers_dir)
  pressures <- collapse_iconic_fish(pressures, fis_weights_file)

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
      pressure_mean = case_when(
        # Protected areas are sensitive only to social pressures.
        goal == "SP" & subgoal == "LSP" & sector == "pa" &
          is.na(ecological) & !is.na(social) ~ social,
        # Fish residues have no ecological vulnerability above 0.
        goal == "NP" & is.na(ecological) & !is.na(social) ~ social,
        TRUE ~ round((ecological + social) / 2, 6)
      )
    )

  summary <- apply_habitat_presence(summary, matrix, layers_dir)
  summary <- apply_fishery_weights(summary, matrix, fis_weights_file, mar_weights_file)
  summary <- apply_artisanal_ecology(summary, pressures_file, fis_weights_file)
  summary <- add_blank_coastal_access(summary)
  summary <- add_blank_coastal_engagement(summary)
  summary <- apply_service_weights(summary, layers_dir)
  summary <- apply_iconic_presence(summary, ico_weights_file)
  summary <- apply_lasting_fish_ecology(summary, pressures_file, fis_weights_file)
  summary <- apply_lasting_presence(summary, lsp_weights_file)
  summary <- apply_economy_food(summary, layers_dir)
  summary <- apply_economy_weights(summary, eco_weights_file)
  summary <- apply_livelihood_weights(summary, liv_weights_file)
  summary <- apply_natural_product_weights(summary, np_weights_file)

  goal_pressure <- summary %>%
    group_by(rgn_id, goal, subgoal, year) %>%
    summarise(
      weight_source = weight_source[1],
      pressure_mean = combine_pressure(pressure_mean, component_weight, weight_source),
      .groups = "drop"
    ) %>%
    mutate(subgoal = if_else(
      uses_sector_weights(weight_source) |
        (!is.na(weight_source) & weight_source %in% c("ico_weight", "lsp_weight", "eco_weight", "liv_weight", "np_weight")) |
        subgoal %in% "CCE" |
        goal %in% c("AO", "HS"),
      subgoal,
      NA_character_
    )) %>%
    select(-weight_source)

  goal_pressure <- bind_rows(
    goal_pressure,
    food_provision_pressure(goal_pressure, layers_dir),
    artisanal_opportunity_pressure(goal_pressure),
    habitat_services_pressure(goal_pressure),
    sense_of_place_pressure(goal_pressure),
    livelihoods_economies_pressure(goal_pressure)
  )

  pressures <- bind_rows(
    pressures %>%
      blank_unweighted_service_rows(layers_dir) %>%
      blank_unweighted_iconic_rows(ico_weights_file) %>%
      blank_unweighted_lasting_rows(lsp_weights_file) %>%
      blank_unweighted_economy_rows(eco_weights_file) %>%
      blank_unweighted_livelihood_rows(liv_weights_file) %>%
      blank_unweighted_natural_product_rows(np_weights_file) %>%
      select(rgn_id, goal, subgoal, sector, year, category, pressure, score),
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
    # Coastal community engagement already has this blank score row in the summary.
    filter(!(goal == "SP" & subgoal %in% "CCE")) %>%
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

# Coastal community engagement is kept as a blank component. The pressure is not calculated yet.
add_blank_coastal_engagement <- function(summary) {
  if (!any(summary$goal == "SP" & summary$subgoal == "ICO", na.rm = TRUE)) {
    return(summary)
  }
  if (any(summary$goal == "SP" & summary$subgoal == "CCE", na.rm = TRUE)) {
    return(summary)
  }

  blank <- summary %>%
    filter(goal == "SP", subgoal == "ICO") %>%
    distinct(rgn_id, year, .keep_all = TRUE) %>%
    mutate(
      subgoal = "CCE",
      subgoal_key = "CCE",
      sector = NA_character_,
      sector_key = "",
      ecological = NA_real_,
      social_sum = NA_real_,
      n_social = NA_integer_,
      social = NA_real_,
      pressure_mean = NA_real_,
      weight_source = NA_character_,
      component_weight = NA_real_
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

# Fish oil and fish meal takes its ecological vulnerabilities from fisheries small pelagics.
# Social vulnerabilities stay on natural products.
copy_natural_product_pelagics <- function(kept, matrix_file) {
  if (!any(kept$goal == "NP" & kept$category == "ecological", na.rm = TRUE)) {
    return(kept)
  }

  pelagic <- read_csv(matrix_file, show_col_types = FALSE) %>%
    filter(
      goal == "FP",
      subgoal == "FIS",
      sector == "small_pelagic",
      str_to_lower(str_trim(as.character(category))) == "ecological"
    ) %>%
    transmute(
      pressure = as.character(pressure_id),
      pelagic_vulnerability = suppressWarnings(as.numeric(sensitivity))
    ) %>%
    distinct(pressure, .keep_all = TRUE)

  kept %>%
    left_join(pelagic, by = "pressure") %>%
    mutate(
      vulnerability = if_else(
        goal == "NP" & category == "ecological" &
          !is.na(pressure_source) & pressure_source == "fis_small_pelagics",
        pelagic_vulnerability,
        vulnerability
      )
    ) %>%
    select(-pelagic_vulnerability)
}

# A product with weight 0, or no weight row, is left out.
# The weight does not change by year.
apply_natural_product_weights <- function(summary, np_weights_file) {
  if (!any(summary$goal == "NP", na.rm = TRUE)) {
    return(summary)
  }

  weights <- read_natural_product_weights(np_weights_file)

  summary %>%
    left_join(weights, by = c("rgn_id", "sector")) %>%
    mutate(
      product_out = goal == "NP" & (is.na(np_component_weight) | np_component_weight == 0),
      ecological = if_else(product_out, NA_real_, ecological),
      social = if_else(product_out, NA_real_, social),
      pressure_mean = if_else(product_out, NA_real_, pressure_mean),
      component_weight = if_else(
        goal == "NP",
        if_else(product_out, 0, np_component_weight),
        component_weight
      )
    ) %>%
    select(-np_component_weight, -product_out)
}

blank_unweighted_natural_product_rows <- function(pressures, np_weights_file) {
  if (!any(pressures$goal == "NP", na.rm = TRUE)) {
    return(pressures)
  }

  weights <- read_natural_product_weights(np_weights_file)

  pressures %>%
    left_join(weights, by = c("rgn_id", "sector")) %>%
    mutate(
      score = if_else(
        goal == "NP" & (is.na(np_component_weight) | np_component_weight == 0),
        NA_real_,
        score
      )
    ) %>%
    select(-np_component_weight)
}

read_natural_product_weights <- function(path) {
  if (!file.exists(path)) {
    stop("Natural product weights were not found at ", path, call. = FALSE)
  }
  read_csv(path, show_col_types = FALSE) %>%
    transmute(
      rgn_id = standard_pressure_rgn_id(rgn_id),
      sector = as.character(product),
      np_component_weight = suppressWarnings(as.numeric(weight))
    ) %>%
    distinct(rgn_id, sector, .keep_all = TRUE)
}

# Marine tourism takes its ecological vulnerabilities from the tourism goal.
# Social vulnerabilities stay on the livelihoods or economies sector.
copy_economy_tourism <- function(kept, matrix_file) {
  if (!any(kept$goal == "LE" & kept$subgoal %in% c("ECO", "LIV") & kept$category == "ecological", na.rm = TRUE)) {
    return(kept)
  }

  tourism <- read_csv(matrix_file, show_col_types = FALSE) %>%
    filter(
      goal == "TR",
      str_to_lower(str_trim(as.character(category))) == "ecological"
    ) %>%
    transmute(
      pressure = as.character(pressure_id),
      tourism_vulnerability = suppressWarnings(as.numeric(sensitivity))
    ) %>%
    distinct(pressure, .keep_all = TRUE)

  kept %>%
    left_join(tourism, by = "pressure") %>%
    mutate(
      vulnerability = if_else(
        goal == "LE" & subgoal %in% c("ECO", "LIV") & category == "ecological" &
          !is.na(pressure_source) & pressure_source == "tr",
        tourism_vulnerability,
        vulnerability
      )
    ) %>%
    select(-tourism_vulnerability)
}

# Livelihoods infrastructure uses the economies infrastructure vulnerabilities.
# Social vulnerabilities stay on livelihoods.
copy_livelihood_infrastructure <- function(kept, matrix_file) {
  if (!any(kept$goal == "LE" & kept$subgoal == "LIV" & kept$category == "ecological", na.rm = TRUE)) {
    return(kept)
  }

  infrastructure <- read_csv(matrix_file, show_col_types = FALSE) %>%
    filter(
      goal == "LE",
      subgoal == "ECO",
      sector == "infrastructure",
      str_to_lower(str_trim(as.character(category))) == "ecological"
    ) %>%
    transmute(
      pressure = as.character(pressure_id),
      infrastructure_vulnerability = suppressWarnings(as.numeric(sensitivity))
    ) %>%
    distinct(pressure, .keep_all = TRUE)

  kept %>%
    left_join(infrastructure, by = "pressure") %>%
    mutate(
      vulnerability = if_else(
        goal == "LE" & subgoal == "LIV" & category == "ecological" &
          !is.na(pressure_source) & pressure_source == "eco_infrastructure",
        infrastructure_vulnerability,
        vulnerability
      )
    ) %>%
    select(-infrastructure_vulnerability)
}

# Food provisioning uses the food-provision pressure as its ecological score.
# The individual pressure rows stay blank. Social stays on the subgoal.
apply_economy_food <- function(summary, layers_dir) {
  if (!any(summary$goal == "LE" & summary$subgoal %in% c("ECO", "LIV") & summary$sector == "food_provisioning", na.rm = TRUE)) {
    return(summary)
  }

  parts <- summary %>%
    filter(goal == "FP", subgoal %in% c("FIS", "MAR")) %>%
    group_by(rgn_id, goal, subgoal, year) %>%
    summarise(
      weight_source = weight_source[1],
      pressure_mean = combine_pressure(pressure_mean, component_weight, weight_source),
      .groups = "drop"
    )

  if (nrow(parts) == 0) {
    stop("Food provision scores are needed before livelihoods and economies can be scored.", call. = FALSE)
  }

  food <- food_provision_pressure(parts, layers_dir) %>%
    transmute(
      rgn_id,
      year,
      food_pressure = pressure_mean
    )

  summary %>%
    left_join(food, by = c("rgn_id", "year")) %>%
    mutate(
      use_food = goal == "LE" & subgoal %in% c("ECO", "LIV") & sector == "food_provisioning",
      ecological = if_else(use_food, food_pressure, ecological),
      pressure_mean = if_else(
        use_food,
        round((ecological + social) / 2, 6),
        pressure_mean
      )
    ) %>%
    select(-food_pressure, -use_food)
}

# Census weights are one value per region, year, and sector.
# A weight of 0, or a missing weight, is left out of the average.
# A scenario year uses the latest census year that is not after it.
apply_economy_weights <- function(summary, eco_weights_file) {
  apply_census_sector_weights(summary, eco_weights_file, "ECO")
}

apply_livelihood_weights <- function(summary, liv_weights_file) {
  apply_census_sector_weights(summary, liv_weights_file, "LIV")
}

apply_census_sector_weights <- function(summary, weights_file, target_subgoal) {
  if (!any(summary$goal == "LE" & summary$subgoal == target_subgoal, na.rm = TRUE)) {
    return(summary)
  }

  weights <- economy_weights_for_years(weights_file, unique(summary$year))

  summary %>%
    left_join(weights, by = c("rgn_id", "year", "sector")) %>%
    mutate(
      census_out = goal == "LE" & subgoal == target_subgoal &
        (is.na(eco_component_weight) | eco_component_weight == 0),
      ecological = if_else(census_out, NA_real_, ecological),
      social = if_else(census_out, NA_real_, social),
      pressure_mean = if_else(census_out, NA_real_, pressure_mean),
      component_weight = if_else(
        goal == "LE" & subgoal == target_subgoal,
        if_else(census_out, 0, eco_component_weight),
        component_weight
      )
    ) %>%
    select(-eco_component_weight, -census_out)
}

blank_unweighted_economy_rows <- function(pressures, eco_weights_file) {
  blank_unweighted_census_rows(pressures, eco_weights_file, "ECO")
}

blank_unweighted_livelihood_rows <- function(pressures, liv_weights_file) {
  blank_unweighted_census_rows(pressures, liv_weights_file, "LIV")
}

blank_unweighted_census_rows <- function(pressures, weights_file, target_subgoal) {
  if (!any(pressures$goal == "LE" & pressures$subgoal == target_subgoal, na.rm = TRUE)) {
    return(pressures)
  }

  weights <- economy_weights_for_years(weights_file, unique(pressures$year))

  pressures %>%
    left_join(weights, by = c("rgn_id", "year", "sector")) %>%
    mutate(
      score = if_else(
        goal == "LE" & subgoal == target_subgoal &
          (is.na(eco_component_weight) | eco_component_weight == 0),
        NA_real_,
        score
      )
    ) %>%
    select(-eco_component_weight)
}

# Livelihoods and economies is the equal mean of the two subgoals.
# A blank subgoal is left out.
livelihoods_economies_pressure <- function(goal_pressure) {
  if (!any(goal_pressure$goal == "LE" & goal_pressure$subgoal %in% c("LIV", "ECO"), na.rm = TRUE)) {
    return(goal_pressure[0, ])
  }

  goal_pressure %>%
    filter(goal == "LE", subgoal %in% c("LIV", "ECO")) %>%
    group_by(rgn_id, year) %>%
    summarise(
      pressure_mean = mean_present(pressure_mean),
      .groups = "drop"
    ) %>%
    transmute(
      rgn_id,
      goal = "LE",
      subgoal = NA_character_,
      year = year,
      pressure_mean = pressure_mean
    )
}

economy_weights_for_years <- function(path, years) {
  if (!file.exists(path)) {
    stop("Economy weights were not found at ", path, call. = FALSE)
  }

  observed <- read_csv(path, show_col_types = FALSE) %>%
    transmute(
      rgn_id = standard_pressure_rgn_id(rgn_id),
      year = as.integer(year),
      sector = as.character(sector),
      weight = suppressWarnings(as.numeric(weight))
    ) %>%
    filter(!is.na(rgn_id), rgn_id != "", !is.na(year), !is.na(weight))

  expand_grid(
    rgn_id = unique(observed$rgn_id),
    sector = unique(observed$sector),
    year = as.integer(years)
  ) %>%
    group_by(rgn_id, sector) %>%
    group_modify(function(targets, key) {
      region_weights <- observed %>%
        filter(rgn_id == key$rgn_id, sector == key$sector)
      targets %>%
        mutate(eco_component_weight = census_weight_for_year(
          region_weights$year,
          region_weights$weight,
          targets$year
        ))
    }) %>%
    ungroup()
}

# The latest census year that is not after the scenario year.
# A year before the first census uses that first census.
census_weight_for_year <- function(observed_years, observed_weights, target_years) {
  n_years <- length(target_years)
  if (length(observed_years) == 0) {
    return(rep(NA_real_, n_years))
  }

  order_years <- order(observed_years)
  observed_years <- observed_years[order_years]
  observed_weights <- observed_weights[order_years]

  weight <- rep(NA_real_, n_years)
  for (i in seq_len(n_years)) {
    earlier <- which(observed_years <= target_years[i])
    pick <- if (length(earlier) > 0) earlier[length(earlier)] else 1L
    weight[i] <- observed_weights[pick]
  }
  weight
}

# Ecological vulnerabilities on iconic species come from the component
# named in pressure_source. Social vulnerabilities stay on iconic species.
copy_iconic_vulnerability <- function(kept, matrix_file) {
  if (!any(kept$goal == "SP" & kept$subgoal %in% c("ICO", "LSP") & kept$category == "ecological", na.rm = TRUE)) {
    return(kept)
  }

  source <- read_csv(matrix_file, show_col_types = FALSE) %>%
    filter(str_to_lower(str_trim(as.character(category))) == "ecological") %>%
    mutate(
      source_goal = as.character(goal),
      source_sector = as.character(sector),
      pressure = as.character(pressure_id)
    ) %>%
    filter(
      (source_goal == "FP" & subgoal == "FIS") |
        (source_goal == "BD" & subgoal == "HAB")
    ) %>%
    transmute(
      source_goal,
      source_sector,
      pressure,
      source_vulnerability = suppressWarnings(as.numeric(sensitivity))
    ) %>%
    distinct(source_goal, source_sector, pressure, .keep_all = TRUE)

  kept %>%
    mutate(
      source_goal = iconic_source_goal(pressure_source),
      source_sector = iconic_source_sector(pressure_source)
    ) %>%
    left_join(source, by = c("source_goal", "source_sector", "pressure")) %>%
    mutate(
      vulnerability = if_else(
        goal == "SP" & subgoal %in% c("ICO", "LSP") & category == "ecological" & !is.na(source_sector),
        source_vulnerability,
        vulnerability
      )
    ) %>%
    select(-source_goal, -source_sector, -source_vulnerability)
}

# fis_pelagics is the pelagic fisheries group. bd_coral is the coral habitat.
iconic_source_sector <- function(pressure_source) {
  src <- as.character(pressure_source)
  case_when(
    is.na(src) | str_to_lower(str_trim(src)) == "na" ~ NA_character_,
    str_starts(src, "bd_") ~ str_remove(src, "^bd_"),
    str_starts(src, "fis_") ~ str_remove(src, "^fis_"),
    src %in% c(
      "benthic_finfish", "coastal_finfish", "pelagics", "sharks",
      "shellfish", "shrimp", "crustaceans", "small_pelagic"
    ) ~ src,
    TRUE ~ NA_character_
  )
}

iconic_source_goal <- function(pressure_source) {
  src <- as.character(pressure_source)
  sector <- iconic_source_sector(src)
  case_when(
    is.na(sector) ~ NA_character_,
    str_starts(src, "bd_") ~ "BD",
    TRUE ~ "FP"
  )
}

# Fish groups and dive habitats are scored separately, then averaged back.
iconic_score_sector <- function(goal, subgoal, sector, pressure_source) {
  fish_sources <- c("fis_pelagics", "benthic_finfish", "coastal_finfish")
  dive_habitats <- c("bd_coral", "bd_rocky_reef")
  source <- as.character(pressure_source)
  human_dive <- goal == "SP" & subgoal == "LSP" & sector == "dive" &
    (is.na(source) | str_to_lower(str_trim(source)) == "na")
  case_when(
    goal == "SP" & subgoal == "ICO" & sector == "fish" & source %in% fish_sources ~ source,
    goal == "SP" & subgoal == "LSP" & sector == "dive" & source %in% dive_habitats ~ source,
    human_dive ~ "dive_human",
    TRUE ~ sector
  )
}

# Average the three fish groups into the fish sector.
# A group with no catch in that region, or a weight of 0, is left out.
collapse_iconic_fish <- function(pressures, fis_weights_file) {
  fish_sources <- c("fis_pelagics", "benthic_finfish", "coastal_finfish")
  if (!any(pressures$goal == "SP" & pressures$subgoal == "ICO" & pressures$score_sector %in% fish_sources, na.rm = TRUE)) {
    return(pressures %>% select(-score_sector))
  }

  active <- read_sector_weights(
    fis_weights_file, "fis_weights", "fis_category", "fis_weight"
  ) %>%
    filter(sector %in% c("pelagics", "benthic_finfish", "coastal_finfish")) %>%
    transmute(
      rgn_id,
      score_sector = if_else(sector == "pelagics", "fis_pelagics", sector),
      fish_active = !is.na(component_weight) & component_weight > 0
    ) %>%
    distinct(rgn_id, score_sector, .keep_all = TRUE)

  fish <- pressures %>%
    filter(goal == "SP", subgoal == "ICO", score_sector %in% fish_sources) %>%
    left_join(active, by = c("rgn_id", "score_sector")) %>%
    mutate(
      score = if_else(fish_active %in% TRUE, score, NA_real_),
      vulnerability = if_else(fish_active %in% TRUE, vulnerability, NA_real_)
    ) %>%
    group_by(rgn_id, goal, subgoal, sector, year, category, pressure) %>%
    summarise(
      score = mean_present(score),
      vulnerability = if (all(is.na(vulnerability))) NA_real_ else max(vulnerability, na.rm = TRUE),
      .groups = "drop"
    )

  bind_rows(
    pressures %>% filter(!(goal == "SP" & subgoal == "ICO" & score_sector %in% fish_sources)),
    fish
  ) %>%
    select(-score_sector)
}

# A group with present 0, or no presence row, is left out of iconic species.
apply_iconic_presence <- function(summary, ico_weights_file) {
  if (!any(summary$goal == "SP" & summary$subgoal == "ICO", na.rm = TRUE)) {
    return(summary)
  }

  presence <- read_iconic_presence(ico_weights_file)

  summary %>%
    left_join(presence, by = c("rgn_id", "sector")) %>%
    mutate(
      iconic_out = goal == "SP" & subgoal == "ICO" & (is.na(present) | present == 0),
      ecological = if_else(iconic_out, NA_real_, ecological),
      social = if_else(iconic_out, NA_real_, social),
      pressure_mean = if_else(iconic_out, NA_real_, pressure_mean)
    ) %>%
    select(-present, -iconic_out)
}

# Present 0 leaves the individual pressure scores blank.
blank_unweighted_iconic_rows <- function(pressures, ico_weights_file) {
  if (!any(pressures$goal == "SP" & pressures$subgoal == "ICO", na.rm = TRUE)) {
    return(pressures)
  }

  presence <- read_iconic_presence(ico_weights_file)

  pressures %>%
    left_join(presence, by = c("rgn_id", "sector")) %>%
    mutate(
      score = if_else(
        goal == "SP" & subgoal == "ICO" & (is.na(present) | present == 0),
        NA_real_,
        score
      )
    ) %>%
    select(-present)
}

read_iconic_presence <- function(path) {
  read_place_presence(path, "sector", "Iconic species weights")
}

# Average coral, rocky reef, and the human rows into the dive sector.
# A habitat that is absent in the region is left out of that average.
collapse_lasting_dive <- function(pressures, layers_dir) {
  dive_sources <- c("bd_coral", "bd_rocky_reef", "dive_human")
  if (!any(pressures$goal == "SP" & pressures$subgoal == "LSP" & pressures$score_sector %in% dive_sources, na.rm = TRUE)) {
    return(pressures)
  }

  habitat_path <- file.path(layers_dir, "habitat_weight.csv")
  if (!file.exists(habitat_path)) {
    stop("habitat_weight.csv was not found in ", layers_dir, call. = FALSE)
  }

  habitat <- read_csv(habitat_path, show_col_types = FALSE) %>%
    transmute(
      rgn_id = standard_pressure_rgn_id(rgn_id),
      score_sector = paste0("bd_", as.character(habitat)),
      habitat_present = suppressWarnings(as.numeric(weight)) == 1
    ) %>%
    filter(score_sector %in% c("bd_coral", "bd_rocky_reef")) %>%
    distinct(rgn_id, score_sector, .keep_all = TRUE)

  dive <- pressures %>%
    filter(goal == "SP", subgoal == "LSP", score_sector %in% dive_sources) %>%
    left_join(habitat, by = c("rgn_id", "score_sector")) %>%
    mutate(
      source_on = score_sector == "dive_human" | habitat_present %in% TRUE,
      score = if_else(source_on, score, NA_real_),
      vulnerability = if_else(source_on, vulnerability, NA_real_)
    ) %>%
    group_by(rgn_id, goal, subgoal, sector, year, category, pressure) %>%
    summarise(
      score = mean_present(score),
      vulnerability = if (all(is.na(vulnerability))) NA_real_ else max(vulnerability, na.rm = TRUE),
      .groups = "drop"
    )

  bind_rows(
    pressures %>% filter(!(goal == "SP" & subgoal == "LSP" & score_sector %in% dive_sources)),
    dive
  )
}

# Fishing places take their ecological score from the fisheries groups.
# The individual pressure rows stay blank. Social stays on this type.
apply_lasting_fish_ecology <- function(summary, pressures_file, fis_weights_file) {
  if (!any(summary$goal == "SP" & summary$subgoal == "LSP" & summary$sector == "fish", na.rm = TRUE)) {
    return(summary)
  }

  ecology <- fisheries_ecological_score(summary, pressures_file, fis_weights_file)

  summary %>%
    left_join(ecology, by = c("rgn_id", "year")) %>%
    mutate(
      use_fisheries = goal == "SP" & subgoal == "LSP" & sector == "fish",
      ecological = if_else(use_fisheries, fis_ecological, ecological),
      pressure_mean = if_else(
        use_fisheries,
        round((ecological + social) / 2, 6),
        pressure_mean
      )
    ) %>%
    select(-fis_ecological, -use_fisheries)
}

# A type marked no, or with no presence row, is left out.
apply_lasting_presence <- function(summary, lsp_weights_file) {
  if (!any(summary$goal == "SP" & summary$subgoal == "LSP", na.rm = TRUE)) {
    return(summary)
  }

  presence <- read_place_presence(lsp_weights_file, "lsp_type", "Lasting special place weights")

  summary %>%
    left_join(presence, by = c("rgn_id", "sector")) %>%
    mutate(
      lasting_out = goal == "SP" & subgoal == "LSP" & (is.na(present) | present == 0),
      ecological = if_else(lasting_out, NA_real_, ecological),
      social = if_else(lasting_out, NA_real_, social),
      pressure_mean = if_else(lasting_out, NA_real_, pressure_mean)
    ) %>%
    select(-present, -lasting_out)
}

blank_unweighted_lasting_rows <- function(pressures, lsp_weights_file) {
  if (!any(pressures$goal == "SP" & pressures$subgoal == "LSP", na.rm = TRUE)) {
    return(pressures)
  }

  presence <- read_place_presence(lsp_weights_file, "lsp_type", "Lasting special place weights")

  pressures %>%
    left_join(presence, by = c("rgn_id", "sector")) %>%
    mutate(
      score = if_else(
        goal == "SP" & subgoal == "LSP" & (is.na(present) | present == 0),
        NA_real_,
        score
      )
    ) %>%
    select(-present)
}

# yes and 1 stay in. no and 0 are left out.
read_place_presence <- function(path, type_col, label) {
  if (!file.exists(path)) {
    stop(label, " were not found at ", path, call. = FALSE)
  }
  read_csv(path, show_col_types = FALSE) %>%
    transmute(
      rgn_id = standard_pressure_rgn_id(rgn_id),
      sector = as.character(.data[[type_col]]),
      present = place_present(present)
    ) %>%
    distinct(rgn_id, sector, .keep_all = TRUE)
}

place_present <- function(x) {
  text <- str_to_lower(str_trim(as.character(x)))
  number <- suppressWarnings(as.numeric(text))
  case_when(
    text %in% c("yes", "y") ~ 1,
    text %in% c("no", "n") ~ 0,
    TRUE ~ number
  )
}

# Sense of place is the equal mean of the scored subgoals.
# A blank subgoal, such as coastal community engagement, is left out.
sense_of_place_pressure <- function(goal_pressure) {
  if (!any(goal_pressure$goal == "SP" & goal_pressure$subgoal %in% c("ICO", "LSP"), na.rm = TRUE)) {
    return(goal_pressure[0, ])
  }

  goal_pressure %>%
    filter(goal == "SP", subgoal %in% c("ICO", "LSP", "CCE")) %>%
    group_by(rgn_id, year) %>%
    summarise(
      pressure_mean = mean_present(pressure_mean),
      .groups = "drop"
    ) %>%
    transmute(
      rgn_id,
      goal = "SP",
      subgoal = NA_character_,
      year = year,
      pressure_mean = pressure_mean
    )
}

# Ecological vulnerabilities on a habitat service come from the same habitat
# in the biodiversity goal. Social vulnerabilities stay on the service.
copy_habitat_vulnerability <- function(kept, matrix_file) {
  if (!any(kept$goal == "HS" & kept$category == "ecological", na.rm = TRUE)) {
    return(kept)
  }

  habitat <- read_csv(matrix_file, show_col_types = FALSE) %>%
    filter(
      goal == "BD",
      subgoal == "HAB",
      str_to_lower(str_trim(as.character(category))) == "ecological"
    ) %>%
    transmute(
      sector = as.character(sector),
      pressure = as.character(pressure_id),
      habitat_vulnerability = suppressWarnings(as.numeric(sensitivity))
    )

  kept %>%
    left_join(habitat, by = c("sector", "pressure")) %>%
    mutate(
      vulnerability = if_else(
        goal == "HS" & category == "ecological",
        habitat_vulnerability,
        vulnerability
      )
    ) %>%
    select(-habitat_vulnerability)
}

# A habitat with weight 0 is left blank in the saved pressure rows.
# The summary is calculated first, then blanked for those habitats.
blank_unweighted_service_rows <- function(pressures, layers_dir) {
  if (!any(pressures$goal == "HS", na.rm = TRUE)) {
    return(pressures)
  }

  weights <- read_service_weights(layers_dir)

  pressures %>%
    left_join(weights, by = c("rgn_id", "subgoal", "sector")) %>%
    mutate(
      score = if_else(
        goal == "HS" & (is.na(service_weight) | service_weight == 0),
        NA_real_,
        score
      )
    ) %>%
    select(-service_weight)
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
    SEQ = "cst_weight.csv",
    PRO = "cpr_weight.csv",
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
  if (!any(goal_pressure$goal == "HS" & goal_pressure$subgoal %in% c("SEQ", "PRO", "FIL"), na.rm = TRUE)) {
    return(goal_pressure[0, ])
  }

  goal_pressure %>%
    filter(goal == "HS", subgoal %in% c("SEQ", "PRO", "FIL")) %>%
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
  if (any(uses_sector_weights(source)) || any(source %in% c("weighted", "eco_weight", "liv_weight", "np_weight"), na.rm = TRUE)) {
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
        goal == "HS" & subgoal == "SEQ" ~ "SEQ",
        goal == "HS" & subgoal == "PRO" ~ "PRO",
        goal == "HS" & subgoal == "FIL" ~ "FIL",
        goal == "SP" & subgoal == "ICO" ~ "ICO",
        goal == "SP" & subgoal == "LSP" ~ "LSP",
        goal == "SP" & subgoal == "CCE" ~ "CCE",
        goal == "LE" & subgoal == "ECO" ~ "ECO",
        goal == "LE" & subgoal == "LIV" ~ "LIV",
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
