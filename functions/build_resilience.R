# Sync resilience layers and build an overall resilience score.
#
# Resilience is shown on its own. It is not folded into status or pressures.
# It measures social, ecological, and institutional capacity (programs,
# regulations, and investment) that can reduce pressures on the Gulf across
# OHI goals.
#
# Catalog: resilience_files.csv (Google sheet or a local copy).
# Each DONE row names a measured layer, its category, and where the file lives.
# Rows with blank filename/filepath (e.g. IN PROGRESS) are left out.
# associated_pressure is ignored for now.
#
# Categories in the output (like goals in scores.csv):
#   social                          governance, social stability, stewardship
#   ecological                      BD goal status / 100; trend from BD trend
#   programs_regulations_investment program budgets (programs and LSP later)
#   INDEX                           mean of the three category status scores
#
# For each region and year:
#   1. Category status is the simple arithmetic mean of that category's
#      measured components (equal weight). Missing component scores are left out.
#   2. INDEX status is the simple arithmetic mean of the three category scores
#      (all three needed).
#   3. region_0 is the simple arithmetic mean of region_1 through region_9
#      for each category.
#   4. Trend is calc_trend() on social, programs_regulations_investment, and
#      INDEX status series. Ecological trend is BD trend from scores.csv as-is
#      (region_1 through region_9 and region_0), not a status-window regression.
#
# Saved files:
#   resilience_files.csv
#   resilience_layers/{layer_id}.csv   columns: rgn_id, year, score, layer_id
#   resilience_scores.csv
#     columns: category, year, region, dimension, score
#     dimension is status or trend

# Known catalog filenames that differ from the files in _resilience/output.
resilience_filename_fallback <- function(filename) {
  fallbacks <- c(
    "environmental_education_rgn.csv" = "environmental_education_resilience_rgn.csv",
    "marine_investment_resilience.csv" = "coneval_marine_investment_overall.csv"
  )
  if (!is.na(filename) && filename %in% names(fallbacks)) {
    return(unname(fallbacks[[filename]]))
  }
  filename
}

# short_name becomes the layer id: spaces to underscores.
resilience_layer_id <- function(short_name) {
  short_name %>%
    as.character() %>%
    str_trim() %>%
    str_replace_all("\\s+", "_")
}

# TRUE when the catalog row is BD status from scores.csv (ecological stability).
is_bd_scores_layer <- function(filename, filepath) {
  filename <- str_trim(as.character(filename))
  filepath <- str_trim(as.character(filepath))
  identical(filename, "scores.csv") &&
    str_detect(filepath, "(^|/)ohi_goc_scores/?$")
}

# Local folder that matches the catalog filepath after "_resilience/".
# Example: ohi_goc_prep/_resilience/governance/output
#       -> <project>/../_resilience/governance/output
resilience_local_dir <- function(filepath, resilience_root) {
  filepath <- str_replace(as.character(filepath), "\\\\", "/")
  subpath <- filepath
  if (str_detect(filepath, "_resilience/")) {
    subpath <- str_replace(filepath, "^.*_resilience/", "")
  }
  file.path(resilience_root, subpath)
}

# Read the catalog, drop blank rows, keep rows with a short_name and filename.
read_resilience_catalog <- function(catalog) {
  names(catalog) <- str_trim(names(catalog))
  # Drop empty trailing columns from the sheet export.
  catalog <- catalog %>%
    select(where(~ !all(is.na(.) | as.character(.) == "")))
  
  needed <- c("short_name", "category", "filename", "filepath")
  missing <- setdiff(needed, names(catalog))
  if (length(missing) > 0) {
    stop(
      "resilience catalog is missing columns: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  
  catalog %>%
    mutate(
      short_name = str_trim(as.character(short_name)),
      category = str_trim(as.character(category)),
      filename = str_trim(as.character(filename)),
      filepath = str_trim(as.character(filepath)),
      status = if ("status" %in% names(.)) str_trim(as.character(status)) else NA_character_,
      name = if ("name" %in% names(.)) str_trim(as.character(name)) else NA_character_,
      layer_id = resilience_layer_id(short_name)
    ) %>%
    filter(
      !is.na(short_name), short_name != "",
      !is.na(filename), filename != "",
      !is.na(filepath), filepath != ""
    )
}

# Find one resilience csv: local _resilience first, then GitHub.
# Ecological BD uses scores.csv inside ohi_goc_scores.
find_resilience_file <- function(
    filepath,
    filename,
    resilience_root,
    github_repo,
    scores_file = here::here("scores.csv")
) {
  if (is_bd_scores_layer(filename, filepath)) {
    if (file.exists(scores_file)) {
      return(list(path = scores_file, source = "local", filename_used = "scores.csv"))
    }
    return(list(
      path = scores_file,
      source = "missing",
      filename_used = "scores.csv"
    ))
  }
  
  local_name <- resilience_filename_fallback(filename)
  local_dir <- resilience_local_dir(filepath, resilience_root)
  local_path <- file.path(local_dir, local_name)
  if (file.exists(local_path)) {
    return(list(path = local_path, source = "local", filename_used = local_name))
  }
  
  # Try the catalog filename as written, if the fallback differed.
  catalog_path <- file.path(local_dir, filename)
  if (filename != local_name && file.exists(catalog_path)) {
    return(list(path = catalog_path, source = "local", filename_used = filename))
  }
  
  github_name <- resilience_filename_fallback(filename)
  # filepath in the catalog already starts with ohi_goc_prep/_resilience/...
  # GitHub raw root is the repo, so keep filepath as stored when it includes ohi_goc_prep.
  if (str_detect(filepath, "^ohi_goc_prep/")) {
    github_path <- file.path(github_repo, str_replace(filepath, "^ohi_goc_prep/", ""), github_name)
  } else if (str_detect(filepath, "_resilience/")) {
    github_path <- file.path(
      github_repo,
      "_resilience",
      str_replace(filepath, "^.*_resilience/", ""),
      github_name
    )
  } else {
    github_path <- file.path(github_repo, filepath, github_name)
  }
  
  list(path = github_path, source = "github", filename_used = github_name)
}

# BD status from scores.csv, rescaled 0-100 -> 0-1 for resilience.
# Only region_1 through region_9; region_0 is built later in build_resilience().
read_bd_resilience_from_scores <- function(scores_path, layer_id) {
  if (!file.exists(scores_path)) {
    return(list(data = NULL, problem = "scores.csv was not found"))
  }
  
  raw <- tryCatch(
    {
      data <- read_csv(scores_path, show_col_types = FALSE)
      names(data) <- str_trim(names(data))
      list(data = data, problem = NULL)
    },
    error = function(e) list(data = NULL, problem = "scores.csv could not be read")
  )
  if (!is.null(raw$problem)) {
    return(raw)
  }
  
  needed <- c("goal", "year", "region", "dimension", "score")
  missing <- setdiff(needed, names(raw$data))
  if (length(missing) > 0) {
    return(list(
      data = NULL,
      problem = paste("scores.csv is missing columns:", paste(missing, collapse = ", "))
    ))
  }
  
  bd <- raw$data %>%
    filter(
      as.character(goal) == "BD",
      as.character(dimension) == "status",
      as.character(region) %in% goc_regions()
    ) %>%
    transmute(
      rgn_id = standard_rgn_id(region),
      year = as_year(year),
      score = suppressWarnings(as.numeric(score)) / 100
    ) %>%
    filter(!is.na(rgn_id), rgn_id != "", !is.na(year))
  
  if (nrow(bd) == 0) {
    return(list(data = NULL, problem = "no BD status rows in scores.csv"))
  }
  
  gap <- region_year_problem(bd$rgn_id, bd$year)
  if (!is.na(gap)) {
    return(list(data = NULL, problem = gap))
  }
  
  filled <- complete_region_years(bd) %>%
    mutate(layer_id = layer_id) %>%
    round_numbers()
  
  list(data = filled, problem = NULL)
}

# BD trend from scores.csv, used as ecological resilience trend as-is.
# Includes region_1 through region_9 and region_0. Score is not rescaled.
read_bd_trend_from_scores <- function(scores_path) {
  if (!file.exists(scores_path)) {
    return(list(data = NULL, problem = "scores.csv was not found"))
  }
  
  raw <- tryCatch(
    {
      data <- read_csv(scores_path, show_col_types = FALSE)
      names(data) <- str_trim(names(data))
      list(data = data, problem = NULL)
    },
    error = function(e) list(data = NULL, problem = "scores.csv could not be read")
  )
  if (!is.null(raw$problem)) {
    return(raw)
  }
  
  needed <- c("goal", "year", "region", "dimension", "score")
  missing <- setdiff(needed, names(raw$data))
  if (length(missing) > 0) {
    return(list(
      data = NULL,
      problem = paste("scores.csv is missing columns:", paste(missing, collapse = ", "))
    ))
  }
  
  bd_regions <- c(goc_regions(), "region_0")
  bd <- raw$data %>%
    filter(
      as.character(goal) == "BD",
      as.character(dimension) == "trend",
      as.character(region) %in% bd_regions
    ) %>%
    transmute(
      region = standard_rgn_id(region),
      year = as_year(year),
      score = suppressWarnings(as.numeric(score))
    ) %>%
    filter(!is.na(region), region != "", !is.na(year))
  
  if (nrow(bd) == 0) {
    return(list(data = NULL, problem = "no BD trend rows in scores.csv"))
  }
  
  list(data = bd, problem = NULL)
}

# Turn one resilience table into rgn_id, year, score.
# A year-only table (marine investment) is copied to every Gulf region.
standardize_resilience_layer <- function(data, layer_id, scenario_year) {
  names(data) <- str_trim(names(data))
  
  region_name <- first_column(data, c(
    "rgn_id", "region_id", "regions", "rgns", "region",
    "OHI_region_est", "OHI_region_no", "OHI_region"
  ))
  year_name <- first_column(data, c("year", "ano"))
  score_name <- first_column(data, c(
    "score", "resilience", "resilience_score", "effort", "presence_score"
  ))
  
  if (is.na(year_name)) {
    if (is.na(scenario_year)) {
      return(list(data = NULL, problem = "no year column"))
    }
    data <- data %>% mutate(year = as_year(scenario_year))
    year_name <- "year"
  }
  
  if (is.na(score_name)) {
    return(list(data = NULL, problem = "score column was not found"))
  }
  
  # Year-only layer: same score for every region.
  if (is.na(region_name)) {
    yearly <- tibble(
      year = as_year(data[[year_name]]),
      score = suppressWarnings(as.numeric(data[[score_name]]))
    ) %>%
      filter(!is.na(year)) %>%
      distinct(year, .keep_all = TRUE)
    
    if (nrow(yearly) == 0) {
      return(list(data = NULL, problem = "no year rows"))
    }
    
    filled <- expand_grid(rgn_id = goc_regions(), year = yearly$year) %>%
      left_join(yearly, by = "year") %>%
      mutate(layer_id = layer_id) %>%
      round_numbers() %>%
      arrange(rgn_id, year)
    
    return(list(data = filled, problem = NULL))
  }
  
  standardized <- tibble(
    rgn_id = standard_rgn_id(data[[region_name]]),
    year = as_year(data[[year_name]]),
    score = suppressWarnings(as.numeric(data[[score_name]]))
  )
  
  keep <- !is.na(standardized$rgn_id) & standardized$rgn_id != "" & !is.na(standardized$year)
  standardized <- standardized %>% filter(keep)
  
  if (nrow(standardized) == 0) {
    return(list(data = NULL, problem = "no region and year rows"))
  }
  
  gap <- region_year_problem(standardized$rgn_id, standardized$year)
  if (!is.na(gap)) {
    return(list(data = NULL, problem = gap))
  }
  
  filled <- complete_region_years(standardized) %>%
    mutate(layer_id = layer_id) %>%
    round_numbers()
  
  list(data = filled, problem = NULL)
}

# Download or copy each resilience layer into resilience_layers/.
# Saves a cleaned resilience_files.csv beside the project.
# Returns the rows that were not saved.
sync_resilience <- function(
    resilience_url = NULL,
    catalog_file = here::here("resilience_files.csv"),
    resilience_root = here::here("..", "_resilience"),
    layers_dir = here::here("resilience_layers"),
    scenario_year = NULL,
    github_repo = "https://raw.githubusercontent.com/OHI-GOC/ohi_goc_prep/gh-pages",
    scores_file = here::here("scores.csv")
) {
  if (is.null(scenario_year)) {
    scenario_year <- get0("scenario_year", envir = parent.frame(), inherits = TRUE)
  }
  if (is.null(scenario_year) || length(scenario_year) == 0 || any(is.na(scenario_year))) {
    scenario_year <- NA_integer_
  }
  
  catalog <- NULL
  if (!is.null(resilience_url) && resilience_url != "") {
    catalog <- tryCatch(
      read_csv(csv_export_url(resilience_url), show_col_types = FALSE),
      error = function(e) {
        message(
          "Could not download the resilience catalog from Google Sheets. ",
          "Using the local file if it exists."
        )
        NULL
      }
    )
  }
  if (is.null(catalog) && file.exists(catalog_file)) {
    catalog <- read_csv(catalog_file, show_col_types = FALSE)
  }
  if (is.null(catalog)) {
    stop(
      "No resilience catalog found. Pass resilience_url or save resilience_files.csv.",
      call. = FALSE
    )
  }
  
  catalog <- read_resilience_catalog(catalog)
  write_csv(catalog, catalog_file)
  message("Saved ", nrow(catalog), " resilience layer rows to ", catalog_file)
  
  dir.create(layers_dir, showWarnings = FALSE, recursive = TRUE)
  old_files <- list.files(layers_dir, pattern = "\\.csv$", full.names = TRUE)
  if (length(old_files) > 0) {
    unlink(old_files)
  }
  
  copied <- character()
  problems <- tibble(
    layer_id = character(),
    short_name = character(),
    category = character(),
    filename = character(),
    filepath = character(),
    path = character(),
    problem = character()
  )
  
  for (i in seq_len(nrow(catalog))) {
    row <- catalog[i, ]
    
    if (is_bd_scores_layer(row$filename, row$filepath)) {
      standardized <- read_bd_resilience_from_scores(scores_file, row$layer_id)
      if (!is.null(standardized$problem)) {
        problems <- bind_rows(
          problems,
          tibble(
            layer_id = row$layer_id,
            short_name = row$short_name,
            category = row$category,
            filename = row$filename,
            filepath = row$filepath,
            path = scores_file,
            problem = standardized$problem
          )
        )
        next
      }
      destination <- file.path(layers_dir, paste0(row$layer_id, ".csv"))
      write_csv(standardized$data, destination)
      copied <- c(copied, paste0(row$layer_id, ".csv"))
      next
    }
    
    found <- find_resilience_file(
      row$filepath, row$filename, resilience_root, github_repo,
      scores_file = scores_file
    )
    
    if (identical(found$source, "missing")) {
      problems <- bind_rows(
        problems,
        tibble(
          layer_id = row$layer_id,
          short_name = row$short_name,
          category = row$category,
          filename = found$filename_used,
          filepath = row$filepath,
          path = found$path,
          problem = "file was not found"
        )
      )
      next
    }
    
    if (identical(found$source, "local")) {
      raw <- tryCatch(
        {
          data <- read_csv(found$path, show_col_types = FALSE)
          names(data) <- str_trim(names(data))
          list(data = data, problem = NULL)
        },
        error = function(e) list(data = NULL, problem = "file could not be read")
      )
    } else {
      raw <- read_github_csv(found$path)
    }
    
    if (!is.null(raw$problem)) {
      problems <- bind_rows(
        problems,
        tibble(
          layer_id = row$layer_id,
          short_name = row$short_name,
          category = row$category,
          filename = found$filename_used,
          filepath = row$filepath,
          path = found$path,
          problem = raw$problem
        )
      )
      next
    }
    
    standardized <- standardize_resilience_layer(
      raw$data, row$layer_id, scenario_year
    )
    if (!is.null(standardized$problem)) {
      problems <- bind_rows(
        problems,
        tibble(
          layer_id = row$layer_id,
          short_name = row$short_name,
          category = row$category,
          filename = found$filename_used,
          filepath = row$filepath,
          path = found$path,
          problem = standardized$problem
        )
      )
      next
    }
    
    destination <- file.path(layers_dir, paste0(row$layer_id, ".csv"))
    write_csv(standardized$data, destination)
    copied <- c(copied, paste0(row$layer_id, ".csv"))
  }
  
  if (nrow(problems) == 0) {
    message("Saved ", length(copied), " resilience layer(s) to ", layers_dir)
  } else {
    message(
      nrow(problems), " resilience layer(s) were not saved. ",
      length(copied), " layer(s) were saved to ", layers_dir
    )
  }
  
  problems
}

# Simple arithmetic mean of available values. All missing gives NA.
# Used for components within a category and for region_0 across regions.
resilience_mean <- function(values) {
  values <- values[!is.na(values)]
  if (length(values) == 0) {
    return(NA_real_)
  }
  mean(values)
}

# INDEX status: simple arithmetic mean of the three category scores.
# All three must be present. Written so mutate() can pass whole columns at once.
resilience_overall <- function(social, ecological, programs_regulations_investment) {
  ifelse(
    is.na(social) | is.na(ecological) | is.na(programs_regulations_investment),
    NA_real_,
    (social + ecological + programs_regulations_investment) / 3
  )
}

# Build resilience_scores.csv from the saved resilience layers.
build_resilience <- function(
    start_scenario_year,
    scenario_year,
    n_trend_years = 5,
    catalog_file = here::here("resilience_files.csv"),
    layers_dir = here::here("resilience_layers"),
    scores_file = here::here("resilience_scores.csv"),
    ohi_scores_file = here::here("scores.csv")
) {
  if (!file.exists(catalog_file)) {
    stop("Resilience catalog was not found at ", catalog_file, call. = FALSE)
  }
  
  catalog <- read_resilience_catalog(read_csv(catalog_file, show_col_types = FALSE))
  categories <- c("social", "ecological", "programs_regulations_investment")
  regions <- goc_regions()
  scenario_years <- seq(start_scenario_year, scenario_year)
  
  # Read every saved layer. A missing file leaves that measure out.
  layer_rows <- list()
  warnings <- list()
  for (i in seq_len(nrow(catalog))) {
    layer_id <- catalog$layer_id[i]
    category <- catalog$category[i]
    path <- file.path(layers_dir, paste0(layer_id, ".csv"))
    
    if (!file.exists(path)) {
      warnings[[length(warnings) + 1]] <- tibble(
        layer_id = layer_id,
        category = category,
        warning = "layer file was not found"
      )
      next
    }
    if (!category %in% categories) {
      warnings[[length(warnings) + 1]] <- tibble(
        layer_id = layer_id,
        category = category,
        warning = paste("unknown category:", category)
      )
      next
    }
    
    layer_rows[[length(layer_rows) + 1]] <- read_csv(path, show_col_types = FALSE) %>%
      transmute(
        layer_id = layer_id,
        category = category,
        rgn_id = as.character(rgn_id),
        year = as.numeric(year),
        score = as.numeric(score)
      )
  }
  
  if (length(layer_rows) == 0) {
    stop("No resilience layers were found in ", layers_dir, call. = FALSE)
  }
  
  layers <- bind_rows(layer_rows) %>%
    filter(year %in% scenario_years, rgn_id %in% regions)
  
  # One status row for every category, region, and scenario year.
  # Years with no layer data stay NA.
  category_grid <- expand_grid(
    category = categories,
    region = regions,
    year = scenario_years
  )
  
  category_status <- layers %>%
    group_by(category, rgn_id, year) %>%
    summarise(score = resilience_mean(score), .groups = "drop") %>%
    rename(region = rgn_id)
  
  category_status <- category_grid %>%
    left_join(category_status, by = c("category", "region", "year"))
  
  # INDEX status: mean of the three category scores. All three must be present.
  category_wide <- category_status %>%
    pivot_wider(names_from = category, values_from = score)
  
  index_status <- category_wide %>%
    mutate(
      score = resilience_overall(social, ecological, programs_regulations_investment)
    ) %>%
    transmute(
      category = "INDEX",
      year = year,
      region = region,
      dimension = "status",
      score = score
    )
  
  category_rows <- category_status %>%
    transmute(
      category = category,
      year = year,
      region = region,
      dimension = "status",
      score = score
    )
  
  # region_0 status: mean of the nine regions for each category and for INDEX.
  region0_status <- bind_rows(category_rows, index_status) %>%
    group_by(category, year) %>%
    summarise(score = resilience_mean(score), .groups = "drop") %>%
    transmute(
      category = category,
      year = year,
      region = "region_0",
      dimension = "status",
      score = score
    )
  
  status_all <- bind_rows(category_rows, index_status, region0_status)
  
  # Trend for social, programs_regulations_investment, and INDEX: calc_trend()
  # on each status series. Ecological trend comes from BD in scores.csv.
  all_categories <- c(categories, "INDEX")
  all_regions <- c(regions, "region_0")
  trend_categories <- setdiff(all_categories, "ecological")
  trend_rows <- list()
  for (this_category in trend_categories) {
    for (this_region in all_regions) {
      this_status <- status_all %>%
        filter(category == this_category, region == this_region) %>%
        transmute(rgn_id = region, year = year, score = score)
      
      trend_rows[[length(trend_rows) + 1]] <- calc_trend(
        this_status,
        n_trend_years = n_trend_years,
        min_years = 3
      ) %>%
        transmute(
          category = this_category,
          year = year,
          region = rgn_id,
          dimension = "trend",
          score = score
        )
    }
  }
  
  # Ecological trend: BD trend from scores.csv as-is (all regions, including
  # region_0). Blank if scores.csv is missing or has no BD trend rows.
  bd_trend <- read_bd_trend_from_scores(ohi_scores_file)
  if (!is.null(bd_trend$problem)) {
    warnings[[length(warnings) + 1]] <- tibble(
      layer_id = "ecological_stability",
      category = "ecological",
      warning = bd_trend$problem
    )
    ecological_trend <- expand_grid(
      category = "ecological",
      year = scenario_years,
      region = all_regions,
      dimension = "trend",
      score = NA_real_
    )
  } else {
    ecological_trend <- expand_grid(
      category = "ecological",
      year = scenario_years,
      region = all_regions,
      dimension = "trend"
    ) %>%
      left_join(
        bd_trend$data %>%
          filter(year %in% scenario_years, region %in% all_regions) %>%
          transmute(region, year, score),
        by = c("region", "year")
      )
  }
  
  # No status for that category-region-year means no trend either.
  status_lookup <- status_all %>%
    transmute(category, region, year, status_score = score)
  
  trend_all <- bind_rows(trend_rows, ecological_trend) %>%
    left_join(status_lookup, by = c("category", "region", "year")) %>%
    mutate(score = if_else(is.na(status_score), NA_real_, score)) %>%
    select(category, year, region, dimension, score)
  
  scores <- bind_rows(status_all, trend_all) %>%
    mutate(score = round(score, 2)) %>%
    arrange(
      match(category, all_categories),
      region,
      year,
      dimension
    ) %>%
    select(category, year, region, dimension, score)
  
  write_csv(scores, scores_file)
  message("Saved resilience scores to ", scores_file)
  
  report <- bind_rows(warnings)
  if (nrow(report) == 0) {
    message("No resilience warnings.")
    return(invisible(scores))
  }
  
  message(nrow(report), " resilience warning(s).")
  print(report)
  invisible(scores)
}
