# Helpers used by sync_layers().
# The sync function stays the step-by-step loop. These functions do one job each.

# Download one csv. A missing link is "file not found".
read_github_csv <- function(url) {
  tryCatch(
    {
      data <- read_csv(url, show_col_types = FALSE)
      names(data) <- str_trim(names(data))
      list(data = data, problem = NULL)
    },
    error = function(e) {
      message_text <- conditionMessage(e)
      problem <- if (str_detect(message_text, "404|Cannot open|cannot open|HTTP error")) {
        "file not found"
      } else {
        "file could not be read"
      }
      list(data = NULL, problem = problem)
    }
  )
}

# Rename one downloaded file to rgn_id, year, score, and add layer_id.
#
# The region column can be rgn_id, region_id, regions, rgns, and similar names.
# The year column can be year or ano.
# The score column is name_data_fld when that cell is filled.
# When name_data_fld is blank, the score is the one column left after
# the region column and the year column are identified.
# If more than one column is left, the original columns are kept
# and layer_id is added.
# Numeric values are rounded to 2 decimal places. Year is left as a whole year.
# A file with no year column gets scenario_year on every row.
standardize_layer <- function(data, name_data_fld, layer_id, scenario_year) {
  names(data) <- str_trim(names(data))

  region_name <- first_column(data, c(
    "rgn_id", "region_id", "regions", "rgns", "region",
    "OHI_region_est", "OHI_region_no", "OHI_region"
  ))
  year_name <- first_column(data, c("year", "ano"))

  # No year column: use the scenario year being run, on every row.
  if (is.na(year_name)) {
    if (is.na(scenario_year)) {
      return(list(data = NULL, problem = "no year column"))
    }
    data <- data %>%
      mutate(year = as_year(scenario_year))
    year_name <- "year"
  }

  score_name <- score_column_name(data, name_data_fld, region_name, year_name)

  # More than one data column, and name_data_fld does not name one of them.
  # Keep every original column and add layer_id.
  if (is.na(score_name) && is.na(name_data_fld_or_blank(name_data_fld)) && ncol(data) > 3) {
    kept <- data %>%
      mutate(layer_id = layer_id) %>%
      round_numbers()
    return(list(data = kept, problem = NULL))
  }

  if (is.na(region_name)) {
    return(list(data = NULL, problem = "no region column"))
  }

  if (is.na(score_name)) {
    problem <- if (!is.na(name_data_fld) && name_data_fld != "") {
      paste0("column ", name_data_fld, " was not found")
    } else {
      "score column was not found"
    }
    return(list(data = NULL, problem = problem))
  }

  standardized <- tibble(
    rgn_id = standard_rgn_id(data[[region_name]]),
    year = as_year(data[[year_name]]),
    score = data[[score_name]]
  )

  # A row marked exclude is a product that is not in that region.
  # The score is set to NA. The flag itself is not saved.
  include_name <- first_column(data, "region_exclude_include")
  if (!is.na(include_name)) {
    excluded <- !is.na(data[[include_name]]) &
      tolower(str_trim(as.character(data[[include_name]]))) == "exclude"
    standardized$score[excluded] <- NA
  }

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

# Round every numeric column to 2 decimal places.
# Year stays a whole number.
round_numbers <- function(data) {
  data %>%
    mutate(across(
      where(is.numeric) & !matches("^year$"),
      \(x) round(x, 2)
    ))
}

# A filled name_data_fld is returned only when it is not blank.
# NA means the cell was blank.
name_data_fld_or_blank <- function(name_data_fld) {
  if (is.na(name_data_fld) || name_data_fld == "") {
    return(NA_character_)
  }
  name_data_fld
}

# name_data_fld names the score column.
# A blank name_data_fld means the one column that is not the region or the year.
score_column_name <- function(data, name_data_fld, region_name, year_name) {
  if (!is.na(name_data_fld) && name_data_fld != "") {
    return(first_column(data, name_data_fld))
  }
  if (is.na(region_name) || is.na(year_name)) {
    return(NA_character_)
  }

  leftover <- setdiff(names(data), c(region_name, year_name))
  if (length(leftover) == 1) {
    return(leftover)
  }
  NA_character_
}

# First candidate that matches a column name, ignoring capitals.
first_column <- function(data, candidates) {
  lower_names <- tolower(names(data))
  for (candidate in candidates) {
    hit <- which(lower_names == tolower(candidate))
    if (length(hit) > 0) {
      return(names(data)[hit[[1]]])
    }
  }
  NA_character_
}

# region_1 is the form in the region key.
# Region_1, REGION_1, and "region 1" all become region_1.
standard_rgn_id <- function(x) {
  x %>%
    as.character() %>%
    str_trim() %>%
    str_to_lower() %>%
    str_replace_all("\\s+", "_")
}

as_year <- function(x) {
  year <- suppressWarnings(as.numeric(x))
  if (length(year) > 0 && all(is.na(year) | year == floor(year))) {
    year <- as.integer(year)
  }
  year
}

region_year_problem <- function(rgn_id, year) {
  if (any(duplicated(paste(rgn_id, year)))) {
    return("duplicate region and year")
  }
  NA_character_
}

goc_regions <- function() {
  paste0("region_", 1:9)
}

# One row for every Gulf region in every year from the first year to the last.
# A region-year that was not in the source file gets NA.
complete_region_years <- function(data) {
  regions <- sort(union(goc_regions(), unique(data$rgn_id)))
  observed_years <- sort(unique(data$year))

  if (all(observed_years == floor(observed_years))) {
    years <- seq(min(observed_years), max(observed_years))
  } else {
    years <- observed_years
  }

  expand_grid(rgn_id = regions, year = years) %>%
    left_join(data, by = c("rgn_id", "year")) %>%
    arrange(rgn_id, year)
}

problem_table <- function() {
  tibble(
    layer_id = character(),
    layer_name = character(),
    file_path = character(),
    file_name = character(),
    path = character(),
    problem = character()
  )
}

add_problem <- function(problems, row, problem) {
  bind_rows(
    problems,
    tibble(
      layer_id = row$layer_id,
      layer_name = row$layer_name,
      file_path = row$file_path,
      file_name = row$file_name,
      path = row$path,
      problem = problem
    )
  )
}

# Add one calculated weight file to layers.csv.
# An existing row with the same layer id is replaced.
# sync_layers() rewrites layers.csv from the layer list, so this row
# has to be added again after that.
register_weight_layer <- function(
  weight_id,
  layer_name,
  description,
  units = "0 or 1",
  score_range = "0 to 1",
  layers_registry = here::here("layers.csv")
) {
  if (!file.exists(layers_registry)) {
    stop("layers.csv was not found at ", layers_registry, call. = FALSE)
  }

  layers <- read_csv(layers_registry, show_col_types = FALSE)
  names(layers) <- str_trim(names(layers))
  layers <- layers %>%
    filter(is.na(layer_id) | layer_id != weight_id)

  row <- tibble(
    layer_id = weight_id,
    layer_name = layer_name,
    layer_type = "weights",
    file_path = NA_character_,
    file_name = paste0(weight_id, ".csv"),
    ingest_t.f = FALSE,
    name_data_fld = "weight",
    units = units,
    description = description,
    status = "calculated",
    `other notes` = "Created from layers already in the layers folder."
  )

  if ("score_range" %in% names(layers)) {
    row$score_range <- score_range
  }

  layers <- bind_rows(layers, row)
  write_csv(layers, layers_registry)
  message("Added ", weight_id, " to ", layers_registry)
}

csv_export_url <- function(layers_url) {
  if (grepl("/export", layers_url)) {
    return(layers_url)
  }

  sheet_id <- sub(".*\\/d\\/([^/]+).*", "\\1", layers_url)
  gid <- if (grepl("gid=", layers_url)) sub(".*gid=([0-9]+).*", "\\1", layers_url) else "0"
  paste0(
    "https://docs.google.com/spreadsheets/d/", sheet_id,
    "/export?format=csv&gid=", gid
  )
}
