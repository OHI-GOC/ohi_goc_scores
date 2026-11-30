# Read the pressure catalog and save each pressure file into layers/.
# Then append one row per saved file to layers.csv.
#
# This runs after sync_layers(). It does not delete files, and it does not
# replace the status rows already in layers.csv.
#
# A catalog row with no filename or filepath is ignored.
# A weight row is ignored. Weights are not pressure scores.
#
# Saved file: layers/{short_name}.csv
# Columns: rgn_id, year, score, layer_id
#   The value column is renamed to score. It may be named pressure, status, or anything else.
#   Region ids are rewritten as region_1, region_2, and so on.
#   Years that are missing from the source file are not added.
#
# The function returns the rows that were not saved.
# Running it again drops those pressure ids from layers.csv before appending,
# so the pressure rows are not stacked twice.

sync_pressures <- function(
  pressures_url = NULL,
  github_repo = "https://raw.githubusercontent.com/OHI-GOC/ohi_goc_prep/gh-pages"
) {

  # The report sets pressures_url. Use that when the argument was left off.
  if (is.null(pressures_url)) {
    pressures_url <- get0("pressures_url", envir = parent.frame(), inherits = TRUE)
  }
  if (is.null(pressures_url) || length(pressures_url) == 0 || is.na(pressures_url)) {
    stop("pressures_url is missing. Pass the pressure catalog link.")
  }

  layers_path <- here("layers.csv")
  layers <- read_csv(layers_path, show_col_types = FALSE)
  names(layers) <- str_trim(names(layers))

  catalog <- read_csv(csv_export_url(pressures_url), show_col_types = FALSE)
  names(catalog) <- str_trim(names(catalog))
  catalog <- catalog %>%
    mutate(across(where(is.character), \(x) str_trim(x)))

  # The catalog uses short_name, name, filepath, and filename.
  # layers.csv uses layer_id, layer_name, file_path, and file_name.
  catalog <- catalog %>%
    mutate(
      layer_id = short_name,
      layer_name = name,
      file_path = filepath,
      file_name = filename,
      path = file.path(
        github_repo,
        str_remove(filepath, "/+$"),
        filename
      ),
      is_weight = !is.na(category) & str_to_lower(category) == "weight",
      path_missing = blank_cell(file_path) | blank_cell(file_name),
      id_missing = blank_cell(layer_id)
    )

  # Weights, and rows with no file, are not errors.
  to_copy <- catalog %>%
    filter(!is_weight, !path_missing)

  problems <- problem_table()

  missing_id <- to_copy %>% filter(id_missing)
  if (nrow(missing_id) > 0) {
    for (i in seq_len(nrow(missing_id))) {
      problems <- add_problem(problems, missing_id[i, ], "layer id is blank")
    }
  }

  named <- to_copy %>% filter(!id_missing)
  duplicate_ids <- named %>%
    filter(duplicated(layer_id) | duplicated(layer_id, fromLast = TRUE)) %>%
    distinct(layer_id) %>%
    pull(layer_id)

  if (length(duplicate_ids) > 0) {
    duplicated_rows <- named %>% filter(layer_id %in% duplicate_ids)
    for (i in seq_len(nrow(duplicated_rows))) {
      problems <- add_problem(problems, duplicated_rows[i, ], "duplicate layer id")
    }
  }

  ready <- named %>%
    filter(!layer_id %in% duplicate_ids) %>%
    mutate(name_data_fld = NA_character_)

  layers_dir <- here("layers")
  dir.create(layers_dir, showWarnings = FALSE)

  saved <- ready[0, ]

  for (i in seq_len(nrow(ready))) {
    downloaded <- read_github_csv(ready$path[i])
    if (!is.null(downloaded$problem)) {
      problems <- add_problem(problems, ready[i, ], downloaded$problem)
      next
    }

    standardized <- standardize_pressure(downloaded$data, ready$layer_id[i])
    if (!is.null(standardized$problem)) {
      problems <- add_problem(problems, ready[i, ], standardized$problem)
      next
    }

    destination <- file.path(layers_dir, paste0(ready$layer_id[i], ".csv"))
    write_csv(standardized$data, destination)
    ready$name_data_fld[i] <- standardized$score_name
    saved <- bind_rows(saved, ready[i, ])
  }

  # Drop pressure ids already in the registry, then append the files just saved.
  # Status rows are left as they are.
  drop_ids <- named$layer_id
  layers <- layers %>%
    filter(!layer_id %in% drop_ids)

  if (nrow(saved) > 0) {
    layers <- bind_rows(layers, pressure_registry_rows(saved))
  }

  write_csv(layers, layers_path)

  skipped <- sum(catalog$is_weight | catalog$path_missing, na.rm = TRUE)
  message(
    "Saved ", nrow(saved), " pressure file(s) to ", layers_dir, ". ",
    skipped, " catalog row(s) were skipped."
  )
  if (nrow(problems) > 0) {
    message(nrow(problems), " pressure file(s) were not saved.")
  }

  problems
}

# One pressure file becomes rgn_id, year, score, layer_id.
# Missing region-years are left missing.
standardize_pressure <- function(data, layer_id) {
  names(data) <- str_trim(names(data))

  region_name <- first_column(data, c(
    "rgn_id", "region_id", "regions", "rgns", "region",
    "OHI_region_est", "OHI_region_no", "OHI_region"
  ))
  year_name <- first_column(data, c("year", "ano"))

  if (is.na(region_name)) {
    return(list(data = NULL, problem = "no region column"))
  }
  if (is.na(year_name)) {
    return(list(data = NULL, problem = "no year column"))
  }

  # The value column can have any name. One leftover column is the score.
  # When several columns remain, pressure, status, or score is used.
  score_name <- pressure_score_column(data, region_name, year_name)
  if (is.na(score_name)) {
    return(list(data = NULL, problem = "score column was not found"))
  }

  score <- suppressWarnings(as.numeric(data[[score_name]]))
  if (all(is.na(score))) {
    return(list(data = NULL, problem = "pressure values are not numbers"))
  }

  standardized <- tibble(
    rgn_id = standard_pressure_rgn_id(data[[region_name]]),
    year = as_year(data[[year_name]]),
    score = round(score, 2)
  )

  keep <- !is.na(standardized$rgn_id) &
    standardized$rgn_id != "" &
    !is.na(standardized$year)
  standardized <- standardized %>% filter(keep)

  if (nrow(standardized) == 0) {
    return(list(data = NULL, problem = "no region and year rows"))
  }

  gap <- region_year_problem(standardized$rgn_id, standardized$year)
  if (!is.na(gap)) {
    return(list(data = NULL, problem = gap))
  }

  standardized <- standardized %>%
    mutate(layer_id = layer_id) %>%
    arrange(rgn_id, year)

  list(data = standardized, problem = NULL, score_name = score_name)
}

# The score is the column that is not the region and not the year.
# pressure, status, and score are used when more than one column is left.
pressure_score_column <- function(data, region_name, year_name) {
  leftover <- setdiff(names(data), c(region_name, year_name))
  if (length(leftover) == 1) {
    return(leftover)
  }

  preferred <- first_column(data, c("pressure", "status", "score"))
  if (!is.na(preferred) && preferred %in% leftover) {
    return(preferred)
  }

  NA_character_
}

# region_1 is the form used by the status layers.
# Region_1 and a bare 1 both become region_1.
standard_pressure_rgn_id <- function(x) {
  id <- standard_rgn_id(x)
  bare_digit <- !is.na(id) & str_detect(id, "^[1-9]$")
  id[bare_digit] <- paste0("region_", id[bare_digit])
  id
}

# TRUE when a catalog cell is empty or the text NA.
blank_cell <- function(x) {
  x <- as.character(x)
  is.na(x) | str_trim(x) == "" | str_to_lower(str_trim(x)) == "na"
}

# One layers.csv row for each pressure file that was saved.
pressure_registry_rows <- function(saved) {
  tibble(
    layer_id = saved$layer_id,
    layer_name = saved$layer_name,
    layer_type = "pressure",
    file_path = saved$file_path,
    file_name = saved$file_name,
    ingest_t.f = TRUE,
    name_data_fld = saved$name_data_fld,
    units = "0-1",
    description = NA_character_,
    status = saved$status,
    `other notes` = NA_character_
  )
}
