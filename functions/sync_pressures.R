# Read the pressure catalog and save each pressure file into layers/.
# Then append one row per saved file to layers.csv.
#
# This runs after sync_layers(). It does not delete files, and it does not
# replace the status rows already in layers.csv.
#
# A catalog row with no filename or filepath is ignored.
# A weight row with a file is saved too. Its columns are kept.
# Region ids in a weight file are rewritten as region_1, region_2, and so on.
#
# Saved pressure file: layers/{short_name}.csv
# Columns: rgn_id, year, score, layer_id
#   The value column is renamed to score. It may be named pressure, status, or anything else.
#   Region ids are rewritten as region_1, region_2, and so on.
#   Years that are missing from the source file are not added.
# Saved weight file: layers/{short_name}.csv
#   The source columns are kept. The file is not reshaped into a pressure score.
#
# The function returns the rows that were not saved.
# Running it again drops the pressure ids it manages from layers.csv before
# appending, so the pressure rows are not stacked twice. A pressure row whose
# id is no longer in the catalog is removed. A catalog weight row is removed
# on the same rule. Calculated weights and weight rows from the status list
# stay.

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

  # A row with no file is not an error. Weight rows with a file are copied.
  to_copy <- catalog %>%
    filter(!path_missing)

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
    local_path <- if (isTRUE(ready$is_weight[i])) {
      local_weight_path(ready$file_path[i], ready$file_name[i])
    } else {
      NA_character_
    }
    if (!is.na(local_path)) {
      downloaded <- list(data = read_csv(local_path, show_col_types = FALSE), problem = NULL)
      message("Read ", ready$layer_id[i], " from ", local_path)
    } else {
      downloaded <- read_github_csv(ready$path[i])
    }
    if (!is.null(downloaded$problem)) {
      problems <- add_problem(problems, ready[i, ], downloaded$problem)
      next
    }

    standardized <- if (isTRUE(ready$is_weight[i])) {
      standardize_weight(downloaded$data)
    } else {
      standardize_pressure(downloaded$data, ready$layer_id[i])
    }
    if (!is.null(standardized$problem)) {
      problems <- add_problem(problems, ready[i, ], standardized$problem)
      next
    }

    destination <- file.path(layers_dir, paste0(ready$layer_id[i], ".csv"))
    write_csv(standardized$data, destination)
    ready$name_data_fld[i] <- standardized$score_name
    saved <- bind_rows(saved, ready[i, ])
  }

  # Drop ids this catalog still lists, then append the files just saved.
  # Also drop pressure rows, and catalog weight rows, whose ids were renamed
  # or removed. Calculated weights have status "calculated". Weight rows from
  # the status list have a units value, or a status that starts with "complete".
  catalog_ids <- named$layer_id
  pressure_ids <- named$layer_id[!named$is_weight %in% TRUE]
  layer_type <- str_to_lower(str_trim(as.character(layers$layer_type)))
  row_status <- str_to_lower(str_trim(as.character(layers$status)))
  row_status[is.na(row_status)] <- ""
  obsolete <- (layer_type == "pressure" & !layers$layer_id %in% pressure_ids) |
    (
      layer_type == "weights" &
        !layers$layer_id %in% catalog_ids &
        blank_cell(layers$units) &
        row_status != "calculated" &
        !str_starts(row_status, "complete")
    )
  obsolete[is.na(obsolete)] <- FALSE
  removed_ids <- layers$layer_id[obsolete]
  if (length(removed_ids) > 0) {
    message(
      "Removed ", length(removed_ids),
      " obsolete row(s) from layers.csv: ",
      paste(removed_ids, collapse = ", ")
    )
  }

  drop_ids <- named$layer_id
  layers <- layers %>%
    filter(!obsolete, !layer_id %in% drop_ids)

  if (nrow(saved) > 0) {
    layers <- bind_rows(layers, pressure_registry_rows(saved))
  }

  write_csv(layers, layers_path)

  n_weight <- sum(saved$is_weight, na.rm = TRUE)
  n_pressure <- nrow(saved) - n_weight
  skipped <- sum(catalog$path_missing, na.rm = TRUE)
  message(
    "Saved ", n_pressure, " pressure file(s) and ",
    n_weight, " weight file(s) to ", layers_dir, ". ",
    skipped, " catalog row(s) had no file."
  )
  if (nrow(problems) > 0) {
    message(nrow(problems), " pressure file(s) were not saved.")
  }

  problems
}

# A weight file that is not on GitHub is read from the catalog path when
# that path exists on this machine, or from the shared goal-prep folder.
local_weight_path <- function(file_path, file_name) {
  file_path <- str_remove(as.character(file_path), "/+$")
  candidates <- c(
    file.path(file_path, file_name),
    file.path(
      "/home/shares/ohi/OHI_GOC/goal_prep",
      str_remove(file_path, "^/+"),
      file_name
    )
  )
  found <- candidates[file.exists(candidates)]
  if (length(found) == 0) {
    return(NA_character_)
  }
  found[[1]]
}

# A weight file keeps its columns. Region ids are rewritten when a region
# column is present. The weight column name is recorded for layers.csv.
standardize_weight <- function(data) {
  names(data) <- str_trim(names(data))
  region_name <- first_column(data, c(
    "rgn_id", "region_id", "regions", "rgns", "region",
    "OHI_region_est", "OHI_region_no", "OHI_region"
  ))
  if (!is.na(region_name)) {
    data[[region_name]] <- standard_pressure_rgn_id(data[[region_name]])
  }

  weight_name <- first_column(data, c(
    "weight", "fis_weight", "mar_weight", "present", "prop_of_rgn"
  ))
  if (is.na(weight_name)) {
    numeric_cols <- names(data)[vapply(data, is.numeric, logical(1))]
    numeric_cols <- setdiff(numeric_cols, c("year", "ano"))
    if (length(numeric_cols) == 1) {
      weight_name <- numeric_cols
    }
  }

  list(data = data, problem = NULL, score_name = weight_name)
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
  is_weight <- if ("is_weight" %in% names(saved)) {
    saved$is_weight
  } else {
    rep(FALSE, nrow(saved))
  }
  description <- rep(NA_character_, nrow(saved))
  if ("description" %in% names(saved)) {
    description <- as.character(saved$description)
  }

  tibble(
    layer_id = saved$layer_id,
    layer_name = saved$layer_name,
    layer_type = if_else(is_weight, "weights", "pressure"),
    file_path = saved$file_path,
    file_name = saved$file_name,
    ingest_t.f = TRUE,
    name_data_fld = saved$name_data_fld,
    units = if_else(is_weight, NA_character_, "0-1"),
    description = if_else(is_weight, description, NA_character_),
    status = saved$status,
    `other notes` = NA_character_
  )
}
