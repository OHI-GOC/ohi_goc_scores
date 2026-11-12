# Read the layer list and save it as layers.csv.
# Then download each ingest = TRUE file from GitHub and save a standardized copy.
#
# Saved file: layers/{layer_id}.csv
# Columns: rgn_id, year, score, layer_id
#   layer_id is the layer_id from the layer list, repeated on every row.
#
# Region ids are rewritten as region_1, region_2, and so on.
# Every region from region_1 through region_9 is included for every year
# from the first year through the last. A missing score is NA.
#
# A row marked exclude in region_exclude_include is saved with no score.
# A file with more than one data column, and no name_data_fld, keeps its original columns.
# A file with no year column gets scenario_year on every row.
# Existing csv files in layers/ are deleted before the new copies are saved.
# The function returns the rows that were not saved.

sync_layers <- function(
  layers_url, #layers_url = layers_url
  scenario_year = NULL,
  github_repo = "https://raw.githubusercontent.com/OHI-GOC/ohi_goc_prep/gh-pages"
) {

  # The report sets scenario_year. Use that when the argument was left off.
  # A file with no year column is filled with this year.
  if (is.null(scenario_year)) {
    scenario_year <- get0("scenario_year", envir = parent.frame(), inherits = TRUE)
  }
  if (is.null(scenario_year) || length(scenario_year) == 0 || any(is.na(scenario_year))) {
    scenario_year <- NA_integer_
  }

  # Start clean. Delete every csv already in the layers folder.
  layers_dir <- here("layers")
  dir.create(layers_dir, showWarnings = FALSE)
  old_files <- list.files(layers_dir, pattern = "\\.csv$", full.names = TRUE)
  if (length(old_files) > 0) {
    unlink(old_files)
  }

  layers_url <- csv_export_url(layers_url)
  layers <- read_csv(layers_url, show_col_types = FALSE)
  names(layers) <- str_trim(names(layers))

  write_csv(layers, here("layers.csv"))
  message("Saved ", nrow(layers), " rows to ", here("layers.csv"))

  # Build the download link: github repo + folder + file name.
  # Skip rows with ingest set to FALSE.
  link_check <- layers %>%
    mutate(
      ingest = !str_to_lower(as.character(ingest_t.f)) %in% c("false", "f", "no", "0"),
      path = file.path(github_repo, file_path, file_name),
      problem = case_when(
        !ingest ~ "skipped",
        is.na(layer_id) | layer_id == "" ~ "layer id is blank",
        is.na(file_path) | file_path == "" | is.na(file_name) | file_name == "" ~ "file_path or file_name is blank",
        TRUE ~ "ok"
      )
    )

  duplicate_ids <- link_check %>%
    filter(problem == "ok", duplicated(layer_id)) %>%
    pull(layer_id)
  link_check$problem[link_check$problem == "ok" & link_check$layer_id %in% duplicate_ids] <- "duplicate layer id"

  copied <- character()
  problems <- problem_table()
  to_copy <- link_check %>% filter(problem == "ok")

  for (i in seq_len(nrow(to_copy))) { #i=1
    destination <- file.path(layers_dir, paste0(to_copy$layer_id[i], ".csv"))

    # 1. Download the csv.
    downloaded <- read_github_csv(to_copy$path[i])
    if (!is.null(downloaded$problem)) {
      problems <- add_problem(problems, to_copy[i, ], downloaded$problem)
      next
    }

    # 2. Rename columns to rgn_id, year, and score.
    #    A file with no year uses scenario_year.
    # 3. Add layer_id from the layer list.
    standardized <- standardize_layer(
      downloaded$data,
      to_copy$name_data_fld[i],
      to_copy$layer_id[i],
      scenario_year
    )
    if (!is.null(standardized$problem)) {
      problems <- add_problem(problems, to_copy[i, ], standardized$problem)
      next
    }

    # 4. Save layers/{layer_id}.csv.
    write_csv(standardized$data, destination)
    copied <- c(copied, paste0(to_copy$layer_id[i], ".csv"))
  }

  extras <- setdiff(list.files(layers_dir, pattern = "\\.csv$"), copied)
  if (length(extras) > 0) {
    unlink(file.path(layers_dir, extras))
  }

  not_copied <- link_check %>%
    filter(!problem %in% c("ok", "skipped")) %>%
    select(layer_id, layer_name, file_path, file_name, path, problem) %>%
    bind_rows(problems)

  if (nrow(not_copied) == 0) {
    message("Saved ", length(copied), " file(s) to ", layers_dir)
  } else {
    message(nrow(not_copied), " file(s) were not saved. ", length(copied), " file(s) were saved to ", layers_dir)
  }

  not_copied
}

