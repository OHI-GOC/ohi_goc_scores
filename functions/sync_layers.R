# Read the layer list, save layers.csv, and copy each usable file to layers/{layer}.csv.
# layers_url is the Google sheet link. Returns the rows whose files were not copied.

sync_layers <- function(layers_url) {
  layers_url <- csv_export_url(layers_url)
  layers <- read_csv(layers_url, show_col_types = FALSE)

  expected_columns <- c(
    "name", "layer", "layer_type", "file_path", "file",
    "ingest_t.f", "name_data_fld", "units", "description"
  )
  missing_columns <- setdiff(expected_columns, names(layers))
  if (length(missing_columns) > 0) {
    stop(
      "The Google sheet is missing these columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  write_csv(layers, here("layers.csv"))
  message("Saved ", nrow(layers), " rows to ", here("layers.csv"))

  empty_report <- tibble(
    layer = character(),
    name = character(),
    file_path = character(),
    file = character(),
    path = character(),
    problem = character()
  )

  if (nrow(layers) == 0) {
    message("The Google sheet has no layers yet.")
    return(empty_report)
  }

  link_check <- layers %>%
    mutate(
      ingest = !str_to_lower(as.character(ingest_t.f)) %in% c("false", "f", "no", "0"),
      path = path.expand(file.path(file_path, file)),
      problem = case_when(
        !ingest ~ "skipped",
        is.na(layer) | layer == "" ~ "layer id is blank",
        is.na(file_path) | file_path == "" | is.na(file) | file == "" ~ "file_path or file is blank",
        !file.exists(path) ~ "file not found",
        TRUE ~ "ok"
      )
    )

  duplicate_ids <- link_check %>%
    filter(problem == "ok", duplicated(layer)) %>%
    pull(layer)
  link_check$problem[link_check$problem == "ok" & link_check$layer %in% duplicate_ids] <- "duplicate layer id"

  layers_dir <- here("layers")
  dir.create(layers_dir, showWarnings = FALSE)

  copied <- character()
  copy_problems <- empty_report

  to_copy <- link_check %>% filter(problem == "ok")
  for (i in seq_len(nrow(to_copy))) {
    destination <- file.path(layers_dir, paste0(to_copy$layer[i], ".csv"))
    copied_ok <- tryCatch(
      {
        read_csv(to_copy$path[i], show_col_types = FALSE) %>%
          write_csv(destination)
        TRUE
      },
      error = function(e) FALSE
    )

    if (copied_ok) {
      copied <- c(copied, paste0(to_copy$layer[i], ".csv"))
    } else {
      copy_problems <- bind_rows(
        copy_problems,
        tibble(
          layer = to_copy$layer[i],
          name = to_copy$name[i],
          file_path = to_copy$file_path[i],
          file = to_copy$file[i],
          path = to_copy$path[i],
          problem = "file could not be read"
        )
      )
    }
  }

  extras <- setdiff(list.files(layers_dir, pattern = "\\.csv$"), copied)
  if (length(extras) > 0) {
    unlink(file.path(layers_dir, extras))
  }

  if (length(copied) > 0) {
    message("Copied ", length(copied), " file(s) to ", layers_dir)
  }

  missing_links <- link_check %>%
    filter(!problem %in% c("ok", "skipped")) %>%
    select(layer, name, file_path, file, path, problem) %>%
    bind_rows(copy_problems)

  if (nrow(missing_links) == 0) {
    message("All ", length(copied), " file links are correct.")
  } else {
    message(nrow(missing_links), " file link(s) need to be fixed:")
  }

  missing_links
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
