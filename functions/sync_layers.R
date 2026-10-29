# Read the layer list, save layers.csv, and copy each usable file to layers/{layer}.csv.
#
# The copy is rewritten so every score file has the same columns:
#   rgn_id, year, score
# Region ids are lowercase, matching the region key: Region_1 and region_1
# both become region_1.
#
# A weights file is the exception. It keeps w_fisheries and w_mariculture
# instead of a single score column.
#
# Every Gulf region, region_1 through region_9, is written once for every
# year from the first year to the last. A missing score is saved as NA.
#
# layers.csv gains two columns, filled in here and not typed on the sheet:
#   data_range  lowest and highest score, such as 69.4-99
#   year_range  first and last year, such as 2017-2024
#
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

  # These two columns are computed from the file. Drop them if the sheet has them.
  layers <- layers %>% select(-any_of(c("data_range", "year_range")))
  layers$data_range <- ""
  layers$year_range <- ""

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

    # Read the source file, then give it the standard columns and region ids.
    source_data <- tryCatch(
      read_csv(to_copy$path[i], show_col_types = FALSE),
      error = function(e) NULL
    )

    if (is.null(source_data)) {
      standardized <- list(data = NULL, problem = "file could not be read")
    } else {
      standardized <- standardize_layer(source_data, to_copy$name_data_fld[i])
    }

    if (!is.null(standardized$problem)) {
      copy_problems <- bind_rows(
        copy_problems,
        tibble(
          layer = to_copy$layer[i],
          name = to_copy$name[i],
          file_path = to_copy$file_path[i],
          file = to_copy$file[i],
          path = to_copy$path[i],
          problem = standardized$problem
        )
      )
      next
    }

    write_csv(standardized$data, destination)
    copied <- c(copied, paste0(to_copy$layer[i], ".csv"))
    layers$data_range[layers$layer == to_copy$layer[i]] <- score_range_text(standardized$data)
    layers$year_range[layers$layer == to_copy$layer[i]] <- year_range_text(standardized$data)
  }

  # Rewrite layers.csv now that each copied row has its score range and year range.
  write_csv(layers, here("layers.csv"))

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

# Rewrite one source file into the standard layer.
#
# A score file becomes rgn_id, year, score.
# name_data_fld is the source column that is renamed to score.
# A file with both w_fisheries and w_mariculture keeps those two columns.
standardize_layer <- function(data, name_data_fld) {
  region_name <- first_name(data, c(
    "rgn_id", "OHI_region_est", "OHI_region_no", "OHI_region", "region", "region_id"
  ))
  year_name <- first_name(data, c("year", "ano"))

  if (is.na(region_name)) {
    return(list(data = NULL, problem = "no region column"))
  }
  if (is.na(year_name)) {
    return(list(data = NULL, problem = "no year column"))
  }

  rgn_id <- standard_rgn_id(data[[region_name]])
  year <- suppressWarnings(as.numeric(data[[year_name]]))
  if (length(year) > 0 && all(is.na(year) | year == floor(year))) {
    year <- as.integer(year)
  }

  gap <- region_year_problem(rgn_id, year)
  if (!is.na(gap)) {
    return(list(data = NULL, problem = gap))
  }

  # Weights stay as weights. Everything else collapses to one score column.
  # Either way, every region is then filled in for every year.
  if (all(c("w_fisheries", "w_mariculture") %in% names(data))) {
    standardized <- tibble(
      rgn_id = rgn_id,
      year = year,
      w_fisheries = data[["w_fisheries"]],
      w_mariculture = data[["w_mariculture"]]
    )
    return(list(data = complete_region_years(standardized), problem = NULL))
  }

  value_name <- name_data_fld
  if (is.na(value_name) || value_name == "") {
    if ("score" %in% names(data)) {
      value_name <- "score"
    } else {
      return(list(data = NULL, problem = "name_data_fld is blank"))
    }
  }
  if (!value_name %in% names(data)) {
    return(list(
      data = NULL,
      problem = paste0("column ", value_name, " was not found")
    ))
  }

  standardized <- tibble(
    rgn_id = rgn_id,
    year = year,
    score = data[[value_name]]
  )
  list(data = complete_region_years(standardized), problem = NULL)
}

# A blank region, a blank year, or the same region twice in one year
# cannot be placed on the region-year grid.
region_year_problem <- function(rgn_id, year) {
  if (any(is.na(rgn_id) | rgn_id == "") || any(is.na(year))) {
    return("a region id or year is blank")
  }
  if (any(duplicated(paste(rgn_id, year)))) {
    return("duplicate region and year")
  }
  NA_character_
}

# The nine Gulf regions. A copied layer always includes all of them.
goc_regions <- function() {
  paste0("region_", 1:9)
}

# One row for every Gulf region in every year from the first year to the last.
# A region that was missing from the source file is still included, with NA.
# A region id that is not one of the nine is kept as well, so it is not dropped.
complete_region_years <- function(data) {
  regions <- sort(union(goc_regions(), unique(data$rgn_id)))
  observed_years <- sort(unique(data$year))

  # Whole years get the missing years in the middle too.
  # 2018 and 2020 become 2018, 2019, and 2020.
  if (all(observed_years == floor(observed_years))) {
    years <- seq(min(observed_years), max(observed_years))
  } else {
    years <- observed_years
  }

  expand_grid(rgn_id = regions, year = years) %>%
    left_join(data, by = c("rgn_id", "year")) %>%
    arrange(rgn_id, year)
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

# Lowest and highest value in the score column, ignoring the NA rows
# added for missing region-years. A weights file has no score column.
score_range_text <- function(data) {
  if (!"score" %in% names(data)) {
    return("")
  }
  scores <- data$score[!is.na(data$score)]
  if (length(scores) == 0) {
    return("")
  }
  low <- min(scores)
  high <- max(scores)
  if (low == high) {
    return(format_number(low))
  }
  paste(format_number(low), format_number(high), sep = "-")
}

# First and last year in the copied file.
year_range_text <- function(data) {
  years <- data$year[!is.na(data$year)]
  if (length(years) == 0) {
    return("")
  }
  if (min(years) == max(years)) {
    return(as.character(min(years)))
  }
  paste0(min(years), "-", max(years))
}

format_number <- function(x) {
  format(x, digits = 4, scientific = FALSE, trim = TRUE)
}

first_name <- function(data, candidates) {
  found <- intersect(candidates, names(data))
  if (length(found) == 0) {
    return(NA_character_)
  }
  found[[1]]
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
