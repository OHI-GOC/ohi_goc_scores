# Read each pressure file saved in layers/ and check the scores.
# A pressure score is expected to fall between 0 and 1.
#
# years and score_range are written back to the pressure rows in layers.csv.
# Status, trend, and weight rows are left unchanged.
#
# The returned table lists files that are missing, have no score column,
# have no numeric scores, or have a score below 0 or above 1.

describe_pressures <- function(
  layers_registry = here::here("layers.csv"),
  layers_dir = here::here("layers")
) {
  layers <- read_csv(layers_registry, show_col_types = FALSE)
  names(layers) <- str_trim(names(layers))

  if (!"years" %in% names(layers)) {
    layers$years <- NA_character_
  }
  if (!"score_range" %in% names(layers)) {
    layers$score_range <- NA_character_
  }

  reports <- list()
  pressure_rows <- which(str_to_lower(str_trim(as.character(layers$layer_type))) == "pressure")

  for (i in pressure_rows) {
    layer_id <- layers$layer_id[i]
    layer_name <- layers$layer_name[i]
    path <- file.path(layers_dir, paste0(layer_id, ".csv"))

    if (is.na(layer_id) || layer_id == "" || !file.exists(path)) {
      layers$years[i] <- NA_character_
      layers$score_range[i] <- NA_character_
      reports[[length(reports) + 1]] <- report_row(
        layer_id, layer_name, "pressure",
        "file not found"
      )
      next
    }

    data <- read_csv(path, show_col_types = FALSE)
    names(data) <- str_trim(names(data))

    if (!"score" %in% names(data)) {
      layers$years[i] <- years_reported(data)
      layers$score_range[i] <- NA_character_
      reports[[length(reports) + 1]] <- report_row(
        layer_id, layer_name, "pressure",
        "score column was not found"
      )
      next
    }

    scores <- suppressWarnings(as.numeric(data$score))
    scores <- scores[!is.na(scores)]
    range_text <- score_range_text(scores)

    layers$years[i] <- years_reported(data)
    layers$score_range[i] <- range_text

    if (length(scores) == 0) {
      reports[[length(reports) + 1]] <- report_row(
        layer_id, layer_name, "pressure",
        "no scores"
      )
      next
    }

    if (any(scores < 0 | scores > 1)) {
      reports[[length(reports) + 1]] <- report_row(
        layer_id, layer_name, "pressure",
        paste0("scores are outside 0 to 1: ", range_text)
      )
    }
  }

  write_csv(layers, layers_registry)
  message("Added years and score_range to the pressure rows in ", layers_registry)

  report <- bind_rows(reports)
  if (nrow(report) == 0) {
    return(empty_report())
  }

  report
}
