# Read layers.csv and look at each file in the layers folder.
# Add two columns, then save layers.csv again:
#   years: every year in the file, separated by commas
#   score_range: the lowest score and the highest score
#
# Status layers are listed when a score is outside 0 to 100, or when no score is above 1.
# Trend layers are listed only when every score stays inside -1 to 1.
# A trend value above 1 or below -1 is not reported.
# Weights are not checked that way. The table only gives their score range.
#
# A layer with no saved file gets blank years and score_range.

describe_layers <- function(
  layers_registry = here::here("layers.csv"),
  layers_dir = here::here("layers")
) {
  layers <- read_csv(layers_registry, show_col_types = FALSE)
  names(layers) <- str_trim(names(layers))

  # Run the function again without stacking a second copy of these columns.
  layers <- layers %>%
    select(-any_of(c("years", "score_range")))

  years <- rep(NA_character_, nrow(layers))
  score_range <- rep(NA_character_, nrow(layers))
  reports <- list()

  for (i in seq_len(nrow(layers))) {
    layer_id <- layers$layer_id[i]
    layer_name <- layers$layer_name[i]
    layer_type <- str_to_lower(str_trim(as.character(layers$layer_type[i])))
    path <- file.path(layers_dir, paste0(layer_id, ".csv"))

    # This row was not copied. Leave the new columns blank.
    if (is.na(layer_id) || layer_id == "" || !file.exists(path)) {
      next
    }

    data <- read_csv(path, show_col_types = FALSE)
    scores <- score_values(data)

    years[i] <- years_reported(data)
    score_range[i] <- score_range_text(scores)

    # Status: outside 0 to 100, or nothing above 1.
    # Trend: only when every score stays inside -1 to 1.
    if (layer_type %in% c("status", "trend")) {
      reports[[length(reports) + 1]] <- status_trend_report(
        layer_id, layer_name, layer_type, scores, score_range[i]
      )
    }

    # Weights: report the range only.
    if (layer_type == "weights") {
      reports[[length(reports) + 1]] <- report_row(
        layer_id, layer_name, layer_type,
        paste0("score range: ", score_range[i])
      )
    }
  }

  layers$years <- years
  layers$score_range <- score_range
  write_csv(layers, layers_registry)
  message("Added years and score_range to ", layers_registry)

  report <- bind_rows(reports)
  if (nrow(report) == 0) {
    return(empty_report())
  }

  report
}

# The score column, as numbers. A missing column or a blank file gives no scores.
score_values <- function(data) {
  if (!"score" %in% names(data)) {
    return(numeric())
  }
  scores <- suppressWarnings(as.numeric(data$score))
  scores[!is.na(scores)]
}

# "2001, 2002, 2003". Years with no score are still listed.
years_reported <- function(data) {
  if (!"year" %in% names(data)) {
    return(NA_character_)
  }

  years <- sort(unique(data$year[!is.na(data$year)]))
  if (length(years) == 0) {
    return(NA_character_)
  }

  paste(years, collapse = ", ")
}

# "31 to 100". No scores gives NA.
score_range_text <- function(scores) {
  if (length(scores) == 0) {
    return(NA_character_)
  }
  paste(min(scores), "to", max(scores))
}

# Status can have two rows. Trend has one row, and only when it never leaves -1 to 1.
status_trend_report <- function(layer_id, layer_name, layer_type, scores, range_text) {
  if (length(scores) == 0) {
    return(empty_report())
  }

  # A trend that reaches above 1 or below -1 is fine. Do not report it.
  if (layer_type == "trend") {
    if (all(scores >= -1 & scores <= 1)) {
      return(report_row(
        layer_id, layer_name, layer_type,
        paste0("scores are limited to -1 to 1: ", range_text)
      ))
    }
    return(empty_report())
  }

  rows <- list()

  if (any(scores < 0 | scores > 100)) {
    rows[[length(rows) + 1]] <- report_row(
      layer_id, layer_name, layer_type,
      paste0("scores are outside 0 to 100: ", range_text)
    )
  }

  if (all(scores <= 1)) {
    rows[[length(rows) + 1]] <- report_row(
      layer_id, layer_name, layer_type,
      paste0("scores do not exceed 1: ", range_text)
    )
  }

  bind_rows(rows)
}

report_row <- function(layer_id, layer_name, layer_type, note) {
  tibble(
    layer_id = as.character(layer_id),
    layer_name = as.character(layer_name),
    layer_type = layer_type,
    note = note
  )
}

empty_report <- function() {
  tibble(
    layer_id = character(),
    layer_name = character(),
    layer_type = character(),
    note = character()
  )
}
