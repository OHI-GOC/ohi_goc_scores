# Read resilience_files.csv and look at each file in resilience_layers/.
# Add two columns, then save resilience_files.csv again:
#   years: every year in the file, separated by commas
#   score_range: the lowest score and the highest score
#
# Resilience layers are expected on 0 to 1.
# A score below 0 or above 1 is listed in the returned table.
# A missing layer file gets blank years and score_range.

describe_resilience <- function(
    catalog_file = here::here("resilience_files.csv"),
    layers_dir = here::here("resilience_layers")
) {
  if (!file.exists(catalog_file)) {
    stop("Resilience catalog was not found at ", catalog_file, call. = FALSE)
  }
  
  catalog <- read_csv(catalog_file, show_col_types = FALSE)
  names(catalog) <- str_trim(names(catalog))
  catalog <- read_resilience_catalog(catalog)
  
  # Running again should not stack a second copy of these columns.
  catalog <- catalog %>%
    select(-any_of(c("years", "score_range")))
  
  years <- rep(NA_character_, nrow(catalog))
  score_range <- rep(NA_character_, nrow(catalog))
  reports <- list()
  
  for (i in seq_len(nrow(catalog))) {
    layer_id <- catalog$layer_id[i]
    short_name <- catalog$short_name[i]
    category <- catalog$category[i]
    path <- file.path(layers_dir, paste0(layer_id, ".csv"))
    
    if (is.na(layer_id) || layer_id == "" || !file.exists(path)) {
      reports[[length(reports) + 1]] <- tibble(
        layer_id = as.character(layer_id),
        short_name = as.character(short_name),
        category = as.character(category),
        note = "layer file was not found"
      )
      next
    }
    
    data <- read_csv(path, show_col_types = FALSE)
    scores <- score_values(data)
    
    years[i] <- years_reported(data)
    score_range[i] <- score_range_text(scores)
    
    if (length(scores) == 0) {
      reports[[length(reports) + 1]] <- tibble(
        layer_id = layer_id,
        short_name = short_name,
        category = category,
        note = "no scores in the layer file"
      )
      next
    }
    
    if (any(scores < 0 | scores > 1)) {
      reports[[length(reports) + 1]] <- tibble(
        layer_id = layer_id,
        short_name = short_name,
        category = category,
        note = paste0("scores are outside 0 to 1: ", score_range[i])
      )
    } else {
      reports[[length(reports) + 1]] <- tibble(
        layer_id = layer_id,
        short_name = short_name,
        category = category,
        note = paste0("score range: ", score_range[i])
      )
    }
  }
  
  catalog$years <- years
  catalog$score_range <- score_range
  write_csv(catalog, catalog_file)
  message("Added years and score_range to ", catalog_file)
  
  report <- bind_rows(reports)
  if (nrow(report) == 0) {
    return(tibble(
      layer_id = character(),
      short_name = character(),
      category = character(),
      note = character()
    ))
  }
  
  report
}
