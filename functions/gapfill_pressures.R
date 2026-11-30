# Fill missing pressure years from the nearest available score.
#
# A year that has a score keeps it.
# A missing year uses the next later year that has a score.
# Years before the first score use that first score.
# Years after the last score use that last score.
# One year of data is used for every requested year.
#
# Filling is done separately for each region. A blank score is not a
# score, so a region with no score in any year stays blank.
# The saved pressure files are left as they were downloaded.
# This fill is for the years used in scoring.
#
# Returned columns: rgn_id, year, score, data_year, layer_id
# data_year is the year the score was taken from.

gapfill_pressure_years <- function(
  data,
  years,
  regions = goc_regions(),
  layer_id = NULL
) {
  if (is.null(layer_id) && "layer_id" %in% names(data)) {
    layer_id <- data$layer_id[1]
  }

  observed <- data %>%
    mutate(
      rgn_id = standard_pressure_rgn_id(rgn_id),
      year = as_year(year),
      score = suppressWarnings(as.numeric(score))
    ) %>%
    filter(!is.na(rgn_id), rgn_id != "", !is.na(year), !is.na(score)) %>%
    arrange(rgn_id, year)

  expand_grid(rgn_id = regions, year = as.integer(years)) %>%
    group_by(rgn_id) %>%
    group_modify(function(targets, key) {
      region_scores <- observed %>%
        filter(rgn_id == key$rgn_id)
      filled <- pressure_fill_for_year(region_scores$year, region_scores$score, targets$year)
      targets %>%
        mutate(score = filled$score, data_year = filled$data_year)
    }) %>%
    ungroup() %>%
    mutate(layer_id = layer_id) %>%
    arrange(rgn_id, year)
}

# One region's scores for the requested years.
# Later score fills a gap. The last score fills years after it.
# The score and the year it came from are returned together.
pressure_fill_for_year <- function(observed_years, observed_scores, target_years) {
  n_years <- length(target_years)
  if (length(observed_years) == 0) {
    return(list(
      score = rep(NA_real_, n_years),
      data_year = rep(NA_integer_, n_years)
    ))
  }

  order_years <- order(observed_years)
  observed_years <- observed_years[order_years]
  observed_scores <- observed_scores[order_years]

  score <- rep(NA_real_, n_years)
  data_year <- rep(NA_integer_, n_years)
  for (i in seq_len(n_years)) {
    later <- which(observed_years >= target_years[i])
    pick <- if (length(later) > 0) later[1] else length(observed_years)
    score[i] <- observed_scores[pick]
    data_year[i] <- observed_years[pick]
  }

  list(score = score, data_year = data_year)
}

pressure_score_for_year <- function(observed_years, observed_scores, target_years) {
  pressure_fill_for_year(observed_years, observed_scores, target_years)$score
}
