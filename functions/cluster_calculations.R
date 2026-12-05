# Cluster status, trend, and trend significance.
#
# Reads goal status scores from scores.csv. Each cluster is the equal mean of
# three goals. All three scores must be present. If any is NA, the cluster
# status is NA.
#
# Clusters:
#   SOC  Social & Cultural Benefits              LE, TR, SP
#   NAT  Natural resource Abundance and Sustainability  FP, NP, AO
#   ENV  Environmental Health and Function       CW, HS, BD
#
# region_1 through region_9: mean of that region's three goal status scores.
# region_0: mean of the three goals' existing region_0 status scores.
#
# Trend is the yearly percent change of the cluster status series, using
# calc_trend(). Significance uses the same line: p_val, trend_range, and
# significant ("y" when p_val is 0.05 or smaller).
#
# Writes:
#   cluster_outputs/cluster_scores.csv
#     columns: cluster, year, region, dimension, score
#   cluster_outputs/cluster_trend_significance.csv
#     columns: cluster, year, region, dimension, score, p_val, trend_range, significant
#
# scores.csv is not changed.

cluster_definitions <- function() {
  tibble(
    cluster = rep(c("SOC", "NAT", "ENV"), each = 3),
    cluster_name = rep(
      c(
        "Social & Cultural Benefits",
        "Natural resource Abundance and Sustainability",
        "Environmental Health and Function"
      ),
      each = 3
    ),
    goal = c(
      "LE", "TR", "SP",
      "FP", "NP", "AO",
      "CW", "HS", "BD"
    )
  )
}

# Mean of three goal scores. NA unless every score is present.
cluster_mean <- function(values) {
  if (length(values) != 3 || any(is.na(values))) {
    return(NA_real_)
  }
  mean(values)
}

cluster_calculations <- function(
    start_scenario_year,
    scenario_year,
    n_trend_years = 5,
    min_years = 3,
    scores_file = here::here("scores.csv"),
    output_dir = here::here("cluster_outputs")
) {
  if (!file.exists(scores_file)) {
    stop("Scores were not found at ", scores_file, call. = FALSE)
  }
  
  scores <- read_csv(scores_file, show_col_types = FALSE) %>%
    mutate(
      year = as.numeric(year),
      score = as.numeric(score)
    )
  
  clusters <- cluster_definitions()
  cluster_ids <- unique(clusters$cluster)
  regions <- paste0("region_", 1:9)
  all_regions <- c(regions, "region_0")
  scenario_years <- seq(start_scenario_year, scenario_year)
  
  goal_status <- scores %>%
    filter(
      dimension == "status",
      goal %in% clusters$goal,
      region %in% all_regions,
      year %in% scenario_years
    ) %>%
    select(goal, year, region, score)
  
  # Status: one cluster mean per region and year.
  status_rows <- list()
  for (this_cluster in cluster_ids) {
    these_goals <- clusters %>%
      filter(cluster == this_cluster) %>%
      pull(goal)
    
    for (this_region in all_regions) {
      for (this_year in scenario_years) {
        these_scores <- goal_status %>%
          filter(
            goal %in% these_goals,
            region == this_region,
            year == this_year
          ) %>%
          arrange(match(goal, these_goals)) %>%
          pull(score)
        
        # Missing goals count as NA. All three must be present.
        if (length(these_scores) < 3) {
          these_scores <- c(these_scores, rep(NA_real_, 3 - length(these_scores)))
        }
        
        status_rows[[length(status_rows) + 1]] <- tibble(
          cluster = this_cluster,
          year = this_year,
          region = this_region,
          dimension = "status",
          score = cluster_mean(these_scores)
        )
      }
    }
  }
  status <- bind_rows(status_rows)
  
  # Trend and significance from the cluster status series.
  trend_rows <- list()
  significance_rows <- list()
  for (this_cluster in cluster_ids) {
    for (this_region in all_regions) {
      this_status <- status %>%
        filter(cluster == this_cluster, region == this_region) %>%
        transmute(rgn_id = region, year = year, score = score)
      
      fitted <- calc_trend(
        this_status,
        n_trend_years = n_trend_years,
        min_years = min_years
      ) %>%
        mutate(
          cluster = this_cluster,
          region = rgn_id,
          dimension = "trend",
          score = round(score, 2),
          significant = case_when(
            is.na(p_val) ~ NA_character_,
            p_val <= 0.05 ~ "y",
            TRUE ~ "n"
          )
        )
      
      trend_rows[[length(trend_rows) + 1]] <- fitted %>%
        select(cluster, year, region, dimension, score)
      
      significance_rows[[length(significance_rows) + 1]] <- fitted %>%
        select(
          cluster, year, region, dimension, score,
          p_val, trend_range, significant
        )
    }
  }
  
  cluster_scores <- bind_rows(status, bind_rows(trend_rows)) %>%
    mutate(score = round(score, 2)) %>%
    arrange(match(cluster, cluster_ids), region, year, dimension)
  
  cluster_significance <- bind_rows(significance_rows) %>%
    arrange(match(cluster, cluster_ids), region, year)
  
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  scores_out <- file.path(output_dir, "cluster_scores.csv")
  significance_out <- file.path(output_dir, "cluster_trend_significance.csv")
  
  write_csv(cluster_scores, scores_out)
  write_csv(cluster_significance, significance_out)
  
  message(
    "Saved cluster scores to ", scores_out, " and trend significance to ",
    significance_out, ". ",
    sum(!is.na(cluster_significance$p_val)), " trend rows have a p-value."
  )
  
  invisible(
    list(
      scores = cluster_scores,
      significance = cluster_significance
    )
  )
}
