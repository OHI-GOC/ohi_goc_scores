# Compare the current scores.csv with the scores from a git commit.
#
# commit = "previous" uses the last commit.
# commit can also be a commit id.
#
# Two files are saved in the score_check folder:
#   {file_save_name}.html  an interactive plot of the change in each score
#   {file_save_name}.csv   every score from the two runs, with the change
#
# The plot shows change = current score - score at the commit.
# A new score is plotted at its current value. A removed score is plotted
# at the negative of the previous value. Each point is one region and year.
# The function returns a short summary of where the scores changed.

score_check <- function(
  file_save_name,
  commit = "previous",
  scores_file = here::here("scores.csv")
) {
  if (!str_detect(file_save_name, "^[A-Za-z0-9_-]+$")) {
    stop(
      "file_save_name can only use letters, numbers, underscores, and hyphens",
      call. = FALSE
    )
  }
  if (!file.exists(scores_file)) {
    stop("Scores were not found at ", scores_file, call. = FALSE)
  }

  commit_id <- score_check_commit(commit)
  old_scores <- scores_at_commit(commit_id)
  short_id <- substring(commit_id, 1, 7)

  # Current scores are "new". The commit scores are "old".
  current <- read_csv(scores_file, show_col_types = FALSE) %>%
    mutate(
      year = as.numeric(year),
      new_score = as.numeric(score)
    ) %>%
    select(goal, year, region, dimension, new_score)

  previous <- old_scores %>%
    mutate(
      year = as.numeric(year),
      old_score = as.numeric(score)
    ) %>%
    select(goal, year, region, dimension, old_score)

  compare <- full_join(
    current, previous,
    by = c("goal", "year", "region", "dimension")
  ) %>%
    mutate(change = new_score - old_score) %>%
    arrange(goal, year, region, dimension)

  score_check_dir <- here::here("score_check")
  if (!dir.exists(score_check_dir)) {
    dir.create(score_check_dir)
  }

  csv_path <- file.path(score_check_dir, paste0(file_save_name, ".csv"))
  html_path <- file.path(score_check_dir, paste0(file_save_name, ".html"))

  write_csv(compare, csv_path)
  score_check_plot(compare, short_id, html_path)

  message("Saved the comparison csv to ", csv_path)
  message("Saved the interactive plot to ", html_path)

  score_check_summary(compare)
}

# The last commit, or the commit id that was typed in.
score_check_commit <- function(commit) {
  if (commit == "previous") {
    commit_arg <- "HEAD"
  } else if (str_detect(commit, "^[0-9a-fA-F]{7,40}$")) {
    commit_arg <- commit
  } else {
    stop("commit must be \"previous\" or a commit id", call. = FALSE)
  }

  commit_id <- system2(
    "git",
    c("-C", here::here(), "rev-parse", commit_arg),
    stdout = TRUE,
    stderr = TRUE
  )
  if (!is.null(attr(commit_id, "status"))) {
    stop("Could not find commit ", commit, call. = FALSE)
  }

  commit_id
}

# scores.csv as it was stored in that commit.
scores_at_commit <- function(commit_id) {
  old_lines <- system2(
    "git",
    c("-C", here::here(), "show", paste0(commit_id, ":scores.csv")),
    stdout = TRUE,
    stderr = TRUE
  )
  if (!is.null(attr(old_lines, "status"))) {
    stop("scores.csv was not found in commit ", substring(commit_id, 1, 7), call. = FALSE)
  }

  read_csv(I(old_lines), show_col_types = FALSE)
}

# One point for each score that exists in the current file or the commit.
# A blank score on both sides is left out.
# The html file is interactive: hover over a point to see the region and year.
score_check_plot <- function(compare, short_id, html_path) {
  goal_order <- c(
    "Index", "AO", "BD", "CW", "FP", "FIS", "MAR",
    "HS", "PRO", "FIL", "SEQ", "LE", "LIV", "ECO",
    "NP", "SP", "ICO", "LSP", "CCE", "TR", "LCA", "AFO"
  )

  # A new score has no previous value, so the change is the current score.
  # A removed score is shown as the negative of the previous score.
  plot_data <- compare %>%
    filter(!(is.na(new_score) & is.na(old_score))) %>%
    mutate(plot_change = coalesce(change, new_score, -old_score))

  present <- unique(plot_data$goal)
  goal_order <- c(goal_order[goal_order %in% present], sort(setdiff(present, goal_order)))

  # Spread points that share a goal so they do not sit on top of each other.
  set.seed(1)
  plot_data <- plot_data %>%
    mutate(
      goal = factor(goal, levels = goal_order),
      x_position = as.numeric(goal) + runif(n(), -0.15, 0.15),
      hover = paste0(
        goal, " ", dimension, "\n",
        region, ", ", year, "\n",
        "current: ", new_score, "\n",
        "previous: ", old_score, "\n",
        "change: ", round(plot_change, 2)
      )
    )

  interactive_plot <- plotly::plot_ly(
    plot_data,
    x = ~x_position,
    y = ~plot_change,
    color = ~dimension,
    colors = "Dark2",
    text = ~hover,
    type = "scatter",
    mode = "markers",
    hoverinfo = "text",
    marker = list(size = 6)
  ) %>%
    plotly::layout(
      title = paste("Scores compared to commit", short_id),
      xaxis = list(
        title = "",
        tickmode = "array",
        tickvals = seq_along(goal_order),
        ticktext = goal_order,
        tickangle = -90
      ),
      yaxis = list(
        title = "Change in score",
        range = c(-100, 100),
        autorange = FALSE
      ),
      hovermode = "closest"
    )

  htmlwidgets::saveWidget(interactive_plot, html_path, selfcontained = TRUE)

  # The plot is saved inside the html file. The extra folder is not needed.
  files_dir <- sub("\\.html$", "_files", html_path)
  if (dir.exists(files_dir)) {
    unlink(files_dir, recursive = TRUE)
  }
}

# How many scores changed, were added, or were removed, for each goal.
score_check_summary <- function(compare) {
  compare %>%
    group_by(goal, dimension) %>%
    summarise(
      n_changed = sum(!is.na(change) & change != 0),
      n_added = sum(!is.na(new_score) & is.na(old_score)),
      n_removed = sum(is.na(new_score) & !is.na(old_score)),
      .groups = "drop"
    ) %>%
    filter(n_changed > 0 | n_added > 0 | n_removed > 0) %>%
    arrange(goal, dimension)
}
