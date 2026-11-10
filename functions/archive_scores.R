# After scores.csv is written, compare it with the copy saved in the last
# git commit. If any score was added, removed, or changed, copy the new
# file to scores_archive/scores_YYYY-MM-DD.csv. Today's date is used in
# the file name. If nothing changed, no copy is saved.

archive_scores <- function(scores_file = here::here("scores.csv")) {
  if (!file.exists(scores_file)) {
    stop("Scores were not found at ", scores_file, call. = FALSE)
  }

  current <- read_csv(scores_file, show_col_types = FALSE)
  saved <- archive_saved_scores()
  scores_differ <- archive_scores_differ(current, saved)

  if (!scores_differ) {
    message("scores.csv matches the saved version. No archive copy was saved.")
    return(tibble(updated = FALSE, archive_file = NA_character_))
  }

  archive_dir <- here::here("scores_archive")
  if (!dir.exists(archive_dir)) {
    dir.create(archive_dir)
  }

  # One file for the day. A later run on the same day replaces that copy.
  archive_file <- file.path(archive_dir, paste0("scores_", Sys.Date(), ".csv"))
  file.copy(scores_file, archive_file, overwrite = TRUE)

  message("Saved the updated scores to ", archive_file)
  tibble(updated = TRUE, archive_file = archive_file)
}

# scores.csv as it was stored in the last commit.
# An empty table means the file was not in that commit.
archive_saved_scores <- function() {
  old_lines <- system2(
    "git",
    c("-C", here::here(), "show", "HEAD:scores.csv"),
    stdout = TRUE,
    stderr = TRUE
  )
  if (!is.null(attr(old_lines, "status"))) {
    return(tibble(
      goal = character(),
      year = numeric(),
      region = character(),
      dimension = character(),
      score = numeric()
    ))
  }

  read_csv(I(old_lines), show_col_types = FALSE)
}

# TRUE when a row was added or removed, or when a score value changed.
# A blank score is treated as missing, so two blank scores still match.
archive_scores_differ <- function(current, saved) {
  current <- archive_prepare(current) %>%
    mutate(in_current = TRUE)
  saved <- archive_prepare(saved) %>%
    mutate(in_saved = TRUE)

  compare <- full_join(
    current, saved,
    by = c("goal", "year", "region", "dimension")
  )

  any(is.na(compare$in_current)) ||
    any(is.na(compare$in_saved)) ||
    any(compare$score.x != compare$score.y, na.rm = TRUE) ||
    any(is.na(compare$score.x) != is.na(compare$score.y))
}

# Keep the columns used to match a score, in a consistent type.
archive_prepare <- function(scores) {
  scores %>%
    mutate(
      year = as.numeric(year),
      score = as.numeric(score)
    ) %>%
    select(goal, year, region, dimension, score)
}
