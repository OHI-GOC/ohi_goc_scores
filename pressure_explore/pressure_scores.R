# Maps and time series of the goal pressure scores in scores.csv.
#
# Each goal and subgoal is its own value in the goal column. The pressure
# dimension is the 0–1 score already calculated for that goal. These figures
# use that score. They do not reopen the individual pressure layers.
#
# trend_maps/ is a separate set. For each region and goal, a straight line is
# fitted to the pressure score in 2021–2025. The map color is that slope.
#
# Run from anywhere:
#   Rscript /home/frazier/ohi_goc_scores/pressure_explore/pressure_scores.R

library(tidyverse)
library(sf)

sf_use_s2(FALSE)

repo_root <- "/home/frazier/ohi_goc_scores"
out_dir <- file.path(repo_root, "pressure_explore")
map_dir <- file.path(out_dir, "maps")
trend_dir <- file.path(out_dir, "trends")
trend_map_dir <- file.path(out_dir, "trend_maps")
dir.create(map_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(trend_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(trend_map_dir, showWarnings = FALSE, recursive = TRUE)

# Parents sit next to the subgoals they are built from.
goal_labels <- c(
  AO = "Artisanal opportunity",
  AFO = "Artisanal fishing opportunity",
  LCA = "Local coastal access",
  FP = "Food provision",
  FIS = "Fisheries",
  MAR = "Mariculture",
  BD = "Biodiversity",
  CW = "Clean water",
  HS = "Habitat services",
  PRO = "Coastal protection",
  FIL = "Pollution filtration",
  SEQ = "Carbon sequestration",
  LE = "Livelihoods and economies",
  LIV = "Livelihoods",
  ECO = "Economies",
  NP = "Natural products",
  SP = "Sense of place",
  ICO = "Iconic species",
  LSP = "Lasting special places",
  CCE = "Coastal community engagement",
  TR = "Tourism and recreation"
)

region_labels <- c(
  region_1 = "Western Upper Gulf",
  region_2 = "Western Midriff Islands",
  region_3 = "Western Central Gulf",
  region_4 = "Western Southern Gulf",
  region_5 = "Eastern Upper Gulf",
  region_6 = "Eastern Midriff Islands",
  region_7 = "Southern Sonora Coast",
  region_8 = "Sinaloa Coast",
  region_9 = "Southeastern Gulf"
)

region_colours <- c(
  "Western Upper Gulf" = "#C03729",
  "Western Midriff Islands" = "#E68C7C",
  "Western Central Gulf" = "#FC8F24",
  "Western Southern Gulf" = "#DCAA38",
  "Eastern Upper Gulf" = "#CBD2A0",
  "Eastern Midriff Islands" = "#98A25A",
  "Southern Sonora Coast" = "#747428",
  "Sinaloa Coast" = "#627391",
  "Southeastern Gulf" = "#8D61A9"
)

scores <- read_csv(file.path(repo_root, "scores.csv"), show_col_types = FALSE)

pressure <- scores %>%
  filter(dimension == "pressure", region %in% names(region_labels)) %>%
  mutate(
    goal = factor(goal, levels = names(goal_labels)),
    goal_label = goal_labels[as.character(goal)],
    region_label = factor(unname(region_labels[region]), levels = unname(region_labels)),
    year = as.integer(year)
  )

# INDEX has no pressure score, and region_0 is not given one.
stopifnot(!any(is.na(pressure$goal)))

map_year <- max(pressure$year)
pressure_map <- pressure %>% filter(year == map_year)

regions <- st_read(
  file.path(repo_root, "ohi_regions", "goc_ohi_rgns.shp"),
  quiet = TRUE
) %>%
  st_make_valid() %>%
  mutate(
    rgn_id = trimws(as.character(rgn_id)),
    location = trimws(as.character(location)),
    region_key = tolower(rgn_id)
  )

marine <- regions %>% filter(location == "marine")
land <- regions %>% filter(location == "land")
marine_bbox <- st_bbox(marine)

# Same window for every map, with a small margin around the marine regions.
xpad <- diff(as.numeric(marine_bbox[c("xmin", "xmax")])) * 0.04
ypad <- diff(as.numeric(marine_bbox[c("ymin", "ymax")])) * 0.04

# YlOrRd runs from yellow to dark red. direction = 1 keeps dark red on the
# high end, so a higher pressure is the darker color. Limits stay at 0 and 1.
pressure_fill <- scale_fill_distiller(
  palette = "YlOrRd",
  direction = 1,
  limits = c(0, 1),
  breaks = seq(0, 1, by = 0.25),
  na.value = "grey85",
  name = "Pressure"
)

rebuild_scores <- !("--trend-maps-only" %in% commandArgs(trailingOnly = TRUE))

if (rebuild_scores) for (this_goal in levels(pressure$goal)) {
  this_label <- goal_labels[[this_goal]]
  map_df <- marine %>%
    left_join(
      pressure_map %>%
        filter(goal == this_goal) %>%
        transmute(region_key = region, score),
      by = "region_key"
    )

  p_map <- ggplot() +
    geom_sf(data = land, fill = "grey92", color = "grey70", linewidth = 0.25) +
    geom_sf(data = map_df, aes(fill = score), color = "grey30", linewidth = 0.3) +
    pressure_fill +
    coord_sf(
      xlim = c(marine_bbox["xmin"] - xpad, marine_bbox["xmax"] + xpad),
      ylim = c(marine_bbox["ymin"] - ypad, marine_bbox["ymax"] + ypad),
      expand = FALSE
    ) +
    labs(
      title = paste0(this_label, " (", this_goal, ")"),
      subtitle = paste("Pressure score in", map_year)
    ) +
    theme_void(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5, color = "grey15"),
      plot.subtitle = element_text(hjust = 0.5, color = "grey40"),
      legend.position = "right",
      legend.title = element_text(face = "bold"),
      legend.key.height = unit(1.15, "cm"),
      plot.margin = margin(8, 8, 8, 8)
    )

  ggsave(
    file.path(map_dir, paste0("pressure_map_", this_goal, ".png")),
    p_map,
    width = 7,
    height = 8,
    dpi = 140
  )

  trend_df <- pressure %>% filter(goal == this_goal)

  p_trend <- ggplot(trend_df, aes(year, score, color = region_label, group = region_label)) +
    geom_line(linewidth = 0.7) +
    geom_point(size = 2) +
    scale_color_manual(values = region_colours, name = "Region", drop = FALSE) +
    scale_x_continuous(breaks = sort(unique(pressure$year))) +
    scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, by = 0.25)) +
    labs(
      title = paste0(this_label, " (", this_goal, ")"),
      subtitle = "Pressure score by region",
      x = "Year",
      y = "Pressure score"
    ) +
    theme_bw(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", color = "grey15"),
      plot.subtitle = element_text(color = "grey40"),
      panel.grid.minor = element_blank(),
      legend.position = "right"
    )

  ggsave(
    file.path(trend_dir, paste0("pressure_trend_", this_goal, ".png")),
    p_trend,
    width = 9,
    height = 5.5,
    dpi = 140
  )

  message("Wrote ", this_goal)
}

# Slope of score on year for 2021–2025. A goal with fewer than two scores
# in a region is left blank.
fit_slope <- function(year, score) {
  ok <- !is.na(score)
  if (sum(ok) < 2) {
    return(NA_real_)
  }
  fit <- lm(score ~ year, data = data.frame(year = year[ok], score = score[ok]))
  unname(coef(fit)[["year"]])
}

trend_years <- 2021:2025
slopes <- pressure %>%
  filter(year %in% trend_years) %>%
  group_by(goal, region, region_label) %>%
  summarise(
    n_years = sum(!is.na(score)),
    slope = fit_slope(year, score),
    .groups = "drop"
  ) %>%
  mutate(
    region_key = region,
    slope_label = if_else(is.na(slope), "", sprintf("%+.4f", slope))
  )

write_csv(slopes %>% select(-slope_label), file.path(out_dir, "pressure_trend_lm.csv"))

slope_limit <- max(abs(slopes$slope), na.rm = TRUE)
slope_limit <- ceiling(slope_limit * 200) / 200

# Red is a rising pressure. Blue is a falling pressure. Zero is the middle.
trend_fill <- scale_fill_distiller(
  palette = "RdBu",
  direction = -1,
  limits = c(-slope_limit, slope_limit),
  breaks = seq(-slope_limit, slope_limit, length.out = 5),
  labels = function(x) sprintf("%+.3f", x),
  na.value = "grey85",
  name = "Change per year"
)

# Place each slope on the land beside its region. Western regions are
# nudged onto Baja California. Eastern regions are nudged onto the mainland.
# A point left in the water overlaps the region across the Gulf.
label_pts <- marine %>%
  st_point_on_surface() %>%
  mutate(
    nudge_x = if_else(region_key %in% paste0("region_", 1:4), -130000, 130000)
  )

for (this_goal in levels(pressure$goal)) {
  this_label <- goal_labels[[this_goal]]
  this_slope <- slopes %>% filter(goal == this_goal)

  map_df <- marine %>%
    left_join(this_slope %>% select(region_key, slope), by = "region_key")

  labels_sf <- label_pts %>%
    left_join(this_slope %>% select(region_key, slope_label), by = "region_key") %>%
    filter(slope_label != "")
  xy <- st_coordinates(labels_sf)
  colnames(xy) <- c("X", "Y")
  labels_df <- labels_sf %>%
    st_drop_geometry() %>%
    bind_cols(as_tibble(xy)) %>%
    mutate(X = X + nudge_x)

  p_slope <- ggplot() +
    geom_sf(data = land, fill = "grey92", color = "grey70", linewidth = 0.25) +
    geom_sf(data = map_df, aes(fill = slope), color = "grey30", linewidth = 0.3) +
    geom_label(
      data = labels_df,
      aes(X, Y, label = slope_label),
      size = 2.5,
      fill = alpha("white", 0.85),
      label.size = 0,
      label.padding = unit(0.12, "lines")
    ) +
    trend_fill +
    coord_sf(
      xlim = c(marine_bbox["xmin"] - 240000, marine_bbox["xmax"] + 240000),
      ylim = c(marine_bbox["ymin"] - ypad, marine_bbox["ymax"] + ypad),
      expand = FALSE
    ) +
    labs(
      title = paste0(this_label, " (", this_goal, ")"),
      subtitle = "Linear trend in pressure, 2021–2025"
    ) +
    theme_void(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5, color = "grey15"),
      plot.subtitle = element_text(hjust = 0.5, color = "grey40"),
      legend.position = "right",
      legend.title = element_text(face = "bold"),
      legend.key.height = unit(1.15, "cm"),
      plot.margin = margin(8, 8, 8, 8)
    )

  ggsave(
    file.path(trend_map_dir, paste0("pressure_lm_", this_goal, ".png")),
    p_slope,
    width = 7,
    height = 8,
    dpi = 140
  )
}

message(
  "Maps: ", length(list.files(map_dir, pattern = "\\.png$")),
  "  Trends: ", length(list.files(trend_dir, pattern = "\\.png$")),
  "  Trend maps: ", length(list.files(trend_map_dir, pattern = "\\.png$")),
  "  Slope limit: ", slope_limit
)
