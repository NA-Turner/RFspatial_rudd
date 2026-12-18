#Rudd depth x hour detection probability heat maps by season and harbour
#requires pa_data (detections dataframe with SensorType, Sensor.Val, season; SensorType 1 = depth)

library(dplyr)
library(tidyr)
library(ggplot2)

# pa_data <- readRDS("01_data/02_processed_files/TBD/PA RFspatial Rudd.rds")

depth_lv    <- c("<1", paste(1:9, 2:10, sep = "-"), "10+")   # depth bins (m); everything >= 10 m pooled
season_lv     <- c("Spring", "Summer", "Fall", "Winter")
harbour_key <- c(HAM = "Hamilton Harbour")   # glatos_array -> harbour name

# ── 1. Depth detections with hour and season ─────────────────────────────────
# depth (pressure) sensor detections only
pa_data <- pa_data %>% filter(SensorType == "1")

depth_dets <- pa_data |>
  filter(!is.na(Sensor.Val), glatos_array %in% names(harbour_key)) |>
  mutate(
    harbour   = unname(harbour_key[glatos_array]),
    hour      = as.integer(format(detection_timestamp_EST, "%H")),
    season    = factor(season, levels = season_lv),
    depth_bin = factor(depth_lv[pmin(floor(pmax(Sensor.Val, 0)), 10) + 1], levels = depth_lv)   # negatives (sensor offset) -> "<1"
  )

# ── 2. Per individual: proportion of detections in each depth x hour cell ────
# proportions sum to 1 across all depths and hours for each fish/season/harbour
ind_props <- depth_dets |>
  count(harbour, season, transmitter_id, depth_bin, hour, name = "n") |>
  group_by(harbour, season, transmitter_id) |>
  complete(depth_bin = factor(depth_lv, levels = depth_lv),
           hour = 0:23, fill = list(n = 0)) |>
  mutate(prop = n / sum(n)) |>
  ungroup()

# check: should all be 1
ind_props |>
  summarise(total = sum(prop), .by = c(harbour, season, transmitter_id)) |>
  pull(total) |> range()

# ── 3. Mean and SD across individuals ────────────────────────────────────────
cell_summary <- ind_props |>
  group_by(harbour, season, depth_bin, hour) |>
  summarise(n_fish = n_distinct(transmitter_id),
            mean_prop = mean(prop),
            sd_prop   = sd(prop),
            .groups = "drop")

# ── 4. Daily peak (depth/hour cell with highest mean probability) ────────────
peaks <- cell_summary |>
  group_by(harbour, season) |>
  slice_max(mean_prop, n = 1, with_ties = FALSE) |>
  ungroup()
peaks

# ── 5. Heat maps ─────────────────────────────────────────────────────────────
plot_dat <- cell_summary
peak_dat <- peaks

heat_theme <- theme_bw() +
  theme(strip.background = element_rect(fill = "grey90"),
        panel.grid = element_blank(),
        axis.text = element_text(size = 11),
        axis.title = element_text(size = 13),
        strip.text = element_text(size = 12))

make_heat <- function(fill_var, fill_lab, palette = "viridis", peak = TRUE) {
  p <- ggplot(plot_dat, aes(hour, depth_bin, fill = .data[[fill_var]])) +
    geom_tile() +
    scale_fill_viridis_c(option = palette, name = fill_lab) +
    scale_y_discrete(name = "Depth (m)", limits = rev(depth_lv)) +
    scale_x_continuous(name = "Hour of day (EST)", breaks = c(0, 6, 12, 18), expand = c(0, 0)) +
    facet_grid(harbour ~ season) +
    heat_theme
  if (peak) {
    p <- p + geom_point(data = peak_dat, aes(hour, depth_bin),
                        inherit.aes = FALSE, shape = 8, colour = "red", size = 3, stroke = 1)
  }
  p
}

heat_mean <- make_heat("mean_prop", "Mean\nprobability")   # red star = daily peak
heat_sd   <- make_heat("sd_prop", "SD of\nprobability", palette = "magma", peak = FALSE)

heat_mean
heat_sd

# ggsave("03_outputs/01_figures/rudd_depth_hour_mean_heatmap.png", heat_mean, width = 12, height = 5, dpi = 300)
# ggsave("03_outputs/01_figures/rudd_depth_hour_sd_heatmap.png",   heat_sd,   width = 12, height = 5, dpi = 300)
