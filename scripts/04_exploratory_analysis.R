# Beyond Goals
# Author: Devina Saxena
# 04 - Exploratory Data Analysis

library(dplyr)
library(ggplot2)

shots <- readRDS("data/shots_clean.rds")

# Project color palette

navy <- "#142D4E"
teal <- "#159D91"
gold <- "#E9B44C"

theme_set(
  theme_minimal(base_size = 13)
)

# Group shots into five-unit distance intervals

distance_summary <- shots |>
  mutate(
    distance_bin = floor(distance / 5) * 5
  ) |>
  group_by(distance_bin) |>
  summarise(
    shots = n(),
    goals = sum(goal),
    conversion = mean(goal),
    average_xg = mean(statsbomb_xg),
    .groups = "drop"
  ) |>
  filter(shots >= 30)

distance_summary

# Distance and goal probability

p_distance <- ggplot(
  distance_summary,
  aes(x = distance_bin + 2.5)
) +
  geom_line(
    aes(y = conversion, color = "Actual conversion"),
    linewidth = 1.2
  ) +
  geom_point(
    aes(y = conversion, color = "Actual conversion"),
    size = 3
  ) +
  geom_line(
    aes(y = average_xg, color = "StatsBomb xG"),
    linewidth = 1.2,
    linetype = "dashed"
  ) +
  scale_color_manual(
    values = c(
      "Actual conversion" = navy,
      "StatsBomb xG" = teal
    )
  ) +
  scale_y_continuous(
    labels = scales::percent
  ) +
  labs(
    title = "How Distance Shapes Scoring Probability",
    subtitle = "Premier League 2015/16 | Non-penalty shots",
    x = "Distance from goal (standardized pitch units)",
    y = "Scoring probability",
    color = NULL,
    caption = "Source: StatsBomb Open Data"
  ) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

p_distance

ggsave(
  "figures/01_distance_conversion.png",
  plot = p_distance,
  width = 9,
  height = 5.5,
  dpi = 300
)

# Shot map of Premier League scoring opportunities

p_shots <- ggplot(shots, aes(x = x, y = y)) +
  annotate(
    "rect",
    xmin = 60, xmax = 120,
    ymin = 0, ymax = 80,
    fill = "#F0F5F0",
    color = navy
  ) +
  annotate(
    "rect",
    xmin = 102, xmax = 120,
    ymin = 18, ymax = 62,
    fill = NA, color = navy
  ) +
  annotate(
    "rect",
    xmin = 114, xmax = 120,
    ymin = 30, ymax = 50,
    fill = NA, color = navy
  ) +
  annotate(
    "segment",
    x = 120, xend = 120,
    y = 36, yend = 44,
    color = navy, linewidth = 2
  ) +
  geom_point(
    aes(color = statsbomb_xg),
    alpha = 0.5,
    size = 1.5
  ) +
  scale_color_gradient(
    low = "#B8CDD1",
    high = "#D97706",
    labels = scales::percent
  ) +
  scale_y_reverse() +
  coord_fixed(
    xlim = c(60, 122),
    ylim = c(80, 0)
  ) +
  labs(
    title = "Where Do High-Quality Chances Come From?",
    subtitle = "Premier League 2015/16 | Attacking half",
    color = "Expected goals",
    caption = "Source: StatsBomb Open Data"
  ) +
  theme_void(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    plot.margin = margin(15, 15, 15, 15)
  )

p_shots

ggsave(
  "figures/02_shot_quality_map.png",
  plot = p_shots,
  width = 9,
  height = 7,
  dpi = 300
)