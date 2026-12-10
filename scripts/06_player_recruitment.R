# Beyond Goals
# Author: Devina Saxena
# 06 - Player Recruitment Analysis

library(dplyr)
library(ggplot2)
library(DBI)
library(RSQLite)

shots <- readRDS("data/shots_clean.rds")

# Create match-level cross-validation folds

set.seed(42)

match_folds <- tibble(
  match_id = unique(shots$match_id)
) |>
  mutate(
    fold = sample(rep(1:5, length.out = n()))
  )

shots <- shots |>
  left_join(match_folds, by = "match_id")

match_folds |> count(fold)

table(shots$fold, useNA = "always")

# Generate out-of-fold expected goals

shots$our_xg <- NA_real_

for (k in 1:5) {

  idx <- which(shots$fold == k)

  fold_model <- glm(
    goal ~ distance + angle +
      body_group + shot_type,
    data = shots[shots$fold != k, ],
    family = binomial(link = "logit")
  )

  shots$our_xg[idx] <- predict(
    fold_model,
    newdata = shots[idx, ],
    type = "response"
  )

  cat("Fold", k, "- Predicted", length(idx), "shots\n")
}

# Validate predictions

stopifnot(
  !anyNA(shots$our_xg),
  all(shots$our_xg >= 0),
  all(shots$our_xg <= 1)
)

summary(shots$our_xg)

sum(shots$our_xg)
sum(shots$statsbomb_xg)
sum(shots$goal)

# Save shot-level predictions

saveRDS(
  shots,
  "data/shots_with_predictions.rds"
)

# Retrieve standardized player names from SQLite

con <- dbConnect(
  SQLite(),
  "data/beyond_goals.sqlite"
)

players <- dbGetQuery(
  con,
  "SELECT player_id, player_name FROM players"
)

dbDisconnect(con)

# Aggregate player-level performance

player_performance <- shots |>
  select(-player_name) |>
  left_join(players, by = "player_id") |>
  group_by(player_id, player_name) |>
  summarise(
    shots = n(),
    goals = sum(goal),
    total_xg = sum(our_xg),
    total_statsbomb_xg = sum(statsbomb_xg),
    xg_per_shot = mean(our_xg),
    conversion_rate = mean(goal),
    .groups = "drop"
  ) |>
  mutate(
    goals_minus_xg = goals - total_xg,
    goals_minus_statsbomb = goals - total_statsbomb_xg
  )

# Validate player-level aggregation

stopifnot(
  !anyNA(player_performance$total_xg),
  !anyNA(player_performance$player_name),
  sum(player_performance$shots) == nrow(shots),
  sum(player_performance$goals) == sum(shots$goal)
)

# Establish minimum shot threshold

recruitment_pool <- player_performance |>
  filter(shots >= 30)

nrow(recruitment_pool)

# Inspect leading players by expected goals

recruitment_pool |>
  arrange(desc(total_xg)) |>
  select(
    player_name,
    shots,
    goals,
    total_xg,
    total_statsbomb_xg,
    xg_per_shot,
    goals_minus_xg
  ) |>
  head(15) |>
  print(width = Inf)



library(ggrepel)

# Identify notable players for annotation

label_players <- recruitment_pool |>
  filter(
    player_name %in% c(
      "Harry Kane",
      "Romelu Lukaku Menama",
      "Jamie Vardy",
      "Sergio Leonel Agüero del Castillo",
      "Aleksandar Mitrović",
      "Shinji Okazaki",
      "Odion Jude Ighalo",
      "Christian Benteke Liolo"
    )
  ) |>
  mutate(
    short_name = case_when(
      grepl("Lukaku", player_name) ~ "Lukaku",
      grepl("Kane", player_name) ~ "Kane",
      grepl("Vardy", player_name) ~ "Vardy",
      grepl("Agüero", player_name) ~ "Agüero",
      grepl("Mitrović", player_name) ~ "Mitrović",
      grepl("Okazaki", player_name) ~ "Okazaki",
      grepl("Ighalo", player_name) ~ "Ighalo",
      grepl("Benteke", player_name) ~ "Benteke"
    )
  )

# Compare actual goals with expected goals

p_player_performance <- ggplot(
  recruitment_pool,
  aes(x = total_xg, y = goals)
) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "grey50"
  ) +
  geom_point(
    aes(
      size = shots,
      color = goals_minus_xg
    ),
    alpha = 0.8
  ) +
  geom_text_repel(
    data = label_players,
    aes(label = short_name),
    size = 3.8,
    seed = 42,
    box.padding = 0.5,
    max.overlaps = Inf
  ) +
  scale_color_gradient2(
    low = "#D97706",
    mid = "#B8CDD1",
    high = "#159D91",
    midpoint = 0
  ) +
  scale_size_continuous(
    range = c(2, 7)
  ) +
  expand_limits(x = 0, y = 0) +
  coord_equal() +
  labs(
    title = "Beyond the Goals Column",
    subtitle = paste(
      "Actual vs. expected goals |",
      "Players with at least 30 eligible shots"
    ),
    x = "Expected Goals (Our Model)",
    y = "Actual Goals",
    color = "Goals minus xG",
    size = "Shots",
    caption = "Source: StatsBomb Open Data | Premier League 2015/16"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

p_player_performance


ggsave(
  "figures/05_player_performance.png",
  plot = p_player_performance,
  width = 10,
  height = 8,
  dpi = 300
)

# Calculate attacking performance rankings

player_rankings <- recruitment_pool |>
  mutate(
    goals_rank = min_rank(desc(goals)),
    xg_rank = min_rank(desc(total_xg)),
    statsbomb_rank = min_rank(desc(total_statsbomb_xg)),

    rank_gap = goals_rank - xg_rank,
    statsbomb_rank_gap = goals_rank - statsbomb_rank
  )

player_rankings |>
  arrange(desc(rank_gap)) |>
  select(
    player_name,
    shots,
    goals,
    total_xg,
    goals_rank,
    xg_rank,
    rank_gap,
    statsbomb_rank_gap
  ) |>
  head(15) |>
  print(width = Inf)

# Identify candidates supported by both xG models

scouting_candidates <- player_rankings |>
  filter(
    rank_gap > 0,
    statsbomb_rank_gap > 0,
    goals_minus_xg < 0,
    goals_minus_statsbomb < 0
  ) |>
  mutate(
    consensus_rank_gap = (
      rank_gap + statsbomb_rank_gap
    ) / 2
  ) |>
  arrange(desc(consensus_rank_gap))

nrow(scouting_candidates)

scouting_candidates |>
  select(
    player_name,
    shots,
    goals,
    total_xg,
    total_statsbomb_xg,
    xg_per_shot,
    consensus_rank_gap
  ) |>
  head(15) |>
  print(width = Inf)

# Test sensitivity to the minimum shot threshold

build_scouting_pool <- function(data, min_shots) {

  data |>
    filter(shots >= min_shots) |>
    mutate(
      goals_rank = min_rank(desc(goals)),
      xg_rank = min_rank(desc(total_xg)),
      statsbomb_rank = min_rank(desc(total_statsbomb_xg)),

      rank_gap = goals_rank - xg_rank,

      statsbomb_rank_gap = goals_rank - statsbomb_rank,

      consensus_rank_gap = (
        rank_gap + statsbomb_rank_gap
      ) / 2
    ) |>
    filter(
      rank_gap > 0,
      statsbomb_rank_gap > 0,
      goals_minus_xg < 0,
      goals_minus_statsbomb < 0
    ) |>
    arrange(desc(consensus_rank_gap))
}

candidates_30 <- build_scouting_pool(
  player_performance,
  min_shots = 30
)

candidates_50 <- build_scouting_pool(
  player_performance,
  min_shots = 50
)

nrow(candidates_30)

nrow(candidates_50)

candidates_50 |>
  select(
    player_name,
    shots,
    goals,
    total_xg,
    total_statsbomb_xg,
    consensus_rank_gap
  ) |>
  head(15) |>
  print(width = Inf)

# Identify players shortlisted under both thresholds

persistent_candidates <- candidates_30 |>
  semi_join(
    candidates_50,
    by = "player_id"
  )

persistent_candidates |>
  select(
    player_name,
    shots,
    goals,
    total_xg,
    total_statsbomb_xg,
    xg_per_shot,
    consensus_rank_gap
  ) |>
  print(width = Inf)

# Construct the persistent scouting shortlist

final_shortlist <- candidates_30 |>
  select(
    player_id,
    player_name,
    shots,
    goals,
    total_xg,
    total_statsbomb_xg,
    xg_per_shot,
    goals_minus_xg,
    goals_minus_statsbomb,
    rank_gap_30 = consensus_rank_gap
  ) |>
  inner_join(
    candidates_50 |>
      select(
        player_id,
        rank_gap_50 = consensus_rank_gap
      ),
    by = "player_id"
  ) |>
  arrange(desc(rank_gap_50))

print(final_shortlist, width = Inf)

final_shortlist <- final_shortlist |>
  mutate(
    display_name = case_when(
      grepl("Bony", player_name) ~ "Wilfried Bony",
      grepl("Benteke", player_name) ~ "Christian Benteke",
      TRUE ~ player_name
    )
  )

library(tidyr)

# Prepare shortlist for visualization

shortlist_long <- final_shortlist |>
  select(
    display_name,
    goals,
    total_xg,
    total_statsbomb_xg
  ) |>
  pivot_longer(
    cols = -display_name,
    names_to = "metric",
    values_to = "value"
  ) |>
  mutate(
    metric = recode(
      metric,
      goals = "Actual Goals",
      total_xg = "Our xG",
      total_statsbomb_xg = "StatsBomb xG"
    ),
    display_name = factor(
      display_name,
      levels = rev(final_shortlist$display_name)
    )
  )

# Visualize persistent scouting candidates

p_shortlist <- ggplot(
  shortlist_long,
  aes(x = value, y = display_name)
) +
  geom_line(
    aes(group = display_name),
    color = "grey75",
    linewidth = 1.3
  ) +
  geom_point(
    aes(color = metric),
    size = 4
  ) +
  scale_color_manual(
    values = c(
      "Actual Goals" = "#142D4E",
      "Our xG" = "#159D91",
      "StatsBomb xG" = "#E9B44C"
    )
  ) +
  scale_x_continuous(
    limits = c(0, NA),
    breaks = seq(0, 12, 2)
  ) +
  labs(
    title = "Beyond Goals: The Scouting Shortlist",
    subtitle = paste(
      "Nine candidates supported by both models",
      "and both shot thresholds"
    ),
    x = "Goals / Expected Goals",
    y = NULL,
    color = NULL,
    caption = paste(
      "Source: StatsBomb Open Data |",
      "Premier League 2015/16"
    )
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )

p_shortlist

ggsave(
  "figures/06_scouting_shortlist.png",
  plot = p_shortlist,
  width = 10,
  height = 6.5,
  dpi = 300
)

# Export player performance and scouting results

write.csv(
  player_performance,
  "data/player_performance.csv",
  row.names = FALSE
)

write.csv(
  player_rankings,
  "data/player_rankings.csv",
  row.names = FALSE
)

write.csv(
  final_shortlist,
  "data/scouting_shortlist.csv",
  row.names = FALSE
)