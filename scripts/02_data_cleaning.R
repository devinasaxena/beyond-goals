# Beyond Goals
# Author: Devina Saxena
# 02 - Data Cleaning and Feature Engineering

library(dplyr)

# Load collected datasets

shots <- readRDS("data/shots_raw.rds")

matches <- readRDS("data/matches_raw.rds")

dim(shots)

# Examine shot characteristics

shots |>
  count(body_part, sort = TRUE)

shots |>
  count(shot_type, sort = TRUE)

shots |>
  count(technique, sort = TRUE)

shots |>
  count(outcome, sort = TRUE)

# Validate numerical variables

summary(shots$x)

summary(shots$y)

summary(shots$statsbomb_xg)

# Check for invalid coordinates

shots |>
  filter(x < 0 | x > 120 | y < 0 | y > 80)

# Check for invalid xG probabilities

shots |>
  filter(statsbomb_xg < 0 | statsbomb_xg > 1)

# Check binary outcome

table(shots$goal)

# Create a cleaned modeling dataset

shots_clean <- shots |>
  filter(
    x >= 0, x <= 120,
    y >= 0, y <= 80,
    body_part != "Other",
    shot_type %in% c("Open Play", "Free Kick")
  ) |>
  mutate(
    body_group = case_when(
      body_part %in% c("Left Foot", "Right Foot") ~ "Foot",
      body_part == "Head" ~ "Head"
    ),
    body_group = factor(
      body_group,
      levels = c("Foot", "Head")
    ),
    shot_type = factor(
      shot_type,
      levels = c("Open Play", "Free Kick")
    )
  )

# Engineer geometric predictors

shots_clean <- shots_clean |>
  mutate(
    distance = sqrt(
      (120 - x)^2 + (40 - y)^2
    ),
    angle = atan2(
      8 * (120 - x),
      (120 - x)^2 + (y - 40)^2 - 16
    ) * 180 / pi
  )

# Validate cleaned observations

dim(shots_clean)

nrow(shots) - nrow(shots_clean)

colSums(is.na(shots_clean))

summary(shots_clean$distance)

summary(shots_clean$angle)

table(shots_clean$body_group)

table(shots_clean$shot_type)

sum(shots_clean$goal)

mean(shots_clean$goal)

# Save modeling dataset

saveRDS(
  shots_clean,
  "data/shots_clean.rds"
)

