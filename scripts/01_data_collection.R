# Beyond Goals
# Author: Devina Saxena
# 01 - Data Collection
# Source: StatsBomb Open Data

library(jsonlite)
library(dplyr)

# Import competitions
base_url <- paste0(
  "https://raw.githubusercontent.com/",
  "statsbomb/open-data/master/data/"
)

competitions <- fromJSON(
  paste0(base_url, "competitions.json")
)

# Select Premier League 2015/2016
season <- competitions |>
  filter(
    competition_name == "Premier League",
    season_name == "2015/2016"
  )

# Import match data
matches_url <- paste0(
  base_url,
  "matches/",
  season$competition_id, "/",
  season$season_id, ".json"
)

matches <- fromJSON(matches_url, flatten = TRUE)

# Verify match coverage
nrow(matches)
n_distinct(matches$match_id)
dim(matches)

# Import events from one match
test_match_id <- matches$match_id[1]

events_url <- paste0(
  base_url,
  "events/",
  test_match_id,
  ".json"
)

test_events <- fromJSON(
  events_url,
  flatten = TRUE
)

# Inspect match events
test_match_id
dim(test_events)
names(test_events)

# Examine event types
test_events |>
  count(type.name, sort = TRUE)

# Extract shot events from the test match
test_shots <- test_events |>
  filter(type.name == "Shot")

nrow(test_shots)

# Examine possible shot outcomes
test_shots |>
  count(shot.outcome.name, sort = TRUE)

# Inspect shot coordinates
head(test_shots$location)

# Construct a shot-level dataset

shots_sample <- test_shots |>
  transmute(
    match_id = test_match_id,
    shot_id = id,
    player_id = player.id,
    player_name = player.name,
    team_id = team.id,
    team_name = team.name,
    minute = minute,
    second = second,
    location = location,
    body_part = shot.body_part.name,
    shot_type = shot.type.name,
    technique = shot.technique.name,
    outcome = shot.outcome.name,
    statsbomb_xg = shot.statsbomb_xg,
    goal = as.integer(outcome == "Goal")
  )

View(shots_sample)

# Extract x and y coordinates

shots_sample <- shots_sample |>
  mutate(
    x = vapply(location, function(p) p[1], numeric(1)),
    y = vapply(location, function(p) p[2], numeric(1))
  ) |>
  select(-location)

View(shots_sample)

# Verify shot-level data

dim(shots_sample)

shots_sample |>
  select(player_name, x, y, goal, statsbomb_xg) |>
  head(10)

summary(shots_sample$statsbomb_xg)

sum(shots_sample$goal)

# Calculate distance from the goal center

shots_sample <- shots_sample |>
  mutate(
    distance = sqrt((120 - x)^2 + (40 - y)^2)
  )

# Calculate shooting angle in degrees

shots_sample <- shots_sample |>
  mutate(
    angle = atan2(
      8 * (120 - x),
      (120 - x)^2 + (y - 40)^2 - 16
    ) * 180 / pi
  )

# Inspect engineered features

shots_sample |>
  select(
    player_name,
    x,
    y,
    distance,
    angle,
    goal,
    statsbomb_xg
  ) |>
  head(10)

summary(shots_sample$distance)

summary(shots_sample$angle)

dim(shots_sample)

# Function to collect shots from any match

get_match_shots <- function(match_id) {

  url <- paste0(
    base_url,
    "events/",
    match_id,
    ".json"
  )

  events <- fromJSON(url, flatten = TRUE)

  shots <- events |>
    filter(type.name == "Shot") |>
    transmute(
      match_id = match_id,
      shot_id = id,
      player_id = player.id,
      player_name = player.name,
      team_id = team.id,
      team_name = team.name,
      minute = minute,
      second = second,
      location = location,
      body_part = shot.body_part.name,
      shot_type = shot.type.name,
      technique = shot.technique.name,
      outcome = shot.outcome.name,
      statsbomb_xg = shot.statsbomb_xg,
      goal = as.integer(outcome == "Goal")
    )

  shots <- shots |>
    mutate(
      x = vapply(location, function(p) p[1], numeric(1)),
      y = vapply(location, function(p) p[2], numeric(1))
    ) |>
    select(-location)

  return(shots)
}

# Test the function on two matches

match_1 <- get_match_shots(matches$match_id[1])

match_2 <- get_match_shots(matches$match_id[2])

dim(match_1)
dim(match_2)

head(match_2)

# Combine multiple matches

shots_test <- bind_rows(match_1, match_2)

dim(shots_test)

shots_test |>
  count(match_id)

# Test combining matches

shots_test <- bind_rows(match_1, match_2)

dim(shots_test)

# Handle potential download errors

safe_get_shots <- function(match_id) {
  tryCatch(
    get_match_shots(match_id),
    error = function(e) {
      message(
        "Failed match: ", match_id,
        " - ", conditionMessage(e)
      )
      return(NULL)
    }
  )
}

# Collect full-season shot data

shots_list <- vector("list", nrow(matches))

for (i in seq_len(nrow(matches))) {

  message("Collecting match ", i, " of ", nrow(matches))

  shots_list[i] <- list(
    safe_get_shots(matches$match_id[i])
  )

  Sys.sleep(0.2)
}

all_shots <- bind_rows(shots_list)

# Check dataset completeness

dim(all_shots)

n_distinct(all_shots$match_id)

n_distinct(all_shots$player_id)

n_distinct(all_shots$team_id)

sum(all_shots$goal)

# Identify unsuccessful downloads

missing_matches <- setdiff(
  matches$match_id,
  all_shots$match_id
)

missing_matches

# Save datasets for future analysis

saveRDS(all_shots, "data/shots_raw.rds")

saveRDS(matches, "data/matches_raw.rds")


# Validate full-season dataset

dim(all_shots)

n_distinct(all_shots$match_id)

n_distinct(all_shots$player_id)

n_distinct(all_shots$team_id)

sum(all_shots$goal)

n_distinct(all_shots$shot_id)

# Check for missing matches

missing_matches <- setdiff(
  matches$match_id,
  all_shots$match_id
)

missing_matches

# Check missing values

colSums(is.na(all_shots))

# Save collected data locally

saveRDS(all_shots, "data/shots_raw.rds")

saveRDS(matches, "data/matches_raw.rds")

list.files("data")