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