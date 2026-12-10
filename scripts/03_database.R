# Beyond Goals
# Author: Devina Saxena
# 03 - SQL Database

library(DBI)
library(RSQLite)
library(dplyr)

# Load saved datasets

shots_clean <- readRDS("data/shots_clean.rds")

matches <- readRDS("data/matches_raw.rds")

# Create SQLite database

con <- dbConnect(
  SQLite(),
  "data/beyond_goals.sqlite"
)

# Prepare match-level table

matches_table <- matches |>
  transmute(
    match_id = match_id,
    match_date = match_date,
    match_week = match_week,
    home_team_id = home_team.home_team_id,
    home_team = home_team.home_team_name,
    away_team_id = away_team.away_team_id,
    away_team = away_team.away_team_name,
    home_score = home_score,
    away_score = away_score
  )

head(matches_table)

dim(matches_table)






# Create player-level table

players_table <- shots_clean |>
  select(player_id, player_name) |>
  distinct()

dim(players_table)

n_distinct(players_table$player_id)

head(players_table)

# Verify player IDs are unique

players_table |>
  count(player_id) |>
  filter(n > 1)

# Prepare shot-level table

shots_table <- shots_clean |>
  select(-player_name) |>
  mutate(
    body_group = as.character(body_group),
    shot_type = as.character(shot_type)
  )

dim(shots_table)

head(shots_table)


# Identify inconsistent player names

duplicate_ids <- players_table |>
  count(player_id) |>
  filter(n > 1) |>
  pull(player_id)

shots_clean |>
  filter(player_id %in% duplicate_ids) |>
  count(player_id, player_name, sort = TRUE) |>
  arrange(player_id, desc(n))

# Standardize player names by player ID

players_table <- shots_clean |>
  count(player_id, player_name) |>
  arrange(player_id, desc(n), player_name) |>
  group_by(player_id) |>
  slice_head(n = 1) |>
  ungroup() |>
  select(player_id, player_name)

# Validate player primary key

dim(players_table)

n_distinct(players_table$player_id)

anyDuplicated(players_table$player_id)

# Confirm every shot has a matching player

setdiff(
  shots_table$player_id,
  players_table$player_id
)

# Confirm every shot has a matching match

setdiff(
  shots_table$match_id,
  matches_table$match_id
)


# Correct doubled apostrophes in player names

players_table <- players_table |>
  mutate(
    player_name = gsub("''", "'", player_name, fixed = TRUE)
  )

# Enable relational integrity checks

dbExecute(con, "PRAGMA foreign_keys = ON")

# Create matches table

dbExecute(con, "
  CREATE TABLE IF NOT EXISTS matches (
    match_id INTEGER PRIMARY KEY,
    match_date TEXT,
    match_week INTEGER,
    home_team_id INTEGER,
    home_team TEXT,
    away_team_id INTEGER,
    away_team TEXT,
    home_score INTEGER,
    away_score INTEGER
  )
")

# Create players table

dbExecute(con, "
  CREATE TABLE IF NOT EXISTS players (
    player_id INTEGER PRIMARY KEY,
    player_name TEXT NOT NULL
  )
")

# Create shots table

dbExecute(con, "
  CREATE TABLE IF NOT EXISTS shots (
    shot_id TEXT PRIMARY KEY,
    match_id INTEGER NOT NULL,
    player_id INTEGER NOT NULL,
    team_id INTEGER,
    team_name TEXT,
    minute INTEGER,
    second INTEGER,
    body_part TEXT,
    shot_type TEXT,
    technique TEXT,
    outcome TEXT,
    statsbomb_xg REAL,
    goal INTEGER CHECK (goal IN (0, 1)),
    x REAL,
    y REAL,
    body_group TEXT,
    distance REAL,
    angle REAL,

    FOREIGN KEY (match_id)
      REFERENCES matches(match_id),

    FOREIGN KEY (player_id)
      REFERENCES players(player_id)
  )
")

# Populate database tables safely

dbWithTransaction(con, {

  dbExecute(con, "DELETE FROM shots")
  dbExecute(con, "DELETE FROM players")
  dbExecute(con, "DELETE FROM matches")

  dbAppendTable(con, "matches", matches_table)

  dbAppendTable(con, "players", players_table)

  dbAppendTable(con, "shots", shots_table)

})

# Verify database structure

dbListTables(con)

dbGetQuery(con, "
  SELECT COUNT(*) AS total_matches
  FROM matches
")

dbGetQuery(con, "
  SELECT COUNT(*) AS total_players
  FROM players
")

dbGetQuery(con, "
  SELECT COUNT(*) AS total_shots
  FROM shots
")

dbGetQuery(con, "PRAGMA foreign_key_check")

# Rank players by expected goals

player_summary_sql <- dbGetQuery(con, "
  SELECT
    p.player_id,
    p.player_name,
    COUNT(*) AS shots,
    SUM(s.goal) AS goals,
    ROUND(SUM(s.statsbomb_xg), 2) AS total_xg,
    ROUND(AVG(s.statsbomb_xg), 3) AS xg_per_shot,
    ROUND(SUM(s.goal) - SUM(s.statsbomb_xg), 2)
      AS goals_minus_xg
  FROM shots AS s
  JOIN players AS p
    ON s.player_id = p.player_id
  GROUP BY p.player_id, p.player_name
  HAVING COUNT(*) >= 30
  ORDER BY total_xg DESC
")

head(player_summary_sql, 15)

# Close the database connection
dbDisconnect(con)

