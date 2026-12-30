-- Migration: 003_seasons.sql
-- Description: Persistent league seasons
-- Version: 3

-- The newest season is the current one, older rows are past seasons.
CREATE TABLE IF NOT EXISTS seasons (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  current_round INTEGER NOT NULL DEFAULT 1,
  created_at TEXT NOT NULL DEFAULT CURRENT_TIMESTAMP
);

-- team_id is the account id, team_name a snapshot taken when the season starts.
CREATE TABLE IF NOT EXISTS season_teams (
  season_id INTEGER NOT NULL REFERENCES seasons(id),
  team_id INTEGER NOT NULL,
  team_name TEXT NOT NULL,
  PRIMARY KEY (season_id, team_id)
);

CREATE TABLE IF NOT EXISTS season_matchups (
  season_id INTEGER NOT NULL REFERENCES seasons(id),
  round INTEGER NOT NULL,
  home_id INTEGER NOT NULL,
  away_id INTEGER NOT NULL,
  PRIMARY KEY (season_id, round, home_id)
);

-- game_state is the final GameState as JSON, pitch log included, for replays.
CREATE TABLE IF NOT EXISTS season_games (
  season_id INTEGER NOT NULL REFERENCES seasons(id),
  game_number INTEGER NOT NULL,
  round INTEGER NOT NULL,
  home_id INTEGER NOT NULL,
  away_id INTEGER NOT NULL,
  home_score INTEGER NOT NULL,
  away_score INTEGER NOT NULL,
  innings INTEGER NOT NULL,
  game_state TEXT NOT NULL,
  PRIMARY KEY (season_id, game_number)
);

PRAGMA user_version = 3;
