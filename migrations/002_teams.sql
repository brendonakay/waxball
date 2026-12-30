-- Migration: 002_teams.sql
-- Description: Saved league team per account
-- Version: 2

-- Slot 0 is the starting pitcher, slots 1 to 9 are the batting order.
CREATE TABLE IF NOT EXISTS teams (
  user_id INTEGER NOT NULL REFERENCES users(id),
  slot INTEGER NOT NULL,
  player_id INTEGER NOT NULL REFERENCES players(id),
  PRIMARY KEY (user_id, slot)
);

PRAGMA user_version = 2;
