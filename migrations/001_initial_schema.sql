-- Migration: 001_initial_schema.sql
-- Description: Create initial schema with users, players, sets, and cards tables
-- Version: 1

CREATE TABLE IF NOT EXISTS users (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  username TEXT UNIQUE NOT NULL,
  email TEXT UNIQUE NOT NULL,
  password TEXT NOT NULL,
  created_at DATETIME DEFAULT CURRENT_TIMESTAMP
);

CREATE TABLE IF NOT EXISTS players (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  name TEXT NOT NULL,
  number INTEGER NOT NULL,
  team TEXT NOT NULL,
  batting_average REAL NOT NULL,
  on_base_percentage REAL NOT NULL,
  slugging_percentage REAL NOT NULL,
  era REAL,              -- NULL for batters, set for pitchers / two-way players
  -- Display-only pitching "flavor" stats (NULL for position players).
  -- Only era feeds the simulation. The rest appear on the card back for flavor.
  wins INTEGER,
  losses INTEGER,
  strikeouts INTEGER,
  whip REAL,
  innings_pitched REAL
);

CREATE TABLE IF NOT EXISTS sets (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  name TEXT UNIQUE NOT NULL,
  created_at DATETIME DEFAULT CURRENT_TIMESTAMP
);

CREATE TABLE IF NOT EXISTS cards (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  number TEXT NOT NULL,
  player_id INTEGER REFERENCES players(id),
  set_id INTEGER REFERENCES sets(id),
  user_id INTEGER REFERENCES users(id),
  team TEXT NOT NULL,
  card_class TEXT NOT NULL CHECK (card_class IN ('BASE', 'INSERT', 'PARALLEL')),
  special TEXT CHECK (special IN ('AUTOGRAPH', 'SERIAL')),
  created_at DATETIME DEFAULT CURRENT_TIMESTAMP
);

CREATE INDEX IF NOT EXISTS idx_cards_user_id ON cards(user_id);

-- Seed the base card set.
INSERT INTO sets (name) VALUES ('1960 Classic Series');

-- Seed the player roster. Position players (era IS NULL) followed by pitchers.
-- This is the source of truth for the league. The app no longer seeds in Haskell.
INSERT INTO players (name, number, team, batting_average, on_base_percentage, slugging_percentage, era, wins, losses, strikeouts, whip, innings_pitched) VALUES
  ('Mike Trout', 27, 'Angels', 0.301, 0.418, 0.587, NULL, NULL, NULL, NULL, NULL, NULL),
  ('Mookie Betts', 50, 'Dodgers', 0.307, 0.392, 0.579, NULL, NULL, NULL, NULL, NULL, NULL),
  ('Ronald Acuna Jr.', 13, 'Braves', 0.337, 0.416, 0.596, NULL, NULL, NULL, NULL, NULL, NULL),
  ('Juan Soto', 22, 'Padres', 0.275, 0.410, 0.519, NULL, NULL, NULL, NULL, NULL, NULL),
  ('Aaron Judge', 99, 'Yankees', 0.267, 0.373, 0.648, NULL, NULL, NULL, NULL, NULL, NULL),
  ('Shohei Ohtani', 17, 'Angels', 0.304, 0.412, 0.654, NULL, NULL, NULL, NULL, NULL, NULL),
  ('Trea Turner', 6, 'Phillies', 0.298, 0.358, 0.466, NULL, NULL, NULL, NULL, NULL, NULL),
  ('Vladimir Guerrero Jr.', 27, 'Blue Jays', 0.281, 0.362, 0.480, NULL, NULL, NULL, NULL, NULL, NULL),
  ('Fernando Tatis Jr.', 23, 'Padres', 0.257, 0.341, 0.540, NULL, NULL, NULL, NULL, NULL, NULL),
  ('Francisco Lindor', 12, 'Mets', 0.270, 0.354, 0.449, NULL, NULL, NULL, NULL, NULL, NULL),
  ('Manny Machado', 13, 'Padres', 0.278, 0.356, 0.471, NULL, NULL, NULL, NULL, NULL, NULL),
  ('Jose Altuve', 27, 'Astros', 0.288, 0.354, 0.476, NULL, NULL, NULL, NULL, NULL, NULL),
  ('Freddie Freeman', 5, 'Dodgers', 0.331, 0.410, 0.567, NULL, NULL, NULL, NULL, NULL, NULL),
  ('Pete Alonso', 20, 'Mets', 0.271, 0.352, 0.547, NULL, NULL, NULL, NULL, NULL, NULL),
  ('Bo Bichette', 11, 'Blue Jays', 0.306, 0.349, 0.516, NULL, NULL, NULL, NULL, NULL, NULL),
  ('Corey Seager', 5, 'Rangers', 0.290, 0.352, 0.521, NULL, NULL, NULL, NULL, NULL, NULL),
  ('Kyle Tucker', 30, 'Astros', 0.284, 0.362, 0.537, NULL, NULL, NULL, NULL, NULL, NULL),
  ('Jazz Chisholm Jr.', 2, 'Marlins', 0.254, 0.327, 0.535, NULL, NULL, NULL, NULL, NULL, NULL),
  ('Gerrit Cole', 45, 'Yankees', 0.113, 0.147, 0.145, 2.84, 15, 4, 222, 1.06, 209.0),
  ('Sandy Alcantara', 22, 'Marlins', 0.107, 0.138, 0.134, 2.28, 14, 9, 207, 1.00, 228.2),
  ('Spencer Strider', 99, 'Braves', 0.094, 0.121, 0.118, 3.86, 20, 5, 281, 1.09, 186.2),
  ('Corbin Burnes', 39, 'Orioles', 0.121, 0.155, 0.160, 3.39, 15, 9, 200, 1.13, 194.1);

-- 1 indexed because user_version defaults to 0, which would be a blank
-- database.
PRAGMA user_version = 1;
