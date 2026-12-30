-- Migration: 004_generated_players.sql
-- Description: Remove the real players seeded by 001, every player is generated
-- Version: 4

CREATE TEMP TABLE seeded_players AS
SELECT id FROM players WHERE name IN (
  'Mike Trout',
  'Mookie Betts',
  'Ronald Acuna Jr.',
  'Juan Soto',
  'Aaron Judge',
  'Shohei Ohtani',
  'Trea Turner',
  'Vladimir Guerrero Jr.',
  'Fernando Tatis Jr.',
  'Francisco Lindor',
  'Manny Machado',
  'Jose Altuve',
  'Freddie Freeman',
  'Pete Alonso',
  'Bo Bichette',
  'Corey Seager',
  'Kyle Tucker',
  'Jazz Chisholm Jr.',
  'Gerrit Cole',
  'Sandy Alcantara',
  'Spencer Strider',
  'Corbin Burnes'
);

DELETE FROM teams WHERE player_id IN (SELECT id FROM seeded_players);
DELETE FROM cards WHERE player_id IN (SELECT id FROM seeded_players);
DELETE FROM players WHERE id IN (SELECT id FROM seeded_players);
DROP TABLE seeded_players;

PRAGMA user_version = 4;
