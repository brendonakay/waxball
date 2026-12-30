-- Migration: 005_card_numbers.sql
-- Description: Number each card within its set, in creation order
-- Version: 5

UPDATE cards SET number = (
  SELECT n FROM (
    SELECT id, ROW_NUMBER() OVER (PARTITION BY set_id ORDER BY id) AS n FROM cards
  ) numbered WHERE numbered.id = cards.id
);

PRAGMA user_version = 5;
