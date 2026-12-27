-- Which version of the rules a game is played under (Tafl.Rules.rulesFor).
-- A game is rebuilt by replaying its moves, so its rules must never change.
-- Existing games, and ones from tabs still running the older app, are version 1.
ALTER TABLE games ADD COLUMN IF NOT EXISTS rules_version SMALLINT NOT NULL DEFAULT 1;
