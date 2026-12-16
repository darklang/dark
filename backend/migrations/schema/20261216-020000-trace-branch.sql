-- The branch a run ran on: the one its names resolved against. Kept when a resume runs it
-- elsewhere, so a view can say where it was recorded.
ALTER TABLE traces ADD COLUMN branch_id TEXT;
