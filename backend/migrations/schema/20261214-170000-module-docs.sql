-- What a doc row's name is: an item's kind, or 'module'. A module's row has its own path and an
-- empty name, so a module can say something about itself.
ALTER TABLE location_docs ADD COLUMN item_kind TEXT NOT NULL DEFAULT '';
