-- Every listing asks which secrets a module declares; without this that is a scan of every
-- location. Secrets are few, so the index is small.
CREATE INDEX IF NOT EXISTS idx_locations_secrets
  ON locations(owner, modules, name) WHERE item_type = 'secret' AND live = 1;
