-- What reviewers said about a branch's items (`dark review walk`): one row per reviewer per item
-- version, so an edit leaves the old verdict on the old hash. Branch data, like its ops and
-- commits, not this install's config: it travels with the branch.
CREATE TABLE IF NOT EXISTS review_verdicts (
  branch_id TEXT NOT NULL,
  item_name TEXT NOT NULL,
  item_hash TEXT NOT NULL,
  reviewer TEXT NOT NULL,
  -- 'yes', 'no' or 'later'
  verdict TEXT NOT NULL,
  note TEXT NOT NULL DEFAULT '',
  created_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%d %H:%M:%f', 'now')),
  PRIMARY KEY (branch_id, item_name, item_hash, reviewer)
);
