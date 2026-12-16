-- Secrets are package content: a name and a key, never the value, which each machine keeps in
-- its own vault (`LibExecution.HostSecrets`). Stored as source only; code
-- that names one gets its handle (`DSecret`).
CREATE TABLE IF NOT EXISTS package_secrets (
  hash TEXT PRIMARY KEY,
  pt_def BLOB NOT NULL,
  created_at TEXT NOT NULL DEFAULT (datetime('now')),
  description TEXT NOT NULL DEFAULT ''
);
