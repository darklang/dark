-- What made each build `dark compile` keeps (`Darklang.Compiler.Builds`): its full key, the
-- compiler, this dark, and what it was built from, as text the store does not read. By the
-- build's file name in the build cache, which starts with its key.
--
-- A cache about this machine's files: survives a purge, and is not part of a seed.
CREATE TABLE IF NOT EXISTS compiled_builds (
  build_name TEXT PRIMARY KEY,
  about TEXT NOT NULL
);
