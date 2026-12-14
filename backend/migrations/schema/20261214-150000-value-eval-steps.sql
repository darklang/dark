-- The interpreter steps a value's kept result took to evaluate (`LibDB.RuntimeTypes.Value.keep`).
-- Local like `rt_dval`: `dark compile` reads it to decide whether a value goes into a binary.
ALTER TABLE package_values ADD COLUMN eval_steps INTEGER;
