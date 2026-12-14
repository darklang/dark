-- What a value's kept result cost (`LibDB.RuntimeTypes.Value.keep`): the interpreter steps it took
-- to evaluate, and the bytes it takes written out as a literal. Local like `rt_dval`: `dark compile`
-- reads them to decide whether a value goes into a binary.
ALTER TABLE package_values ADD COLUMN eval_steps INTEGER;
ALTER TABLE package_values ADD COLUMN literal_size INTEGER;
