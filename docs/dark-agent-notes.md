# Dark agent: notes for the branch

Working notes for the `dark-agent` branch: results so far and what to try next. How the agent
works is in `agent.md` and `sessions.md`.

## Results

Held-out bench: 14 tasks, hidden checks, Opus 5.5 at high effort unless the row says otherwise.

| run | pass | $ per attempt (mean) | calls (median) |
|---|---|---|---|
| Claude Code, Nov 23 (3×) | 39/44 | 1.06 | 16 |
| dark agent, Nov 23 (3×) | 37/44 | 0.83 | 20 |
| dark agent, Dec 1 (3×) | 39/44 | 0.46 | 13.5 |
| dark agent, Dec 6 (2×) | 25/28 | 0.46 | 14 |
| same, effort medium (2×) | 23/28 | 0.30 | 11.5 |
| same, Sonnet 5.5 (2×) | 18/28 | 0.16 | 10 |
| same, Haiku 5.5 (1–2×) | 11/19 | 0.03 | 15 |

- Every arm, Claude Code included, fails duration-lib's "three or more modules" check. Check
  the grader before treating it as an agent problem.
- Where the money goes: output is 56% (about 60% of it thinking), cache writes 30%, cache
  reads 13%. `define_module` inputs are about a quarter of all output, because the model re-sends
  a whole module to change one function.
- Tried and removed: the signatures of 10 Stdlib modules in the prompt. About 5.5k more tokens
  per call (cache reads +44%), and the same number of lookups.
- Sonnet passed every attempt on 6 of the 14 tasks.

## Next

1. **Edit ops instead of whole modules.** Replace one fn, add one, remove one, without re-sending
   the module. Up to a quarter of output.
2. **Effort per message.** Low for routine turns, high after a failure: aims for effort medium's
   saving (−28% $) without its lost passes.
3. **Easy tasks to Sonnet.** A triage call picks Sonnet or Opus per task.
4. **A Haiku fixer for saves that don't parse.** Saves one Opus turn per parse error. Side
   prompts already pick their model by tier, so this is one more side prompt.
5. **Fewer tools** (23 → about 10): fewer wrong picks.
6. **Keep-tail compaction.** Keep the last ~20k tokens verbatim and summarize the rest. Needs the
   `compact-2026-09-04` beta so Opus's preserved thinking survives. Only matters past 60k.
7. **Session trees.** Each conversation entry has a parent and the commit it was at, so going
   back in the conversation moves the code too.
8. **A time limit on the `dark` tool.** One in-process eval ran 25 minutes; bash has 2.
9. **Should `dark agent` record its runs?** A failed run answers with its values only when traces
   are recorded (`dark traces record on`, or `dark --trace agent`). Recording is off by default.
10. **A model switch is a log entry**, so a session replays across models.

Sandboxing the agent's own process (permission changes become requests) is separate work, on
the `agent-sandbox` branch.

## Measuring

Bench runs spend API credit: agree a budget first, and stop at the first runaway. A forced
compaction test (compaction at 15k) once compacted after every round, ~400 times, for about $42
before it was stopped; that bug is fixed and has a test.
