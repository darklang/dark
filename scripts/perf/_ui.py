#!/usr/bin/env python3
"""The interactive CLI's first frame and its keys. Part of `scripts/perf/gate`.

    python3 scripts/perf/_ui.py <exe> <keys> <out.json>

Runs workloads/ui/workspace.dark in the current HOME's store with telemetry on, which totals the
VM instructions of every VM in the process at exit, the bytes it allocated, and the SQL statements
it ran. All three repeat run to run, so they are what the gate budgets; wall time is reported beside
them and gates nothing. Instructions alone would miss most of a keypress: it spends most of its time
in builtins (the store, rendering), which run no VM instructions but do allocate and query.

  firstFrame  the run at 0: process start, the store, the script, and the workspace's first frame
              built and painted to a string
  the keys    each the runs at 1 and 1+keys, differenced and divided by keys: one key handled,
              the next frame built and diffed, with startup and the setup cancelled out.
              Which keys is `KEYS` below; workspace.dark says what each one presses.
"""
import json
import os
import re
import subprocess
import sys
import time

from _rusage import failed_run

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
# PERF_WORKLOADS: another copy of workloads/, which measure-release points at a release's own.
_WORKLOADS = os.environ.get("PERF_WORKLOADS") or os.path.join(ROOT, "scripts", "perf", "workloads")
# Releases from before the workbench was removed ship ui/workbench.dark, which measures the workbench.
WORKLOAD = next(p for p in (os.path.join(_WORKLOADS, "ui", "workspace.dark"),
                            os.path.join(_WORKLOADS, "ui", "workbench.dark"))
                if os.path.exists(p) or p.endswith("workbench.dark"))
KEYS = ["keypress", "keyWalk", "moduleKey", "typeKey", "panelKey", "reviewKey"]


def run(exe, iters, workload="keypress"):
    """({instructions, allocated, sql}, wall ms, output) for one run at PERF_ITERS=iters."""
    telemetry = os.path.join(os.environ["HOME"], ".darklang", "logs", "telemetry.jsonl")
    if os.path.exists(telemetry):
        os.remove(telemetry)
    env = dict(os.environ, PERF_ITERS=str(iters), PERF_UI=workload)
    t0 = time.monotonic()
    proc = subprocess.run([exe, "--telemetry", "--no-trace", "run", WORKLOAD], env=env, cwd=ROOT,
                          stdin=subprocess.DEVNULL, capture_output=True, text=True)
    ms = (time.monotonic() - t0) * 1000
    out = proc.stdout + proc.stderr
    if proc.returncode != 0 or not re.search(r"first frame|keys=", out) or failed_run(out):
        print(out[-2000:])
        sys.exit(f"perf/gate: {os.path.basename(WORKLOAD)} {workload} at {iters} failed; its numbers would mean nothing")
    # Every `sql.` counter is statements, each path under its own name; `sql.total` is a timer.
    got = {"sql": 0}
    with open(telemetry) as f:
        for line in f:
            try:
                record = json.loads(line)
            except json.JSONDecodeError:
                continue
            if record.get("event") == "vm.stats":
                got["instructions"] = int(record["ctx"]["instructions"])
            elif record.get("event") == "gc.stats":
                got["allocated"] = int(record["ctx"]["totalAllocatedBytes"])
            elif record.get("event", "").startswith("sql.") and "count" in record.get("ctx", {}):
                got["sql"] += int(record["ctx"]["count"])
    if len(got) != 3:
        sys.exit(f"perf/gate: no vm.stats or gc.stats in {telemetry}")
    return got, ms, out


def main():
    if len(sys.argv) != 4:
        sys.exit("usage: _ui.py <exe> <keys> <out.json>")
    exe, keys, out_path = sys.argv[1], int(sys.argv[2]), sys.argv[3]
    # The workload runs as a guest script, so it needs what the real `dark` has as trusted CLI
    # code: the workspace calls `native` builtins once a key is pressed, and an item's page reads its runs.
    for rule in (["env", "read", "PERF_ITERS"], ["env", "read", "PERF_UI"], ["native"], ["trace-read"]):
        subprocess.run([exe, "permissions", "allow", *rule],
                       stdin=subprocess.DEVNULL, capture_output=True)
    # An older release's ui workload has fewer keys, and would run keypress under any name it lacks.
    source = open(WORKLOAD).read()
    keys_run = [k for k in KEYS if f'"{k}"' in source]
    first, first_ms, _ = run(exe, 0)
    got = {"firstFrame": dict(first, ms=round(first_ms))}
    elapsed = lambda out: int(re.search(r"elapsed_ms=(\d+)", out).group(1))
    for workload in keys_run:
        # The first run of a workload evaluates and stores the vals it reaches, which later runs
        # only read, so it would make the difference below depend on run order.
        run(exe, 1, workload)
        one, _, one_out = run(exe, 1, workload)
        many, _, many_out = run(exe, 1 + keys, workload)
        got[workload] = {k: (many[k] - one[k]) // keys for k in many}
        got[workload]["ms"] = round((elapsed(many_out) - elapsed(one_out)) / keys)
    with open(out_path, "w") as f:
        json.dump(got, f)


if __name__ == "__main__":
    main()
