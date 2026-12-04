#!/usr/bin/env python3
"""Reading the file `dark profile` writes. Shared by fnprofile, probe and view-telemetry.py.

The file is JSON lines: a "run" line, then one "slice" line per stretch between waits for input
(backend/src/Cli/Profile.fs has the fields).

    python3 scripts/perf/_profile.py totals <profile.jsonl>   prints "<allocBytes> <instructions>"
"""
import glob
import json
import os
import sys

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))


def load(path):
    """(run, slices) from a profile file."""
    run, slices = None, []
    with open(path) as f:
        for line in f:
            r = json.loads(line)
            if r["kind"] == "run":
                run = r
            elif r["kind"] == "slice":
                slices.append(r)
    return run, slices


def latest():
    """The newest profile in this tree's rundir, or None."""
    found = glob.glob(os.path.join(ROOT, "rundir", "profiles", "*.jsonl"))
    return max(found, key=os.path.getmtime) if found else None


def path_in(stderr):
    """The profile path from a `dark profile` run's stderr: the summary's first line."""
    for line in stderr.splitlines():
        if line.startswith("profile  "):
            return line[len("profile  "):].strip()
    return None


def totals(slices):
    """Bytes allocated and VM instructions over every slice."""
    return sum(s["allocBytes"] for s in slices), sum(s["instructions"] for s in slices)


def fns(slices):
    """{fn: {"kind", "calls", "ns"}} summed over the slices."""
    out = {}
    for s in slices:
        for f in s["fns"]:
            row = out.setdefault(f["fn"], {"kind": f["kind"], "calls": 0, "ns": 0})
            row["calls"] += f["calls"]
            row["ns"] += f["ns"]
    return out


if __name__ == "__main__":
    if len(sys.argv) == 3 and sys.argv[1] == "totals":
        print(*totals(load(sys.argv[2])[1]))
    else:
        sys.exit(__doc__)
