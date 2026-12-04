#!/usr/bin/env python3
"""
Telemetry viewer for Darklang CLI traces.
Reads telemetry.jsonl and shows a breakdown of where time went.

Usage:
  ./scripts/view-telemetry.py [path/to/telemetry.jsonl] [--profile[=path/to/profile.jsonl]]
  ssh rm2 cat /path/to/telemetry.jsonl | ./scripts/view-telemetry.py -

The per-key interpreter numbers come from a `dark profile` of the same session
(`DARK_TELEMETRY=1 ./scripts/run-cli profile`): --profile reads the newest one in
rundir/profiles, --profile=<path> that one.
"""
import json, sys, os

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import _profile
from collections import defaultdict

def load(path):
    if path == "-":
        return [json.loads(l) for l in sys.stdin if l.strip()]
    with open(path) as f:
        return [json.loads(l) for l in f if l.strip()]

def format_ms(ms):
    if ms < 1: return f"{ms*1000:.0f}us"
    if ms < 1000: return f"{ms:.0f}ms"
    return f"{ms/1000:.2f}s"

def bar(ms, max_ms, width=40):
    if max_ms == 0: return ""
    filled = int(ms / max_ms * width)
    return "█" * filled + "░" * (width - filled)

def show_startup(events):
    """Show F#-level startup phases."""
    phases = [e for e in events if e["event"].startswith("cli.") or e["event"].startswith("seed.")]
    if not phases:
        return
    print("\n╔══════════════════════════════════════════════════════════════╗")
    print("║  STARTUP BREAKDOWN                                         ║")
    print("╚══════════════════════════════════════════════════════════════╝\n")
    max_ms = max((e.get("ms", 0) for e in phases), default=1)
    for e in phases:
        ms = e.get("ms", 0)
        name = e["event"]
        ctx = e.get("ctx", {})
        ctx_str = " ".join(f"{k}={v}" for k, v in ctx.items()) if ctx and ctx != {} else ""
        print(f"  {name:<30s} {format_ms(ms):>8s}  {bar(ms, max_ms, 30)}  {ctx_str}")
    print()

def show_interactive(events):
    """Show per-keystroke interactive loop breakdown."""
    loops = [e for e in events if e["event"] == "loopWork"]
    if not loops:
        return
    print("╔══════════════════════════════════════════════════════════════╗")
    print("║  INTERACTIVE LOOP (per keystroke)                           ║")
    print("╚══════════════════════════════════════════════════════════════╝\n")

    hints = [e for e in events if e["event"] == "completionHint"]
    renders = [e for e in events if e["event"] == "render"]
    pre = [e for e in events if e["event"] == "preInput"]
    updates = [e for e in events if e["event"] == "update"]

    def stats(entries):
        ms_list = [e["ms"] for e in entries]
        if not ms_list: return "n/a"
        return f"min={min(ms_list)} avg={sum(ms_list)//len(ms_list)} max={max(ms_list)} ms"

    print(f"  {'Metric':<25s} {'Stats':}")
    print(f"  {'─'*25} {'─'*40}")
    print(f"  {'completionHint':<25s} {stats(hints)}")
    print(f"  {'render':<25s} {stats(renders)}")
    print(f"  {'preInput (total)':<25s} {stats(pre)}")
    print(f"  {'update':<25s} {stats(updates)}")
    print(f"  {'loopWork':<25s} {stats(loops)}")
    print()


def show_profile(path):
    """Per key, from a `dark profile` of the interactive CLI: the interpreter's work and where the
    time went. The first slice is startup to the first frame, so it is left out of the averages."""
    run, slices = _profile.load(path)
    keys = slices[1:]
    if not keys:
        print(f"  {path}: no keys in this profile")
        return
    n = len(keys)
    avg = lambda field: sum(k[field] for k in keys) // n
    print(f"  Interpreter (avg per key, {n} keys, {path}):")
    print(f"    Wall:         {sum(k['wallMs'] for k in keys) / n:.1f} ms")
    print(f"    Instructions: {avg('instructions'):,}")
    print(f"    Frames:       {avg('frames'):,}")
    print(f"    Builtin calls:{avg('builtinCalls'):,}")
    print(f"    Package calls:{avg('packageCalls'):,}")
    print(f"    Allocated:    {avg('allocBytes'):,} bytes")
    print()
    fns = _profile.fns(keys)
    for kind, title in (("builtin", "builtins"), ("package", "package fns (with callees)")):
        top = sorted(((f, v) for f, v in fns.items() if v["kind"] == kind),
                     key=lambda kv: kv[1]["ns"], reverse=True)[:10]
        print(f"  Top {title} by time per key:")
        for name, v in top:
            print(f"    {name:<50s} {v['ns'] // n // 1000:>7,}us  ({v['calls'] // n:>4}x)")
        print()

def show_commands(events):
    """Show command execution times."""
    cmds = [e for e in events if e["event"] == "commandExec"]
    if not cmds:
        return
    print(f"  Commands executed:")
    for c in cmds:
        print(f"    {c['ctx'].get('cmd', '?'):<20s} {format_ms(c['ms'])}")
    print()

def main():
    args = sys.argv[1:]
    profile = None
    for a in [a for a in args if a == "--profile" or a.startswith("--profile=")]:
        args.remove(a)
        profile = a[len("--profile="):] if "=" in a else _profile.latest()
        if not profile:
            print("No profile found: run `./scripts/run-cli profile` first.")
            sys.exit(1)
    if args:
        path = args[0]
    else:
        candidates = [
            "rundir/logs/telemetry.jsonl",
            os.path.expanduser("~/.darklang/logs/telemetry.jsonl"),
        ]
        path = next((p for p in candidates if os.path.exists(p)), None)
        if not path:
            print("No telemetry file found. Specify path as argument.")
            sys.exit(1)

    events = load(path)
    if not events:
        print("No telemetry events found.")
        sys.exit(0)

    print(f"\n  Telemetry: {path} ({len(events)} events)")
    print(f"  Time range: {events[0].get('wall', '?')} -> {events[-1].get('wall', '?')}")

    show_startup(events)
    show_interactive(events)
    if profile:
        show_profile(profile)
    show_commands(events)

if __name__ == "__main__":
    main()
