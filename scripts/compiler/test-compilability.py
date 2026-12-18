#!/usr/bin/env python3
"""scripts/compiler/compilability: its counts, and the check against the baseline."""

import importlib.machinery
import importlib.util
import json
import os
import subprocess
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
SCRIPT = os.path.join(HERE, "compilability")
loader = importlib.machinery.SourceFileLoader("compilability", SCRIPT)
spec = importlib.util.spec_from_loader("compilability", loader)
c = importlib.util.module_from_spec(spec)
loader.exec_module(c)


def report(*rows):
    return {"rows": [{"name": n, "blockers": b} for n, b in rows]}


MAIN = report(
    ("Darklang.Stdlib.List.map", []),
    ("Darklang.Stdlib.File.read", ["Builtin.fileRead"]),
    ("Darklang.Stdlib.List.Tests.map", ["Builtin.testCounter"]),
    ("Darklang.LanguageTools.Parser.parse", ["Builtin.parse"]),
    ("Darklang.Cli.main", ["Builtin.pmFind", "Builtin.scmCurrentBranch"]),
)
BASELINE = ["Darklang.LanguageTools.Parser.parse", "Darklang.Stdlib.File.read"]


class Counts(unittest.TestCase):
    def test_namespaces_and_tests(self):
        self.assertEqual(c.namespace("Darklang.Stdlib.List.map"), "Stdlib")
        self.assertEqual(c.namespace("Darklang.Stdlib.List.Tests.map"), "Tests")
        self.assertEqual(c.namespace("Me.thing"), "Me")

    def test_counts(self):
        got = c.counts(MAIN)
        self.assertEqual(got["all"], {"fns": 5, "compiles": 1})
        self.assertEqual(got["Stdlib"], {"fns": 2, "compiles": 1})
        self.assertEqual(got["Tests"], {"fns": 1, "compiles": 0})
        self.assertEqual(got["Cli"], {"fns": 1, "compiles": 0})

    def test_failing_names_only_watched_namespaces(self):
        self.assertEqual(c.failing(MAIN), BASELINE)


class Check(unittest.TestCase):
    def test_same_as_baseline_passes(self):
        ok, _ = c.check(MAIN, BASELINE)
        self.assertTrue(ok)

    def test_a_stdlib_fn_that_stops_compiling_fails_and_is_named(self):
        r = report(*[(row["name"], row["blockers"]) for row in MAIN["rows"]],
                   ("Darklang.Stdlib.String.new", ["Builtin.pmGet"]))
        ok, lines = c.check(r, BASELINE)
        self.assertFalse(ok)
        self.assertIn("  Darklang.Stdlib.String.new reaches Builtin.pmGet", lines)

    def test_more_compiling_passes_and_leaves_the_baseline_to_the_lock_in(self):
        r = report(("Darklang.Stdlib.File.read", []), ("Darklang.LanguageTools.Parser.parse", ["Builtin.parse"]))
        ok, lines = c.check(r, BASELINE)
        self.assertTrue(ok)
        self.assertTrue(any("--prune" in line for line in lines))

    def test_a_fn_that_starts_compiling_does_not_make_room_for_one_that_stops(self):
        r = report(("Darklang.Stdlib.File.read", []),
                   ("Darklang.Stdlib.String.new", ["Builtin.pmGet"]),
                   ("Darklang.LanguageTools.Parser.parse", ["Builtin.parse"]))
        ok, lines = c.check(r, BASELINE)
        self.assertFalse(ok)
        self.assertIn("  Darklang.Stdlib.String.new reaches Builtin.pmGet", lines)

    def test_a_rename_keeps_the_count_and_passes(self):
        r = report(("Darklang.Stdlib.File.readAll", ["Builtin.fileRead"]),
                   ("Darklang.LanguageTools.Parser.parse", ["Builtin.parse"]))
        ok, lines = c.check(r, BASELINE)
        self.assertTrue(ok)
        self.assertIn("  Darklang.Stdlib.File.readAll reaches Builtin.fileRead", lines)

    def test_a_report_without_the_namespace_fails(self):
        ok, lines = c.check(report(("Darklang.Stdlib.File.read", ["Builtin.fileRead"])), BASELINE)
        self.assertFalse(ok)
        self.assertIn("LanguageTools: the report has no LanguageTools fns at all", lines)

    def test_removing_compiling_fns_passes(self):
        r = report(("Darklang.Stdlib.File.read", ["Builtin.fileRead"]),
                   ("Darklang.LanguageTools.Parser.parse", ["Builtin.parse"]))
        ok, _ = c.check(r, BASELINE)
        self.assertTrue(ok)


class EndToEnd(unittest.TestCase):
    """Through a stand-in dark that prints a report and exits 1, as dark does when some fns fail."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        d = self.tmp.name
        with open(os.path.join(d, "report.json"), "w") as f:
            json.dump(MAIN, f)
        self.cli = os.path.join(d, "dark")
        with open(self.cli, "w") as f:
            f.write(f"#!/bin/sh\n[ \"$*\" = 'compile --check --json' ] || exit 9\n"
                    f"cat {d}/report.json\nexit 1\n")
        os.chmod(self.cli, 0o755)
        self.baseline = os.path.join(d, "baseline.txt")

    def run_script(self, *args):
        return subprocess.run([SCRIPT, "--cli", self.cli, "--baseline", self.baseline, *args],
                              capture_output=True, text=True, stdin=subprocess.DEVNULL)

    def test_update_then_check(self):
        self.assertEqual(self.run_script("--update-baseline").returncode, 0)
        with open(self.baseline) as f:
            self.assertEqual(f.read(), "".join(f"{n}\n" for n in BASELINE))
        self.assertEqual(self.run_script("--check").returncode, 0)
        with open(self.baseline, "w") as f:
            f.write("Darklang.LanguageTools.Parser.parse\n")
        failed = self.run_script("--check")
        self.assertEqual(failed.returncode, 1)
        self.assertIn("Darklang.Stdlib.File.read reaches Builtin.fileRead", failed.stdout)

    def test_prune_drops_what_compiles_and_adds_nothing(self):
        with open(self.baseline, "w") as f:
            f.write("Darklang.Stdlib.Gone.fn\nDarklang.Stdlib.File.read\nDarklang.Stdlib.List.map\n")
        self.assertEqual(self.run_script("--prune").returncode, 0)
        with open(self.baseline) as f:
            self.assertEqual(f.read(), "Darklang.Stdlib.File.read\n")

    def test_json_and_table(self):
        self.assertEqual(json.loads(self.run_script("--json").stdout)["all"], {"fns": 5, "compiles": 1})
        self.assertIn("every fn", self.run_script().stdout)


if __name__ == "__main__":
    unittest.main()
