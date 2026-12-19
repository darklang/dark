#!/usr/bin/env python3
"""scripts/compiler/compilability: its counts, and the comparison with main's result."""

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


class Against(unittest.TestCase):
    def test_same_as_main_passes(self):
        ok, _ = c.against(MAIN, c.rows(MAIN))
        self.assertTrue(ok)

    def test_a_stdlib_fn_that_stops_compiling_fails_and_is_named(self):
        r = report(("Darklang.Stdlib.List.map", ["Builtin.pmGet"]))
        ok, lines = c.against(r, c.rows(MAIN))
        self.assertFalse(ok)
        self.assertIn("  Darklang.Stdlib.List.map reaches Builtin.pmGet", lines)

    def test_more_compiling_passes(self):
        r = report(("Darklang.Stdlib.List.map", []), ("Darklang.Stdlib.File.read", []))
        ok, lines = c.against(r, c.rows(MAIN))
        self.assertTrue(ok)
        self.assertIn("compile now, not on main: 1", lines)

    def test_new_and_unwatched_fns_do_not_fail(self):
        r = report(("Darklang.Stdlib.String.new", ["Builtin.pmGet"]),
                   ("Darklang.Cli.other", ["Builtin.pmGet"]))
        ok, _ = c.against(r, c.rows(report(("Darklang.Cli.other", []))))
        self.assertTrue(ok)


class EndToEnd(unittest.TestCase):
    """Through a stand-in dark that prints a report and exits 1, as dark does when some fns fail."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        d = self.tmp.name
        self.dir = d
        with open(os.path.join(d, "report.json"), "w") as f:
            json.dump(MAIN, f)
        self.cli = os.path.join(d, "dark")
        with open(self.cli, "w") as f:
            f.write(f"#!/bin/sh\n[ \"$*\" = 'compile --check --json' ] || exit 9\n"
                    f"cat {d}/report.json\nexit 1\n")
        os.chmod(self.cli, 0o755)

    def run_script(self, *args):
        return subprocess.run([SCRIPT, "--cli", self.cli, *args],
                              capture_output=True, text=True, stdin=subprocess.DEVNULL)

    def test_write_then_compare(self):
        main, now = os.path.join(self.dir, "main"), os.path.join(self.dir, "now")
        alone = self.run_script("--write", main, "--against", os.path.join(self.dir, "none"))
        self.assertEqual(alone.returncode, 0)
        self.assertIn("no result from main", alone.stdout)
        self.assertEqual(self.run_script("--write", now, "--against", main).returncode, 0)
        with open(os.path.join(main, "compilability.tsv"), "a") as f:
            f.write("Darklang.Stdlib.Gone.fn\t\n")
        with open(os.path.join(main, "compilability.tsv")) as f:
            text = f.read().replace("Darklang.Stdlib.File.read\tBuiltin.fileRead", "Darklang.Stdlib.File.read\t")
        with open(os.path.join(main, "compilability.tsv"), "w") as f:
            f.write(text)
        failed = self.run_script("--write", now, "--against", main)
        self.assertEqual(failed.returncode, 1)
        self.assertIn("Darklang.Stdlib.File.read reaches Builtin.fileRead", failed.stdout)

    def test_json_and_table(self):
        self.assertEqual(json.loads(self.run_script("--json").stdout)["all"], {"fns": 5, "compiles": 1})
        self.assertIn("every fn", self.run_script().stdout)


if __name__ == "__main__":
    unittest.main()
