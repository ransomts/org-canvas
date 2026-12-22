"""Tests for the verdicts of mutate.py: when a pass may say it is clean."""
import contextlib
import io
import os
import sys
import tempfile
import unittest
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import mutate  # noqa: E402

SITES = [{"rel": "lisp/a.el", "op": "t->nil", "line": f"(line {n})",
          "lineno": n, "orig": "t", "repl": "nil"} for n in range(40)]
KEYS = [mutate.key_of(s) for s in SITES]


def result(survivors=(), timed_out=()):
    return {"survivor_keys": list(survivors), "timeouts": len(timed_out),
            "timed_out_keys": list(timed_out)}


def check(accepted, res, sites=SITES):
    """Return (exit status, output) of the baseline gate."""
    with tempfile.NamedTemporaryFile("w", suffix=".txt") as fh:
        fh.write("\n".join(accepted))
        fh.flush()
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            return mutate.check_baseline(fh.name, res, sites), out.getvalue()


class Baseline(unittest.TestCase):
    def test_passes_when_the_accepted_survivors_survive(self):
        self.assertEqual(check(KEYS[:10], result(KEYS[:10]))[0], 0)

    def test_fails_on_a_new_survivor(self):
        status, out = check(KEYS[:10], result(KEYS[:11]))
        self.assertEqual(status, 1)
        self.assertIn(KEYS[10], out)

    def test_refuses_a_run_where_everything_timed_out(self):
        self.assertEqual(check(KEYS[:10], result(timed_out=KEYS))[0], 2)

    def test_refuses_a_run_that_misses_the_accepted_survivors(self):
        status, out = check(KEYS[:10], result(KEYS[:4]))
        self.assertEqual(status, 2)
        self.assertIn("only 4 of the 10", out)

    def test_allows_a_few_hung_mutants_and_stale_entries(self):
        res = result(KEYS[:7], timed_out=KEYS[20:24])
        self.assertEqual(check(KEYS[:10], res)[0], 0)

    def test_ignores_accepted_entries_outside_the_run(self):
        self.assertEqual(check(KEYS[:10], result(), SITES[20:])[0], 0)

    def test_a_timed_out_entry_is_not_called_stale(self):
        _, out = check(KEYS[:10], result(KEYS[:9], timed_out=[KEYS[9]]))
        self.assertNotIn("no longer survive", out)


class Preflight(unittest.TestCase):
    def test_problems(self):
        problem = mutate.preflight_problem
        self.assertIsNone(problem("survived", [], 40, 120))
        self.assertIn("did not finish", problem("timeout", [], 120, 120))
        self.assertIn("no result", problem("error", [], 1, 120))
        self.assertIn("a spec name", problem("killed", ["a spec name"], 1, 120))
        self.assertIn("allow at least 150s", problem("survived", [], 100, 120))


class Suite(unittest.TestCase):
    def test_reads_failed_specs_but_not_report_rules(self):
        out = "=" * 60 + "\n1 divergence(s)\n" + "=" * 40 + "\na spec\n"
        self.assertEqual(mutate.parse_failed_specs(out), ["a spec"])

    def test_runs_without_coverage_even_on_ci(self):
        proc = mock.Mock()
        proc.communicate.return_value = ("Ran 3 specs, 0 failed, in 1s.", "")
        with mock.patch.object(mutate.subprocess, "Popen",
                               return_value=proc) as popen:
            self.assertEqual(mutate.run_suite("/", None, 9)[0], "survived")
        self.assertEqual(popen.call_args[0][0], ["eldev", "test", "-u", "off"])


if __name__ == "__main__":
    unittest.main()
