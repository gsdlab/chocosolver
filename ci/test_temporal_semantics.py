"""Regression checks for the semantic oracle's failure handling and translation."""
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

import temporal_semantics as temporal


class OracleTest(unittest.TestCase):
    def test_verdict_requires_one_complete_result(self):
        self.assertTrue(temporal.verdict('banner\n-- specification (p <-> p)  is true\n'))
        self.assertFalse(temporal.verdict('-- specification (p <-> !p)  is false\n'))
        for output in ('', 'is true', '-- specification p is unknown',
                       '-- specification p is true\n-- specification q is false',
                       '-- specification p is true eventually'):
            with self.subTest(output=output), self.assertRaises(RuntimeError):
                temporal.verdict(output)

    def test_core_translation_preserves_past_and_weak_until(self):
        output = '//# OPTIONS --core\nassert [((some p) W (no r)) && (previous (some q))]\n'
        formula = temporal.core_formula(output)
        self.assertIn('!r', formula)
        self.assertIn(' V ', formula)
        self.assertIn('Y', formula)
        self.assertIn('q', formula)
        for output in ('assert [(some p)]\nassert [(some q)]', 'assert [some unknown]',
                       'assert [(some p) nonsense]', 'assert [((some p)]'):
            with self.subTest(output=output), self.assertRaises((ValueError, IndexError)):
                temporal.core_formula(output)

    def test_alloy_abstraction_keeps_the_parent_guard(self):
        prefix = 'assert assertAt_5_14 { all self_ : ctx | always (self_ in alive_ctx implies ('
        formula = ('some self_.(@p_ctx :> alive_p) since '
                   '(some self_.(@p_ctx :> alive_p) and (some alive_a))')
        self.assertEqual('p S ( p & ( a ) )', temporal.past_formula(prefix + formula + ')) }'))
        self.assertEqual("! Y ( p & ! ( ! ( ! a ) ) )", temporal.past_formula(
            prefix + "not before (some self_.(@p_ctx :> alive_p) and not (!(no alive_a))))) }"))
        # Do not silently abstract unsupported relations to a proposition.
        with self.assertRaises(ValueError):
            temporal.past_formula(prefix + 'some alive_other)) }')
        with self.assertRaises(ValueError):
            temporal.past_formula(prefix.replace('alive_ctx', 'alive_p') + formula + ')) }')

    def test_nonzero_tool_result_and_timeout_fail(self):
        with self.assertRaises(RuntimeError):
            temporal.run([sys.executable, '-c', 'print("is true"); raise SystemExit(1)'], 5)
        with self.assertRaises(subprocess.TimeoutExpired):
            temporal.run([sys.executable, '-c', 'import time; time.sleep(10)'], 0.05)

    def test_negative_control_cannot_pass_an_always_true_solver(self):
        with tempfile.TemporaryDirectory() as directory:
            suite = temporal.Suite(Path('compiler.jar'), 'java', 'nuXmv', Path(directory), 5)
            with patch.object(temporal, 'run', return_value='-- specification p is true\n'):
                self.assertFalse(suite.check('negative', 'p', '!p', expected=False))
            self.assertFalse(suite.results[-1]['passed'])
            with patch.object(temporal, 'run', return_value='-- specification p is false\n'):
                with self.assertRaises(RuntimeError):
                    suite.check('no_trace', 'p', '!p', expected=False)


if __name__ == '__main__':
    unittest.main()
