import unittest
from pathlib import Path
from unittest.mock import patch

from compare import PAIRS, measure, verdict


class ComparisonTests(unittest.TestCase):
    @patch("compare.subprocess.check_output")
    def test_optional_tail_latency_excludes_warmup_and_session(self, output):
        window = "rounds/s: 100\nallocated bytes/round: 200\np99: 10 us\n"
        for tail in (False, True):
            output.return_value = "".join(
                window + (f"p99.9: {n} us\n" if tail else "")
                for n in (999, 20, 21, 22, 23)
            ) + "whole session latency:\np99: 10 us\noutputs verified"
            result = measure(Path("typing"), "Dance", 20000, 2)
            self.assertEqual(result.get("p999_us"), 21.5 if tail else None)

    def test_a_single_outlier_does_not_fail_a_run(self):
        pairs = [(100, 100)] * (PAIRS - 1) + [(100, 1)]
        self.assertEqual(verdict("rounds/s", pairs)[0], "pass")

    def test_consistent_slowdown_or_allocation_increase_fails(self):
        self.assertEqual(verdict("rounds/s", [(100, 90)] * PAIRS)[0], "regression")
        self.assertEqual(verdict("bytes/round", [(100, 103)] * PAIRS)[0], "regression")

    def test_a_large_but_inconsistent_change_needs_another_run(self):
        pairs = [(100, 80)] * (PAIRS - 1) + [(100, 101)]
        self.assertEqual(verdict("rounds/s", pairs)[0], "inconclusive")

    def test_latency_floor_accounts_for_timer_resolution(self):
        self.assertEqual(verdict("p99_us", [(5, 6)] * PAIRS)[0], "pass")
        self.assertEqual(verdict("p99_us", [(5, 10)] * PAIRS)[0], "regression")

    def test_noise_can_hide_behind_a_favorable_median(self):
        pairs = [(100, n) for n in (60, 70, 80, 90, 110, 120, 130, 140, 150)]
        self.assertEqual(verdict("rounds/s", pairs)[0], "inconclusive")
