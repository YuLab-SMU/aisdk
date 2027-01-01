"""Registration and process checks for the Flash-only paper study."""

import unittest
from collections import Counter

from logic.design import MODELS, schedule
from logic.questions import TASKS, SCORE, PROBE
from logic.sources import CASES


class LogicStudy(unittest.TestCase):
    def test_schedule(self):
        waves = schedule()
        first, second = [j for b in waves.values() for j in b][:20], [
            j for b in waves.values() for j in b][20:]
        self.assertEqual(len(first), 20)
        self.assertEqual(len(second), 20)
        self.assertEqual(Counter(j["key"] for j in first), {k: 4 for k in MODELS})
        self.assertTrue(all(m.endswith("-flash") and m == v for m, v in MODELS.items()))
        for a, b in zip(first, second):
            self.assertEqual((a["name"], a["key"]), (b["name"], b["key"]))
            self.assertEqual(a["arms"], b["arms"][::-1])
            self.assertCountEqual(a["arms"], ["isolated", "cli", "claude"])
        self.assertEqual(len({frozenset(j["key"] for j in first if j["name"] == k)
                              for k in TASKS}), 10)

    def test_every_article_has_its_own_oracle_and_perturbation(self):
        self.assertEqual(len({v[0] for v in CASES.values()}), 10)
        for items in (PROBE, SCORE, CASES):
            self.assertEqual(set(items), set(TASKS))
        self.assertEqual(len(set(PROBE.values())), 10)
        self.assertEqual(len(set(SCORE.values())), 10)
