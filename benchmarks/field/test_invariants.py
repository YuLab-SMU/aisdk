"""Registration and process checks for the sixth (invariants) Flash-only paper study."""

import unittest
from collections import Counter

from invariants.design import MODELS, schedule
from invariants.questions import TASKS, SCORE, PROBE
from invariants.sources import CASES


class InvariantsStudy(unittest.TestCase):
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

    def test_articles_disjoint_from_all_prior_cohorts(self):
        from papers.sources import ids as c1
        from replication.sources import CASES as c2
        from grounding.sources import CASES as c3
        from proof.sources import CASES as c4
        from logic.sources import CASES as c5
        prior = {v[0] for v in c1.values()}
        for cohort in (c2, c3, c4, c5):
            for v in cohort.values():
                prior.add(v[0])
        current = {v[0] for v in CASES.values()}
        self.assertEqual(len(prior), 50)
        self.assertEqual(len(current), 10)
        self.assertFalse(current & prior)
