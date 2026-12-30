"""Run with python3 -B -m unittest test_study. No inference or data files."""

from unittest import TestCase
from verify_study import check_split, check_bindings, check_usage


class StudyTest(TestCase):
    def test_duplicate_observations_preserved(self):
        sample = ["a", "a", "b", "b", "c", "d", "e", "f"]
        check_split(sample, sample[1:], sample[1:])
        with self.assertRaises(AssertionError):
            check_split(sample, sample[:-1], sample[:-1])
        with self.assertRaises(AssertionError):
            check_split(sample, sample[::-1], sample[1:])
        with self.assertRaises(AssertionError):
            check_split(sample, sample[:-1], sample[1:-1] + ["invented"])

    def test_blind_keys_cannot_duplicate_a_successful_arm(self):
        job = dict(key="model", name="case", batch=1, arms=["cli", "isolated"])
        keys = [dict(job=job, arm=k) for k in job["arms"]]
        check_bindings([job], keys[::-1])
        with self.assertRaises(AssertionError):
            check_bindings([job], [keys[0], keys[0]])
        with self.assertRaises(AssertionError):
            check_bindings([job], keys[:1])

    def test_usage_cannot_disguise_a_missing_bill(self):
        loss = dict(role="worker", error_class="timeout")
        ok = dict(role="worker", returned_model="workbuddy/version1", prompt=3, output=6, tokens=9)
        check_usage([loss, ok], "workbuddy", "version1", [], "cli", 2)
        for bad in (
            dict(ok, tokens=8),
            dict(ok, returned_model="other/version1"),
            dict(ok, role="review"),
            dict(role="worker"),
        ):
            with self.assertRaises(AssertionError):
                check_usage([bad], "workbuddy", "version1", [], "cli", 2)
        with self.assertRaises(AssertionError):
            check_usage([loss, ok], "workbuddy", "version1", [], "cli", 1)


class WorkshopTest(TestCase):
    def test_filter_is_held_fixed_across_omissions(self):
        import numpy as np
        from workshop.questions import matrix

        z = np.array([[1] * 4 + [0] * 4, [1] * 8, [0] * 4 + [2] * 4], float)
        self.assertEqual(matrix("filtering", z), [[i, 3, 100 / 3] for i in range(1, 9)])
        self.assertEqual(matrix("concentration", z)[0], [1, 2, 50])
        self.assertEqual(matrix("influence", z)[0], [1, 1, 0])

    def test_collisions_across_classes_and_gene_weighting(self):
        from workshop.questions import mapping_answers

        records = [dict(gene=i, group=1, entrez=str(i)) for i in range(1000)]
        records[-1]["entrez"] = "NA"
        records.append(dict(gene=2000, group=2, entrez="1"))
        self.assertEqual(mapping_answers("identifier", records), [[1, 1000, 0.2]])
        mapping = [dict(gene=i, group=1, symbol=i, annotation=i) for i in range(1000)]
        mapping.extend([dict(gene=1, group=1, symbol=2000, annotation=1)] * 50)
        self.assertEqual(mapping_answers("discordance", mapping), [[1, 1000, 0.1]])
        self.assertAlmostEqual(mapping_answers("join", mapping)[0][2], 100 * 100 / 1050)
