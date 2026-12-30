"""Offline checks for three-arm studies. No account or input corpus required."""

import unittest
from verify_study import check_bindings, check_usage


class PaperTest(unittest.TestCase):
    def test_an_entire_third_arm_cannot_disappear(self):
        job = dict(batch=1, name="question", key="model", arms=["cli", "claude", "isolated"])
        rows = [dict(job=job, arm=k) for k in job["arms"]]
        check_bindings([job], rows[::-1], triplets=True)
        for missing in range(3):
            with self.assertRaises(AssertionError):
                check_bindings([job], rows[:missing] + rows[missing + 1 :], triplets=True)
        job["arms"].remove("claude")
        with self.assertRaises(AssertionError):
            check_bindings([job], [rows[0], rows[2]], triplets=True)

    def test_cli_cannot_use_reviewers_or_host_tools(self):
        call = dict(
            role="worker",
            prompt=12,
            output=9,
            tokens=21,
            requested="workbuddy/m",
            returned_model="workbuddy/m",
            tools=["mcp__bench__terminal"],
        )

        def check(row):
            check_usage([row], "workbuddy", "m", ["m"], "claude", 12)

        check(call)
        for altered in (
            dict(requested="workbuddy/other"),
            dict(role="review"),
            dict(tools=["Bash"]),
            dict(tokens=9),
        ):
            with self.assertRaises(AssertionError):
                check(dict(call, **altered))

    def test_billing_uses_cache_and_rejects_a_wrong_route(self):
        from claude_trial import observe

        item = dict(requested="workbuddy/m", tokens=None)
        counter = {}
        start = dict(
            type="message_start",
            message=dict(
                model="workbuddy/m",
                usage=dict(
                    input_tokens=3,
                    cache_read_input_tokens=5,
                    cache_creation_input_tokens=7,
                    output_tokens=0,
                ),
            ),
        )
        observe(item, counter, start)
        self.assertIsNone(item["tokens"])
        observe(
            item,
            counter,
            dict(
                type="message_delta",
                delta=dict(stop_reason="end_turn"),
                usage=dict(output_tokens=4),
            ),
        )
        self.assertEqual(
            (item["prompt"], item["output"], item["tokens"], item["reason"]), (15, 4, 19, "stop")
        )
        start["message"]["model"] = "other/m"
        with self.assertRaises(ValueError):
            observe(item, {}, start)

    def test_reversed_order_and_omissions(self):
        from papers.design import schedule
        from collections import Counter

        waves = list(schedule().values())
        self.assertEqual(len(waves), 10)
        for a, b in zip(waves[:5], waves[5:]):
            self.assertEqual(len(a), 4)
            for x, y in zip(a, b):
                self.assertEqual(
                    (x["name"], x["key"], x["arms"]), (y["name"], y["key"], y["arms"][::-1])
                )
                self.assertCountEqual(x["arms"], ["cli", "claude", "isolated"])
        routes = Counter(x["key"] for wave in waves for x in wave)
        self.assertEqual(sorted(routes.values()), 16 * [2] + 2 * [4])

    def test_row_identity_ties_and_small_groups(self):
        from papers.questions import oracle

        def data(**columns):
            return [
                dict({"group": 1, "term": i}, **dict(zip(columns, r)))
                for i, r in enumerate(zip(*columns.values()))
            ]

        self.assertEqual(oracle("reuse", data(genes=["1|2", "1|2|2", "3"])), [[1, 3, 100 / 3]])
        self.assertEqual(oracle("symmetry", data(nes=[-1, 1])), [[1, 1, 50]])
        self.assertEqual(
            oracle(
                "periods", data(nominal_bound=[1, 1, 1, 2], below=[0, 1, 0, 0], fdr=[2, 1, 2, 3])
            ),
            [[1, 4, 0]],
        )
        rec = data(group=[1, 1, 1, 1, 2, 2], term=[10, 11, 12, 13, 10, 10], hits=[1, 2, 3, 4, 5, 6])
        self.assertEqual(oracle("turnover", rec), [[1, 4, 10]])
        self.assertEqual(oracle("leading", data(genes=["1|2|2", "2"], size=[2, 4])), [[1, 2, 50]])
