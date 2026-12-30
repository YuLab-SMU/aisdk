"""Offline trace projection must preserve missing usage and isolate text."""
import tempfile
import unittest
from pathlib import Path
from replay import artifact, project, render, audit_rows


class TestReplay(unittest.TestCase):
    def test_interrupted_call_does_not_consume_a_second_budget(self):
        usage = [{"role": "review", "error_class": "timeout", "elapsed": 98},
                 {"role": "review", "tokens": 0, "prompt": 0, "output": 0, "elapsed": 2}]
        phases = {"interrupted_call": 1, "recovery_call": 2}
        events = project(usage, phases)
        self.assertIsNone(events[0]["tokens"])
        self.assertEqual(events[1]["tokens"], 0)
        self.assertEqual([e["stages"] for e in events], [["interrupted"], ["recovery"]])

    def test_no_tool_payload_or_hidden_fields(self):
        event = {"role": "worker", "text": "hidden", "payloads": [123], "reasoning": "sensitive"}
        self.assertFalse(set(project([event], {})[0]) & {"text", "payloads", "reasoning"})

    def test_claim_audit_is_separate_from_hidden_drafts(self):
        verdict = {"id": "s2", "status": "scope", "rows": "2,5", "text": "private draft"}
        rows = audit_rows({"claim_audit": [verdict]})
        self.assertEqual(rows, [{"id": "s2", "status": "scope", "rows": "2,5", "caveat": None}])
        self.assertEqual(audit_rows({}), [])

    def test_literal_model_text(self):
        attack = "</ScRiPt><img src=x onerror=alert(1)>"
        self.assertNotIn(attack, render([attack]))
        self.assertIn(r"\u003c/ScRiPt>", render([attack]))

    def test_no_arbitrary_file_or_missing_picture_placeholder(self):
        with tempfile.TemporaryDirectory() as tmp:
            image = Path(tmp, "a.png")
            self.assertIsNone(artifact(image))
            image.write_text("private")
            with self.assertRaises(ValueError):
                artifact(image)
            link = Path(tmp, "b.png")
            link.symlink_to(image)
            with self.assertRaises(ValueError):
                artifact(link)
