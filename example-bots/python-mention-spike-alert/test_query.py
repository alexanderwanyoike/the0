"""
Tests for the query handlers of the mention spike alert bot.

Run from this folder with:  python -m unittest
"""

import json
import os
import sys
import tempfile
import unittest
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import query as bot_query  # noqa: E402
from the0 import query as sdk_query  # noqa: E402
from the0 import state  # noqa: E402

KEY = "af_test_SECRET_KEY_123"


def level(identifier, status, asset_class="crypto", value=100):
    return {"class": asset_class, "identifier": identifier, "status": status,
            "date": "2026-12-20", "age_days": 2, "value": value,
            "baseline_mean": 100, "baseline_days": 6, "ratio": 1.0}


class QueryHandlersTest(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        env = mock.patch.dict(os.environ, {"STATE_DIR": directory.name})
        env.start()
        self.addCleanup(env.stop)

    def store(self, results, last_run="2026-12-22T09:00:00+00:00"):
        state.set("last_results", results)
        state.set("last_run", last_run)

    def test_both_handlers_are_registered(self):
        self.assertIn("/spikes", sdk_query._handlers)
        self.assertIn("/status", sdk_query._handlers)

    def test_spikes_lists_only_assets_that_spiked_in_the_last_run(self):
        self.store([level("bitcoin", "spike", value=400),
                    level("ethereum", "normal"),
                    level("solana", "insufficient_data")])
        reply = bot_query.get_spikes({})
        self.assertEqual([s["identifier"] for s in reply["spikes"]], ["bitcoin"])
        self.assertEqual(reply["last_run"], "2026-12-22T09:00:00+00:00")

    def test_spikes_can_be_filtered_by_identifier_ignoring_case(self):
        self.store([level("bitcoin", "spike"), level("AAPL", "spike", asset_class="stock")])
        reply = bot_query.get_spikes({"identifier": "aapl"})
        self.assertEqual([s["identifier"] for s in reply["spikes"]], ["AAPL"])

    def test_spikes_before_the_first_run_is_empty(self):
        reply = bot_query.get_spikes({})
        self.assertEqual(reply, {"spikes": [], "last_run": None})

    def test_status_shows_the_config_without_the_key(self):
        self.store([level("bitcoin", "spike"), level("ethereum", "normal")])
        config = {
            "api_key": KEY,
            "days": 7,
            "assets": [{"class": "crypto", "identifier": "bitcoin"}],
        }
        with mock.patch.object(sdk_query, "_config", config):
            reply = bot_query.get_status({})
        self.assertNotIn("api_key", reply["config"])
        self.assertEqual(reply["config"]["days"], 7)
        self.assertNotIn(KEY, json.dumps(reply))

    def test_status_summarises_the_last_run(self):
        self.store([level("bitcoin", "spike"), level("ethereum", "normal"),
                    level("solana", "insufficient_data")])
        with mock.patch.object(sdk_query, "_config", {}):
            reply = bot_query.get_status({})
        self.assertEqual(reply["assets_read"], 3)
        self.assertEqual(reply["spiking_now"], 1)
        self.assertEqual(reply["last_run"], "2026-12-22T09:00:00+00:00")

    def test_status_before_the_first_run(self):
        with mock.patch.object(sdk_query, "_config", {}):
            reply = bot_query.get_status({})
        self.assertEqual(reply["assets_read"], 0)
        self.assertEqual(reply["spiking_now"], 0)
        self.assertIsNone(reply["last_run"])


if __name__ == "__main__":
    unittest.main()
