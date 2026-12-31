"""Contract tests for the scheduled quote monitor, with no network calls."""

import json
import os
import tempfile
import unittest
from io import BytesIO
from unittest.mock import patch

from the0 import state

import main
import query


def response(minimum="6000000", **changes):
    quote = {
        "amount": "100000000", "slippageBps": 50,
        "inputMint": "So11111111111111111111111111111111111111112",
        "outputMint": "EPjFWdd5AufqSSqeM2qN1xzybapC8G4wEGGkZwyTDt1v",
        "outAmount": "6030000", "minOut": minimum, "submitted": False,
        **changes,
    }
    body = {"state": "available", "data": {"workspace": "/swap/sol/usdc/", "quote": quote}}
    return BytesIO(json.dumps(body).encode())


class QuoteAlertTests(unittest.TestCase):
    def setUp(self):
        directory = self.enterContext(tempfile.TemporaryDirectory())
        self.enterContext(patch.dict(os.environ, {"STATE_DIR": directory}))
        self.send = self.enterContext(patch("main.urlopen"))
        self.alert = self.enterContext(patch("main.metric"))
        self.error = self.enterContext(patch("main.error"))
        self.enterContext(patch("main.success"))
        self.config = {"sell_sol": "0.1", "target_usdc": "6"}

    def tick(self, minimum):
        self.send.return_value = response(minimum)
        main.main("test", self.config)

    def test_alert_uses_minimum_and_rearms_after_a_dip(self):
        self.tick("5999999")
        self.alert.assert_not_called()
        self.tick("6000000")
        self.tick("6000001")
        self.alert.assert_called_once()
        self.assertEqual(self.alert.call_args.args[0], "alert")
        self.assertEqual(query.latest({})["minimum_usdc"], "6.000001")
        self.tick("5999999")
        self.tick("6000000")
        self.assertEqual(self.alert.call_count, 2)

    def test_request_contains_only_a_swap_preview(self):
        self.tick("6000000")
        request = self.send.call_args.args[0]
        self.assertEqual(request.full_url, "https://www.bitpont.com/api/v1/agent/swap/network-quote")
        self.assertEqual(json.loads(request.data), {
            "network": "solana", "amount": "0.1", "slippageBps": 50,
            "from": "So11111111111111111111111111111111111111112",
            "to": "EPjFWdd5AufqSSqeM2qN1xzybapC8G4wEGGkZwyTDt1v",
        })
        self.assertEqual(query.latest({})["review_url"], "https://www.bitpont.com/swap/sol/usdc/#swap-workspace")

    def test_failed_checks_preserve_last_good_observation(self):
        self.assertEqual(query.latest({}), {})
        self.tick("6000000")
        previous = state.get("latest")
        for bad in (response(submitted=True), response(outputMint="other"), response(amount="1"),
                    response("0"), BytesIO(b"{}"), BytesIO(b"not JSON")):
            self.send.return_value = bad
            main.main("test", self.config)
        self.send.side_effect = TimeoutError
        main.main("test", self.config)
        self.assertEqual(self.error.call_count, 7)
        self.assertEqual(query.latest({}), previous)
        self.alert.assert_called_once()

    def test_changed_threshold_starts_a_new_watch(self):
        self.tick("6000000")
        self.config["target_usdc"] = "5.5"
        self.tick("6000000")
        self.assertEqual(self.alert.call_count, 2)

    def test_invalid_precision_and_nonpositive_values_fail_before_network(self):
        for key, value in (("sell_sol", "0.0000000001"), ("target_usdc", "0.0000001"),
                           ("sell_sol", "-1"), ("target_usdc", "0"), ("sell_sol", "NaN")):
            main.main("test", {**self.config, key: value})
        self.assertEqual(self.error.call_count, 5)
        self.send.assert_not_called()
