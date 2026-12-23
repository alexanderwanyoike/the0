"""
Tests for the mention spike alert bot. They never touch the network: every
HTTP call is replaced with a mock.

Run from this folder with:  python -m unittest
"""

import json
import logging
import os
import sys
import tempfile
import unittest
from datetime import date
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import main  # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))
KEY = "af_test_SECRET_KEY_123"
TODAY = date(2026, 12, 22)
NOT_JSON = object()


def points(*pairs):
    """Build a series from (iso date, value) pairs."""
    return [{"date": d, "value": v} for d, v in pairs]


def flat_series(last_value, baseline=100, last_date="2026-12-20", days=7):
    """A series of `days` points ending on last_date, flat except the last."""
    end = date.fromisoformat(last_date)
    rows = []
    for offset in range(days - 1, 0, -1):
        rows.append({"date": date.fromordinal(end.toordinal() - offset).isoformat(),
                     "value": baseline})
    rows.append({"date": last_date, "value": last_value})
    return rows


def response(status=200, payload=None, headers=None):
    reply = mock.Mock()
    reply.status_code = status
    reply.headers = headers or {}
    if payload is NOT_JSON:
        reply.json.side_effect = ValueError("not json")
    else:
        reply.json.return_value = payload
    return reply


def chart_payload(series):
    return {
        "success": True,
        "data": {
            "asset": {"class": "crypto", "identifier": "bitcoin", "name": "Bitcoin"},
            "kind": "mentions",
            "unit": "mentions per day",
            "days": 7,
            "series": series,
        },
        "meta": None,
    }


def error_payload(code, message="An error happened."):
    return {"success": False, "error": {"code": code, "message": message}}


class DetectSpikeTest(unittest.TestCase):
    def detect(self, series, **overrides):
        args = dict(spike_ratio=3, min_mentions=50, min_baseline_days=4, today=TODAY)
        args.update(overrides)
        return main.detect_spike(series, **args)

    def test_flags_the_last_day_when_it_is_well_above_the_average(self):
        result = self.detect(flat_series(400))
        self.assertEqual(result["status"], "spike")
        self.assertEqual(result["date"], "2026-12-20")
        self.assertEqual(result["age_days"], 2)
        self.assertEqual(result["value"], 400)
        self.assertEqual(result["baseline_mean"], 100)
        self.assertEqual(result["baseline_days"], 6)
        self.assertEqual(result["ratio"], 4.0)

    def test_reports_normal_when_the_last_day_is_close_to_the_average(self):
        result = self.detect(flat_series(120))
        self.assertEqual(result["status"], "normal")
        self.assertEqual(result["ratio"], 1.2)

    def test_a_ratio_exactly_at_the_threshold_counts_as_a_spike(self):
        self.assertEqual(self.detect(flat_series(300))["status"], "spike")

    def test_uses_the_last_point_of_the_series_and_reports_its_age(self):
        series = flat_series(400, last_date="2026-12-18")
        result = self.detect(series)
        self.assertEqual(result["date"], "2026-12-18")
        self.assertEqual(result["age_days"], 4)
        self.assertEqual(result["status"], "spike")

    def test_ignores_a_point_dated_today_because_the_day_is_not_over(self):
        series = flat_series(100) + [{"date": "2026-12-22", "value": 5000}]
        result = self.detect(series)
        self.assertEqual(result["date"], "2026-12-20")
        self.assertEqual(result["status"], "normal")

    def test_skips_a_missing_last_value_and_uses_the_previous_point(self):
        series = flat_series(400, last_date="2026-12-19", days=6)
        series.append({"date": "2026-12-20", "value": None})
        result = self.detect(series)
        self.assertEqual(result["date"], "2026-12-19")
        self.assertEqual(result["age_days"], 3)

    def test_missing_values_in_the_baseline_are_not_counted(self):
        series = flat_series(400)
        series[1]["value"] = None
        series[2]["value"] = None
        result = self.detect(series)
        self.assertEqual(result["baseline_days"], 4)
        self.assertEqual(result["baseline_mean"], 100)
        self.assertEqual(result["status"], "spike")

    def test_needs_the_minimum_number_of_baseline_days(self):
        series = flat_series(400)
        series[1]["value"] = None
        series[2]["value"] = None
        series[3]["value"] = None
        result = self.detect(series)
        self.assertEqual(result["status"], "insufficient_data")
        self.assertEqual(result["baseline_days"], 3)

    def test_an_empty_or_all_missing_series_has_not_enough_data(self):
        for series in ([], [{"date": "2026-12-20", "value": None}]):
            result = self.detect(series)
            self.assertEqual(result["status"], "insufficient_data")
            self.assertIsNone(result["date"])
            self.assertIsNone(result["value"])

    def test_a_high_ratio_on_a_tiny_base_is_not_a_spike(self):
        result = self.detect(flat_series(10, baseline=2))
        self.assertEqual(result["status"], "normal")

    def test_a_zero_average_with_enough_mentions_is_a_spike_without_a_ratio(self):
        result = self.detect(flat_series(80, baseline=0))
        self.assertEqual(result["status"], "spike")
        self.assertIsNone(result["ratio"])

    def test_no_mentions_at_all_is_normal(self):
        result = self.detect(flat_series(0, baseline=0), min_mentions=0)
        self.assertEqual(result["status"], "normal")

    def test_unsorted_input_gives_the_same_answer(self):
        series = list(reversed(flat_series(400)))
        self.assertEqual(self.detect(series)["status"], "spike")

    def test_malformed_rows_are_ignored(self):
        series = flat_series(400) + [
            "nope",
            {"date": "not-a-date", "value": 9999},
            {"date": "2026-12-20", "value": True},
            {"date": "2026-12-20", "value": "9999"},
            {"value": 5},
        ]
        result = self.detect(series)
        self.assertEqual(result["value"], 400)
        self.assertEqual(result["status"], "spike")


class WeekendTest(unittest.TestCase):
    """2026-12-19 and 20 are a Saturday and a Sunday. All numbers are invented."""

    def detect(self, last, days=7, ratio=3, min_baseline_days=4, weekends_differ=True):
        end = date.fromisoformat(last)
        dates = [date.fromordinal(end.toordinal() - i) for i in range(days - 1, -1, -1)]
        series = [{"date": d.isoformat(), "value": 100 if d.weekday() >= 5 else 1000}
                  for d in dates]
        return main.detect_spike(series, ratio, 50, min_baseline_days, TODAY,
                                 weekends_differ=weekends_differ)

    def test_a_weekday_after_a_quiet_weekend_is_not_a_spike(self):
        result = self.detect("2026-12-21", days=3, min_baseline_days=2)
        self.assertEqual(result["status"], "insufficient_data")
        self.assertIsNone(result["ratio"])

    def test_weekdays_are_compared_with_weekdays_only(self):
        for day in ("2026-12-14", "2026-12-15", "2026-12-16", "2026-12-17", "2026-12-18"):
            result = self.detect(day, ratio=1.2)
            self.assertEqual((result["status"], result["ratio"]), ("normal", 1.0), day)
            self.assertEqual(result["baseline_days"], 4)

    def test_a_weekend_day_is_not_read_as_far_below_usual(self):
        for day in ("2026-12-19", "2026-12-20"):
            result = self.detect(day)
            self.assertEqual(result["status"], "insufficient_data", day)
            self.assertIsNone(result["baseline_mean"])
            self.assertIsNone(result["ratio"])

    def test_a_longer_window_compares_weekends_with_weekends(self):
        result = self.detect("2026-12-20", days=14)
        self.assertEqual((result["status"], result["ratio"]), ("normal", 1.0))
        self.assertEqual(result["baseline_days"], 3)

    def test_crypto_is_compared_with_every_earlier_day(self):
        result = self.detect("2026-12-20", weekends_differ=False)
        self.assertEqual(result["baseline_days"], 6)

    def test_the_run_applies_it_by_asset_class(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        series = flat_series(100)
        assets = [{"class": c, "identifier": "x"} for c in main.ALLOWED_CLASSES]
        with mock.patch.dict(os.environ, {"STATE_DIR": directory.name}), \
                mock.patch.object(main, "fetch_mentions", return_value=series), \
                mock.patch.object(main, "utc_today", return_value=TODAY), \
                mock.patch.object(main, "metric") as metric, \
                mock.patch.object(main, "success"):
            main.main("bot-1", {"api_key": KEY, "assets": assets})
        counts = {c.args[1]["class"]: c.args[1]["baseline_days"]
                  for c in metric.call_args_list if c.args[0] == "mention_level"}
        # The last point, 2026-12-20, is a Sunday with one weekend day before it.
        self.assertEqual(counts, {"crypto": 6, "stock": 1, "etf": 1,
                                  "forex": 1, "commodity": 1})


class FetchMentionsTest(unittest.TestCase):
    def fetch(self, reply=None, **kwargs):
        reply = reply or response(payload=chart_payload(flat_series(100)))
        with mock.patch.object(main.requests, "get", return_value=reply) as get:
            if isinstance(kwargs.get("side_effect"), BaseException):
                get.side_effect = kwargs.pop("side_effect")
            rows = main.fetch_mentions("crypto", "bitcoin", KEY, 7)
        return rows, get

    def test_sends_the_key_as_a_bearer_token_in_the_authorization_header(self):
        _, get = self.fetch()
        headers = get.call_args.kwargs["headers"]
        self.assertEqual(headers["Authorization"], "Bearer " + KEY)

    def test_does_not_send_the_old_token_header(self):
        _, get = self.fetch()
        names = [name.lower() for name in get.call_args.kwargs["headers"]]
        self.assertNotIn("x-api-token", names)

    def test_the_key_is_never_in_the_url_or_the_parameters(self):
        _, get = self.fetch()
        args, kwargs = get.call_args
        self.assertEqual(args[0], main.API_URL)
        self.assertNotIn(KEY, args[0])
        self.assertNotIn(KEY, json.dumps(kwargs["params"]))

    def test_asks_for_daily_mentions_of_one_asset(self):
        _, get = self.fetch()
        self.assertEqual(
            get.call_args.kwargs["params"],
            {"class": "crypto", "identifier": "bitcoin", "kind": "mentions", "days": 7},
        )

    def test_refuses_redirects_so_the_key_cannot_be_forwarded(self):
        _, get = self.fetch()
        self.assertIs(get.call_args.kwargs["allow_redirects"], False)
        self.assertIsNotNone(get.call_args.kwargs["timeout"])

    def test_returns_the_series(self):
        rows, _ = self.fetch()
        self.assertEqual(rows, flat_series(100))

    def assert_raises_without_key(self, exc_type, reply):
        with self.assertRaises(exc_type) as ctx:
            self.fetch(reply)
        self.assertNotIn(KEY, str(ctx.exception))
        return ctx.exception

    def test_credits_exhausted_carries_the_reset_time(self):
        body = error_payload("credits_exhausted")
        body["error"]["resets_at"] = "2027-01-01T00:00:00Z"
        exc = self.assert_raises_without_key(main.CreditsExhausted, response(429, body))
        self.assertEqual(exc.resets_at, "2027-01-01T00:00:00Z")

    def test_credits_exhausted_without_a_reset_time(self):
        exc = self.assert_raises_without_key(
            main.CreditsExhausted, response(429, error_payload("credits_exhausted")))
        self.assertIsNone(exc.resets_at)

    def test_any_other_429_is_a_rate_limit(self):
        self.assert_raises_without_key(
            main.RateLimited, response(429, error_payload("rate_limited")))
        self.assert_raises_without_key(main.RateLimited, response(429, NOT_JSON))

    def test_tier_restricted_means_the_key_cannot_read_that_many_days(self):
        self.assert_raises_without_key(
            main.HistoryNotAllowed, response(403, error_payload("tier_restricted")))

    def test_401_and_other_403_mean_the_key_was_rejected(self):
        self.assert_raises_without_key(
            main.KeyRejected, response(401, error_payload("unauthorized")))
        self.assert_raises_without_key(main.KeyRejected, response(403, error_payload("forbidden")))
        self.assert_raises_without_key(main.KeyRejected, response(403, NOT_JSON))

    def test_422_means_the_asset_is_unavailable(self):
        exc = self.assert_raises_without_key(
            main.AssetUnavailable, response(422, error_payload("unavailable")))
        self.assertIn("bitcoin", str(exc))

    def test_other_statuses_are_reported_by_number_only(self):
        exc = self.assert_raises_without_key(main.AssetFeedError, response(500, NOT_JSON))
        self.assertIn("HTTP 500", str(exc))
        exc = self.assert_raises_without_key(main.AssetFeedError, response(302, NOT_JSON))
        self.assertIn("HTTP 302", str(exc))

    def test_an_error_body_that_echoes_the_key_never_reaches_the_message(self):
        body = error_payload("boom", message="bad token " + KEY)
        for status in (400, 401, 403, 422, 429, 500):
            with self.assertRaises(main.AssetFeedError) as ctx:
                self.fetch(response(status, body))
            self.assertNotIn(KEY, str(ctx.exception))

    def test_a_body_that_is_not_json_is_an_error(self):
        self.assert_raises_without_key(main.AssetFeedError, response(200, NOT_JSON))

    def test_an_unexpected_shape_is_an_error(self):
        for payload in ([], {}, {"data": []}, {"data": {"series": "x"}}, {"data": {"series": {}}}):
            with self.assertRaises(main.AssetFeedError):
                self.fetch(response(200, payload))

    def test_a_network_failure_names_the_exception_type_only(self):
        boom = main.requests.ConnectionError("cannot reach host with " + KEY)
        with self.assertRaises(main.AssetFeedError) as ctx:
            self.fetch(side_effect=boom)
        self.assertIn("ConnectionError", str(ctx.exception))
        self.assertNotIn(KEY, str(ctx.exception))

    def test_every_failure_is_an_asset_feed_error(self):
        for cls in (main.CreditsExhausted, main.RateLimited, main.HistoryNotAllowed,
                    main.KeyRejected, main.AssetUnavailable):
            self.assertTrue(issubclass(cls, main.AssetFeedError))


class CleanApiKeyTest(unittest.TestCase):
    def test_a_missing_key_is_a_config_error_that_says_what_to_do(self):
        for value in (None, "", "   "):
            with self.assertRaises(main.ConfigError) as ctx:
                main.clean_api_key(value)
            self.assertIn("api_key is missing", str(ctx.exception))

    def test_surrounding_whitespace_is_stripped(self):
        self.assertEqual(main.clean_api_key("  " + KEY + "\n"), KEY)

    def test_whitespace_or_control_characters_inside_are_refused_without_echoing(self):
        for value in (KEY + " extra", KEY + "\x00", KEY[:5] + "\n" + KEY[5:]):
            with self.assertRaises(main.ConfigError) as ctx:
                main.clean_api_key(value)
            self.assertNotIn(KEY, str(ctx.exception))
            self.assertNotIn(KEY[:5], str(ctx.exception))

    def test_a_key_that_is_not_text_is_refused(self):
        with self.assertRaises(main.ConfigError):
            main.clean_api_key(12345)


class ParseConfigTest(unittest.TestCase):
    def parse(self, **overrides):
        config = {"api_key": KEY}
        config.update(overrides)
        return main.parse_config(config)

    def test_defaults(self):
        settings = self.parse()
        self.assertEqual(settings["days"], 7)
        self.assertEqual(settings["spike_ratio"], 3)
        self.assertEqual(settings["min_mentions"], 50)
        self.assertEqual(settings["min_baseline_days"], 4)
        self.assertEqual(
            settings["assets"],
            [{"class": "crypto", "identifier": "bitcoin"},
             {"class": "crypto", "identifier": "ethereum"},
             {"class": "crypto", "identifier": "solana"}],
        )
        self.assertEqual(settings["api_key"], KEY)

    def test_custom_values(self):
        settings = self.parse(
            assets=[{"class": "stock", "identifier": "AAPL"}],
            days=30, spike_ratio=2.5, min_mentions=0, min_baseline_days=10)
        self.assertEqual(settings["assets"], [{"class": "stock", "identifier": "AAPL"}])
        self.assertEqual(settings["days"], 30)
        self.assertEqual(settings["spike_ratio"], 2.5)
        self.assertEqual(settings["min_mentions"], 0)

    def assert_refused(self, **overrides):
        with self.assertRaises(main.ConfigError) as ctx:
            self.parse(**overrides)
        self.assertNotIn(KEY, str(ctx.exception))

    def test_assets_must_be_a_non_empty_list_of_at_most_ten(self):
        self.assert_refused(assets=[])
        self.assert_refused(assets="bitcoin")
        eleven = [{"class": "crypto", "identifier": "coin%d" % i} for i in range(11)]
        self.assert_refused(assets=eleven)
        self.assertEqual(len(self.parse(assets=eleven[:10])["assets"]), 10)

    def test_each_asset_needs_a_known_class_and_an_identifier(self):
        self.assert_refused(assets=[{"class": "bonds", "identifier": "x"}])
        self.assert_refused(assets=[{"class": "crypto"}])
        self.assert_refused(assets=[{"class": "crypto", "identifier": ""}])
        self.assert_refused(assets=[{"class": "crypto", "identifier": "a b"}])
        self.assert_refused(assets=["bitcoin"])

    def test_an_asset_listed_twice_is_refused_because_it_wastes_requests(self):
        asset = {"class": "crypto", "identifier": "bitcoin"}
        self.assert_refused(assets=[asset, dict(asset)])

    def test_days_must_be_one_of_the_supported_values(self):
        for days in (3, 7, 14, 30, 90, 180, 365):
            self.assertEqual(self.parse(days=days, min_baseline_days=2)["days"], days)
        for days in (0, 1, 10, 31, 366, "7", 7.5, True):
            self.assert_refused(days=days)

    def test_the_baseline_must_fit_inside_the_requested_days(self):
        self.assert_refused(days=7, min_baseline_days=7)
        self.assertEqual(self.parse(days=7, min_baseline_days=6)["min_baseline_days"], 6)

    def test_thresholds_are_validated(self):
        self.assert_refused(spike_ratio=1)
        self.assert_refused(spike_ratio="3")
        self.assert_refused(min_mentions=-1)
        self.assert_refused(min_baseline_days=1)
        self.assert_refused(min_baseline_days=2.5)

    def test_a_missing_key_is_refused(self):
        with self.assertRaises(main.ConfigError):
            main.parse_config({})


class ConfigFilesTest(unittest.TestCase):
    META = {"name", "type", "version", "schedule"}

    def load(self, name):
        with open(os.path.join(HERE, name), encoding="utf-8") as handle:
            return json.load(handle)

    def test_config_json_only_uses_fields_the_schema_knows(self):
        schema, config = self.load("bot-schema.json"), self.load("config.json")
        self.assertIs(schema["additionalProperties"], False)
        self.assertLessEqual(set(config) - self.META, set(schema["properties"]))

    def test_config_json_ships_without_a_key(self):
        self.assertEqual(self.load("config.json")["api_key"], "")

    def test_config_json_is_accepted_once_a_key_is_added(self):
        config = {k: v for k, v in self.load("config.json").items() if k not in self.META}
        config["api_key"] = KEY
        main.parse_config(config)

    def test_schema_defaults_match_the_code_defaults(self):
        schema = self.load("bot-schema.json")["properties"]
        settings = main.parse_config({"api_key": KEY})
        for field in ("assets", "days", "spike_ratio", "min_mentions", "min_baseline_days"):
            self.assertEqual(schema[field]["default"], settings[field], field)

    def test_schema_limits_match_the_code(self):
        schema = self.load("bot-schema.json")["properties"]
        self.assertEqual(schema["assets"]["maxItems"], main.MAX_ASSETS)
        self.assertEqual(schema["days"]["enum"], list(main.ALLOWED_DAYS))
        self.assertEqual(schema["assets"]["items"]["properties"]["class"]["enum"],
                         list(main.ALLOWED_CLASSES))

    def test_the_default_schedule_runs_once_a_day(self):
        fields = self.load("config.json")["schedule"].split()
        self.assertEqual(len(fields), 5)
        self.assertTrue(fields[0].isdigit() and fields[1].isdigit())
        self.assertEqual(fields[2:], ["*", "*", "*"])

    def test_the_bot_type_matches_the_scheduled_naming(self):
        self.assertEqual(self.load("config.json")["type"], "scheduled/mention-spike-alert")


class RunTest(unittest.TestCase):
    """main() with fetch_mentions, the metric helpers and the clock replaced."""

    def setUp(self):
        self.state_dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.state_dir.cleanup)
        env = mock.patch.dict(os.environ, {"STATE_DIR": self.state_dir.name})
        env.start()
        self.addCleanup(env.stop)

        self.metric = self._patch("metric")
        self.success = self._patch("success")
        self.error = self._patch("error", side_effect=SystemExit(1))
        self._patch("utc_today", return_value=TODAY)
        self.fetch = self._patch("fetch_mentions")

        self.log_lines = []
        handler = logging.Handler()
        handler.emit = lambda record: self.log_lines.append(record.getMessage())
        logging.getLogger().addHandler(handler)
        self.addCleanup(logging.getLogger().removeHandler, handler)

    def _patch(self, name, **kwargs):
        patcher = mock.patch.object(main, name, **kwargs)
        self.addCleanup(patcher.stop)
        return patcher.start()

    def config(self, **overrides):
        config = {"api_key": KEY}
        config.update(overrides)
        return config

    def run_bot(self, **overrides):
        main.main("bot-1", self.config(**overrides))

    def metrics(self, name):
        return [c.args[1] for c in self.metric.call_args_list if c.args[0] == name]

    def everything_printed(self):
        calls = [self.metric.call_args_list, self.success.call_args_list,
                 self.error.call_args_list]
        return json.dumps([str(c) for group in calls for c in group]) + " ".join(self.log_lines)

    def test_makes_one_request_per_asset_and_nothing_more(self):
        self.fetch.return_value = flat_series(100)
        self.run_bot()
        self.assertEqual(self.fetch.call_count, 3)
        asked = [(c.args[0], c.args[1]) for c in self.fetch.call_args_list]
        self.assertEqual(
            asked,
            [("crypto", "bitcoin"), ("crypto", "ethereum"), ("crypto", "solana")],
        )
        for call in self.fetch.call_args_list:
            self.assertEqual(call.args[2], KEY)
            self.assertEqual(call.args[3], 7)
        self.assertEqual(self.metrics("run_summary")[0]["requests"], 3)

    def test_a_spike_emits_a_mention_spike_metric(self):
        self.fetch.side_effect = [flat_series(400), flat_series(100), flat_series(100)]
        self.run_bot()
        spikes = self.metrics("mention_spike")
        self.assertEqual(len(spikes), 1)
        self.assertEqual(spikes[0]["identifier"], "bitcoin")
        self.assertEqual(spikes[0]["class"], "crypto")
        self.assertEqual(spikes[0]["date"], "2026-12-20")
        self.assertEqual(spikes[0]["value"], 400)
        self.assertEqual(spikes[0]["ratio"], 4.0)
        self.assertEqual(len(self.metrics("mention_level")), 3)
        self.assertEqual(self.metrics("run_summary")[0]["spikes"], 1)

    def test_the_same_spike_is_not_announced_twice(self):
        self.fetch.side_effect = lambda *a: flat_series(400)
        self.run_bot(assets=[{"class": "crypto", "identifier": "bitcoin"}])
        self.run_bot(assets=[{"class": "crypto", "identifier": "bitcoin"}])
        self.assertEqual(len(self.metrics("mention_spike")), 1)
        levels = self.metrics("mention_level")
        self.assertEqual([l["status"] for l in levels], ["spike", "spike"])

    def test_a_spike_on_a_newer_day_is_announced_again(self):
        asset = [{"class": "crypto", "identifier": "bitcoin"}]
        self.fetch.side_effect = [flat_series(400, last_date="2026-12-19"),
                                  flat_series(400, last_date="2026-12-20")]
        self.run_bot(assets=asset)
        self.run_bot(assets=asset)
        self.assertEqual([s["date"] for s in self.metrics("mention_spike")],
                         ["2026-12-19", "2026-12-20"])

    def test_stores_results_for_the_query_handlers(self):
        self.fetch.return_value = flat_series(100)
        self.run_bot()
        from the0 import state
        self.assertEqual(len(state.get("last_results")), 3)
        self.assertIsNotNone(state.get("last_run"))

    def test_out_of_credits_stops_the_run_and_ends_with_a_clear_error(self):
        self.fetch.side_effect = [flat_series(100),
                                  main.CreditsExhausted("2027-01-01T00:00:00Z")]
        with self.assertRaises(SystemExit):
            self.run_bot()
        self.assertEqual(self.fetch.call_count, 2)
        exhausted = self.metrics("credits_exhausted")
        self.assertEqual(exhausted[0]["resets_at"], "2027-01-01T00:00:00Z")
        self.assertEqual(exhausted[0]["requests"], 2)
        message = self.error.call_args.args[0]
        self.assertIn("used up", message)
        self.assertIn("2027-01-01T00:00:00Z", message)
        self.assertIn("working", message)

    def test_out_of_credits_still_keeps_what_was_read_before(self):
        self.fetch.side_effect = [flat_series(400), main.CreditsExhausted(None)]
        with self.assertRaises(SystemExit):
            self.run_bot()
        self.assertEqual(len(self.metrics("mention_spike")), 1)
        from the0 import state
        self.assertEqual(len(state.get("last_results")), 1)

    def test_a_key_with_less_history_gets_an_actionable_error_after_one_request(self):
        self.fetch.side_effect = main.HistoryNotAllowed("history")
        with self.assertRaises(SystemExit):
            self.run_bot(days=30)
        self.assertEqual(self.fetch.call_count, 1)
        self.assertIn("fewer days of history", self.error.call_args.args[0])
        self.assertIn("Lower days", self.error.call_args.args[0])

    def test_a_rejected_key_stops_after_one_request(self):
        self.fetch.side_effect = main.KeyRejected("rejected")
        with self.assertRaises(SystemExit):
            self.run_bot()
        self.assertEqual(self.fetch.call_count, 1)
        self.assertIn("rejected the API key", self.error.call_args.args[0])

    def test_a_rate_limit_stops_the_run(self):
        self.fetch.side_effect = main.RateLimited("limit")
        with self.assertRaises(SystemExit):
            self.run_bot()
        self.assertEqual(self.fetch.call_count, 1)
        self.assertIn("rate limit", self.error.call_args.args[0])

    def test_one_unavailable_asset_does_not_stop_the_others(self):
        self.fetch.side_effect = [main.AssetUnavailable("crypto/bitcoin: no data"),
                                  flat_series(100), flat_series(100)]
        self.run_bot()
        self.assertEqual(self.fetch.call_count, 3)
        self.error.assert_not_called()
        data = self.success.call_args.args[1]
        self.assertEqual(len(data["failed_assets"]), 1)
        self.assertEqual(self.metrics("run_summary")[0]["failed"], 1)

    def test_every_asset_failing_is_an_error(self):
        self.fetch.side_effect = main.AssetUnavailable("no data")
        with self.assertRaises(SystemExit):
            self.run_bot()
        self.assertEqual(self.fetch.call_count, 3)

    def test_a_missing_key_fails_before_any_request(self):
        with self.assertRaises(SystemExit):
            main.main("bot-1", {})
        self.fetch.assert_not_called()
        self.assertIn("api_key is missing", self.error.call_args.args[0])

    def test_a_bad_config_fails_before_any_request(self):
        with self.assertRaises(SystemExit):
            self.run_bot(days=10)
        self.fetch.assert_not_called()

    def test_the_key_never_appears_in_metrics_results_errors_or_logs(self):
        scenarios = [
            [flat_series(400), flat_series(100), flat_series(100)],
            [main.AssetUnavailable("crypto/bitcoin: no data"), flat_series(100), flat_series(100)],
            [main.CreditsExhausted("2027-01-01T00:00:00Z")],
            [main.KeyRejected("AssetFeed rejected the API key.")],
        ]
        for scenario in scenarios:
            self.fetch.side_effect = scenario
            try:
                self.run_bot()
            except SystemExit:
                pass
        self.assertNotIn(KEY, self.everything_printed())
        from the0 import state
        self.assertNotIn(KEY, json.dumps(
            {k: state.get(k) for k in state.list()}))

    def test_the_success_message_summarises_the_run(self):
        self.fetch.side_effect = [flat_series(400), flat_series(100), flat_series(100)]
        self.run_bot()
        message, data = self.success.call_args.args
        self.assertIn("3 assets", message)
        self.assertIn("1 spike", message)
        self.assertEqual(data["requests"], 3)
        self.assertEqual(data["spikes"], 1)


class SevenDayResponseTest(unittest.TestCase):
    """A whole run on what a free key gets: 7 points, two days behind."""

    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        env = mock.patch.dict(os.environ, {"STATE_DIR": directory.name})
        env.start()
        self.addCleanup(env.stop)

    def test_the_default_run_works_on_seven_days_ending_before_yesterday(self):
        series = flat_series(400)
        self.assertEqual(len(series), 7)
        self.assertEqual(series[-1]["date"], "2026-12-20")
        reply = response(payload=chart_payload(series))
        with mock.patch.object(main.requests, "get", return_value=reply) as get, \
                mock.patch.object(main, "utc_today", return_value=TODAY), \
                mock.patch.object(main, "metric") as metric, \
                mock.patch.object(main, "success"), \
                mock.patch.object(main, "error") as error:
            main.main("bot-1", {"api_key": KEY})
        error.assert_not_called()
        self.assertEqual([c.kwargs["params"]["days"] for c in get.call_args_list], [7, 7, 7])
        spikes = [c.args[1] for c in metric.call_args_list if c.args[0] == "mention_spike"]
        self.assertEqual(len(spikes), 3)
        self.assertEqual(spikes[0]["date"], "2026-12-20")
        self.assertEqual(spikes[0]["age_days"], 2)
        self.assertEqual(spikes[0]["baseline_days"], 6)


if __name__ == "__main__":
    unittest.main()
