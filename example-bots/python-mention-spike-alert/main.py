"""
Mention Spike Alert Bot
=======================
A scheduled bot that watches how often assets are mentioned in the news and
social feeds AssetFeed tracks, and flags an asset when its latest daily
mention count jumps well above its recent average.

Data comes from the AssetFeed Market Data REST API (get_chart_data with
kind=mentions), called directly with `requests`. It needs an API key in the
`api_key` config field. The series is daily, one value per UTC day, and it can
arrive with a delay, so the bot reports the date of the point it used instead
of assuming it is yesterday.

State Usage:
- Persists the last read of every asset for the /spikes query
- Remembers the day of the last alert per asset so a spike is announced once
"""

import json
import logging
import math
import os
import re
import tempfile
from datetime import date, datetime, timezone

import requests
from the0 import error, metric, parse, state, success

logging.basicConfig(
    level=logging.INFO,
    format='{"level":"%(levelname)s","message":"%(message)s","timestamp":"%(asctime)s"}'
)
logger = logging.getLogger(__name__)

API_URL = "https://api.assetfeed.com/api/v2/get_chart_data"
ALLOWED_CLASSES = ("crypto", "stock", "etf", "forex", "commodity")
ALLOWED_DAYS = (3, 7, 14, 30, 90, 180, 365)
MAX_ASSETS = 10
# Markets of these classes close on weekends (stock mentions drop sharply then),
# so a weekday and a weekend day are not compared. Crypto trades every day.
WEEKEND_CLASSES = ("stock", "etf", "forex", "commodity")
MIN_SAME_TYPE_DAYS = 2
DEFAULT_ASSETS = (
    {"class": "crypto", "identifier": "bitcoin"},
    {"class": "crypto", "identifier": "ethereum"},
    {"class": "crypto", "identifier": "solana"},
)
IDENTIFIER_PATTERN = re.compile(r"^[A-Za-z0-9._-]{1,64}$")
RESET_TIME_PATTERN = re.compile(r"^[0-9T:+.Z-]{10,40}$")


class ConfigError(Exception):
    """Raised for a bad bot config. Never carries the API key."""


class AssetFeedError(Exception):
    """Raised when the API cannot be read. Never carries the API key."""


class CreditsExhausted(AssetFeedError):
    """The key has no credits left for this period."""

    def __init__(self, resets_at=None):
        super().__init__("credits exhausted")
        self.resets_at = resets_at


class RateLimited(AssetFeedError):
    """The key is sending requests too fast."""


class HistoryNotAllowed(AssetFeedError):
    """The key cannot read as many days of history as requested."""


class KeyRejected(AssetFeedError):
    """The API refused the key."""


class AssetUnavailable(AssetFeedError):
    """The API has no mention data for this asset."""


def clean_api_key(api_key):
    """Return a usable key, refusing values that would break or leak in a header."""
    if api_key is None:
        raise ConfigError("api_key is missing. Add your AssetFeed API key to the bot config.")
    if not isinstance(api_key, str):
        raise ConfigError("api_key must be text. Paste your AssetFeed API key into the bot config.")
    api_key = api_key.strip()
    if not api_key:
        raise ConfigError("api_key is missing. Add your AssetFeed API key to the bot config.")
    if any(ord(ch) < 33 or ord(ch) > 126 for ch in api_key):
        raise ConfigError(
            "api_key contains spaces, line breaks or other unexpected characters. "
            "Paste the key again exactly as shown."
        )
    return api_key


def _is_int(value):
    return isinstance(value, int) and not isinstance(value, bool)


def _is_number(value):
    return isinstance(value, (int, float)) and not isinstance(value, bool) and math.isfinite(value)


def parse_config(config):
    """Validate the bot config and fill in defaults. Returns a plain dict."""
    api_key = clean_api_key(config.get("api_key"))

    assets = config.get("assets", [dict(a) for a in DEFAULT_ASSETS])
    if not isinstance(assets, list) or not 1 <= len(assets) <= MAX_ASSETS:
        raise ConfigError(
            f"assets must be a list of 1 to {MAX_ASSETS} assets. "
            "Edit assets in the bot config."
        )
    cleaned, seen = [], set()
    for asset in assets:
        if not isinstance(asset, dict):
            raise ConfigError(
                'Each asset must look like {"class": "crypto", "identifier": "bitcoin"}.'
            )
        asset_class = asset.get("class")
        identifier = asset.get("identifier")
        if asset_class not in ALLOWED_CLASSES:
            raise ConfigError(
                f"Asset class {asset_class!r} is not supported. "
                f"Use one of {', '.join(ALLOWED_CLASSES)}."
            )
        if not isinstance(identifier, str) or not IDENTIFIER_PATTERN.match(identifier.strip()):
            raise ConfigError(
                f"Asset identifier {identifier!r} is not valid. "
                "Use a slug, ticker or pair such as bitcoin, AAPL or EUR-USD."
            )
        identifier = identifier.strip()
        if (asset_class, identifier.lower()) in seen:
            raise ConfigError(
                f"{asset_class}/{identifier} is listed twice. "
                "Remove the duplicate so it is not requested twice."
            )
        seen.add((asset_class, identifier.lower()))
        cleaned.append({"class": asset_class, "identifier": identifier})

    days = config.get("days", 7)
    if not _is_int(days) or days not in ALLOWED_DAYS:
        raise ConfigError(
            f"days must be one of {', '.join(str(d) for d in ALLOWED_DAYS)}. "
            "Change days in the bot config."
        )

    spike_ratio = config.get("spike_ratio", 3)
    if not _is_number(spike_ratio) or spike_ratio <= 1:
        raise ConfigError(
            "spike_ratio must be a number above 1. "
            "Change spike_ratio in the bot config."
        )

    min_mentions = config.get("min_mentions", 50)
    if not _is_int(min_mentions) or min_mentions < 0:
        raise ConfigError(
            "min_mentions must be a whole number, 0 or more. "
            "Change min_mentions in the bot config."
        )

    min_baseline_days = config.get("min_baseline_days", 4)
    if not _is_int(min_baseline_days) or not 2 <= min_baseline_days <= days - 1:
        raise ConfigError(
            "min_baseline_days must be a whole number from 2 up to one less than days. "
            "Change min_baseline_days or days in the bot config."
        )

    return {
        "api_key": api_key,
        "assets": cleaned,
        "days": days,
        "spike_ratio": spike_ratio,
        "min_mentions": min_mentions,
        "min_baseline_days": min_baseline_days,
    }


def _error_code(response):
    """The documented error code of a failed response, or None."""
    try:
        body = response.json()
    except ValueError:
        return None
    detail = body.get("error") if isinstance(body, dict) else None
    code = detail.get("code") if isinstance(detail, dict) else None
    return code if isinstance(code, str) else None


def _reset_time(response):
    """The reset time of an exhausted key, if it looks like a timestamp."""
    try:
        resets_at = response.json()["error"]["resets_at"]
    except (ValueError, KeyError, TypeError):
        return None
    if isinstance(resets_at, str) and RESET_TIME_PATTERN.match(resets_at):
        return resets_at
    return None


def fetch_mentions(asset_class, identifier, api_key, days, timeout=15):
    """Fetch the daily mention series of one asset."""
    label = f"{asset_class}/{identifier}"
    try:
        # Redirects are refused, so the key is only ever sent to API_URL and
        # never to another host, whatever a redirect would point at.
        response = requests.get(
            API_URL,
            headers={"Accept": "application/json", "Authorization": f"Bearer {api_key}"},
            params={
                "class": asset_class,
                "identifier": identifier,
                "kind": "mentions",
                "days": days,
            },
            timeout=timeout,
            allow_redirects=False,
        )
    except requests.RequestException as exc:
        raise AssetFeedError(f"{label}: request failed ({type(exc).__name__})") from None

    status = response.status_code
    if status == 429:
        if _error_code(response) == "credits_exhausted":
            raise CreditsExhausted(_reset_time(response))
        raise RateLimited(f"{label}: rate limit reached")
    if status == 403 and _error_code(response) == "tier_restricted":
        raise HistoryNotAllowed(f"{label}: {days} days of history is not available for this key")
    if status in (401, 403):
        raise KeyRejected(f"{label}: the API key was rejected")
    if status == 422:
        raise AssetUnavailable(f"{label}: AssetFeed has no mention data for this asset")
    if status != 200:
        raise AssetFeedError(f"{label}: HTTP {status}")

    try:
        payload = response.json()
    except ValueError:
        raise AssetFeedError(f"{label}: response is not JSON") from None
    data = payload.get("data") if isinstance(payload, dict) else None
    series = data.get("series") if isinstance(data, dict) else None
    if not isinstance(series, list):
        raise AssetFeedError(f"{label}: unexpected response shape")
    return series


def _parse_day(value):
    if not isinstance(value, str):
        return None
    try:
        return date.fromisoformat(value)
    except ValueError:
        return None


def detect_spike(series, spike_ratio, min_mentions, min_baseline_days, today,
                 weekends_differ=False):
    """
    Compare the latest complete day with the average of the days before it.

    Today's point is skipped because the day is not over, and missing or
    malformed points are skipped. The latest remaining point is the one that
    is judged, so a delayed series is judged on its own last day.

    With weekends_differ, a weekday is compared only with earlier weekdays and a
    weekend day only with earlier weekend days. With too few of them there is no
    comparison at all.
    """
    valid = {}
    for row in series:
        if not isinstance(row, dict):
            continue
        day = _parse_day(row.get("date"))
        value = row.get("value")
        if day is None or day >= today or not _is_number(value) or value < 0:
            continue
        valid[day] = value

    if not valid:
        return {"status": "insufficient_data", "date": None, "age_days": None, "value": None,
                "baseline_mean": None, "baseline_days": 0, "ratio": None}

    days = sorted(valid)
    latest, value = days[-1], valid[days[-1]]
    earlier = days[:-1]
    enough = len(earlier) >= min_baseline_days
    if weekends_differ:
        earlier = [d for d in earlier if (d.weekday() >= 5) == (latest.weekday() >= 5)]
        enough = enough and len(earlier) >= MIN_SAME_TYPE_DAYS
    baseline = [valid[d] for d in earlier]
    mean = sum(baseline) / len(baseline) if baseline else None
    result = {
        "status": "normal",
        "date": latest.isoformat(),
        "age_days": (today - latest).days,
        "value": value,
        "baseline_mean": round(mean, 2) if enough else None,
        "baseline_days": len(baseline),
        "ratio": round(value / mean, 2) if enough and mean else None,
    }
    if not enough:
        result["status"] = "insufficient_data"
    elif value > 0 and value >= min_mentions and (mean == 0 or value >= spike_ratio * mean):
        result["status"] = "spike"
    return result


def utc_today():
    return datetime.now(timezone.utc).date()


def stop_message(reason):
    """The final error text for a failure that ends the whole run."""
    if isinstance(reason, CreditsExhausted):
        when = f"on {reason.resets_at}" if reason.resets_at else "at the start of the next period"
        return (f"AssetFeed credits for this period are used up. They reset {when}. "
                "The bot is working and resumes after the reset.")
    if isinstance(reason, HistoryNotAllowed):
        return (
            "This API key can read fewer days of history than requested. "
            "Lower days in the bot config."
        )
    if isinstance(reason, KeyRejected):
        return "AssetFeed rejected the API key. Check api_key in the bot config."
    return "AssetFeed rate limit reached. Run the bot again later or lower the number of assets."


def main(bot_id: str = None, config: dict = None):
    """Bot entry point using the0 SDK."""
    if bot_id is None or config is None:
        bot_id, config = parse()

    try:
        settings = parse_config(config)
    except ConfigError as exc:
        error(str(exc))
        return

    today = utc_today()
    alerted = state.get("alerted", {})
    results, failures = [], []
    new_spikes = requests_made = 0
    stopped_by = None

    for asset in settings["assets"]:
        label = f"{asset['class']}/{asset['identifier']}"
        requests_made += 1
        try:
            series = fetch_mentions(asset["class"], asset["identifier"],
                                    settings["api_key"], settings["days"])
        except (CreditsExhausted, HistoryNotAllowed, KeyRejected, RateLimited) as exc:
            # The same key is used for every asset, so the next request would fail too.
            stopped_by = exc
            break
        except AssetFeedError as exc:
            logger.warning(str(exc))
            failures.append(str(exc))
            continue

        level = {"class": asset["class"], "identifier": asset["identifier"]}
        level.update(detect_spike(series, settings["spike_ratio"], settings["min_mentions"],
                                  settings["min_baseline_days"], today,
                                  weekends_differ=asset["class"] in WEEKEND_CLASSES))
        results.append(level)
        metric("mention_level", level)
        if level["status"] == "spike" and alerted.get(label) != level["date"]:
            alerted[label] = level["date"]
            new_spikes += 1
            metric("mention_spike", level)

    if results:
        labels = {f"{a['class']}/{a['identifier']}" for a in settings["assets"]}
        state.set("last_results", results)
        state.set("alerted", {k: v for k, v in alerted.items() if k in labels})
        state.set("last_run", datetime.now(timezone.utc).isoformat())

    metric("run_summary", {
        "assets": len(settings["assets"]),
        "requests": requests_made,
        "spikes": new_spikes,
        "failed": len(failures),
    })

    if stopped_by is not None:
        if isinstance(stopped_by, CreditsExhausted):
            metric("credits_exhausted", {
                "resets_at": stopped_by.resets_at,
                "requests": requests_made,
            })
        error(stop_message(stopped_by))
        return

    if failures and not results:
        error("Could not read mention data for any asset", {"failures": failures})
        return

    plural = "" if len(results) == 1 else "s"
    spikes = "" if new_spikes == 1 else "s"
    success(
        f"{len(results)} asset{plural} checked, {new_spikes} spike{spikes} alerted",
        {"requests": requests_made, "spikes": new_spikes, "failed_assets": failures},
    )


if __name__ == "__main__":
    # Local run only. In the0 the key comes from the bot config. Here it can
    # also come from the ASSETFEED_API_KEY environment variable.
    here = os.path.dirname(os.path.abspath(__file__))
    with open(os.path.join(here, "config.json"), encoding="utf-8") as handle:
        local_config = json.load(handle)
    for meta_field in ("name", "type", "version", "schedule"):
        local_config.pop(meta_field, None)
    local_config["api_key"] = os.environ.get("ASSETFEED_API_KEY", local_config.get("api_key", ""))

    os.environ["BOT_ID"] = "local-test-bot"
    os.environ["BOT_CONFIG"] = json.dumps(local_config)
    os.environ.setdefault("CODE_MOUNT_DIR", "tmp")
    os.environ.setdefault(
        "STATE_DIR",
        os.path.join(tempfile.gettempdir(), "mention-spike-alert-state"),
    )

    main()
