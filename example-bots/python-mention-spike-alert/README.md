# Mention Spike Alert Bot

## You need an AssetFeed API key

The bot cannot run without one. You can get a free key after signing up on the
[AssetFeed Market Data API page](https://assetfeed.com/market-data/api).

Paste the key into the `api_key` field of the bot config. The bot sends it as
a bearer token in the `Authorization` header and never writes it to logs,
metrics, state or error messages. Keep it out of version control.

## What It Does

A scheduled bot that watches how often assets are mentioned and flags an asset
when its latest daily mention count jumps well above its recent average. Use
the alert as a heads-up for other bots or for a person.

On each scheduled run, this bot:
1. Reads the daily mention series of every configured asset, one request per asset
2. Compares the latest complete day with the average of the days before it
3. Emits a `mention_level` metric per asset and a `mention_spike` metric for each new spike
4. Stores the result in state for the query endpoints

The list of assets can be changed in the config, up to 10 assets.

## How a Spike Is Detected

For each asset the bot takes the latest complete day in the series and the days
before it, and calls it a spike when all of these hold:

- the latest day has at least `min_mentions` mentions
- the latest day is at least `spike_ratio` times the average of the earlier days
- at least `min_baseline_days` earlier days have data

Stock and ETF, forex and commodity markets close on weekends, and stock mentions
drop sharply then. For these four classes a weekday is compared only with earlier weekdays, and a Saturday or
Sunday only with earlier weekend days. With fewer than two such days there is no
comparison: the status is `insufficient_data` and the average and ratio are
`null`. With the default 7 days this means their weekend days are not compared.
Crypto is compared with all earlier days.

Today's point is skipped because the day is not over, and days with missing
values are skipped too. A zero average with enough mentions on the latest day
counts as a spike, and its ratio is reported as `null`.

The data is daily, one value per UTC day, and it arrives late: the last point
can be the day before yesterday. The bot does not wait for today or yesterday.
It judges the last point it gets and reports its date and age in days in every
metric. A spike on the same day is announced once, not on every run.

A free key gives 7 days of history, which is the default: the last point is
compared with the earlier days of that window.

## Metrics Emitted

| Metric | Description |
|--------|-------------|
| `mention_level` | One per asset and run: class, identifier, `status` (`spike`, `normal` or `insufficient_data`), date and age of the point used, value, baseline mean, baseline days and ratio |
| `mention_spike` | A `mention_level` that is a spike not yet announced for its date |
| `run_summary` | Assets configured, requests made, new spikes and assets that failed |
| `credits_exhausted` | Emitted when the key has no credits left, with the reset time when the API gives one |

## Configuration

| Parameter | Type | Default | Description |
|-----------|------|---------|-------------|
| `api_key` | string | "" | Your AssetFeed API key, required |
| `assets` | array | bitcoin, ethereum, solana | Assets to watch as `{"class": "crypto", "identifier": "bitcoin"}`, 1 to 10 of them |
| `days` | integer | 7 | Days of history to read (3, 7, 14, 30, 90, 180 or 365). Keep 7 with a free key |
| `spike_ratio` | number | 3 | Times above the recent average that counts as a spike |
| `min_mentions` | integer | 50 | Smallest latest-day count that can be a spike |
| `min_baseline_days` | integer | 4 | Fewest earlier days with data needed to judge the latest day |

The class is one of `crypto`, `stock`, `etf`, `forex` or `commodity`. The
identifier is a coin or commodity slug such as `bitcoin`, a ticker such as
`AAPL`, or a forex pair such as `EUR-USD`.

The default schedule in `config.json` is `0 9 * * *`, once a day. The series is
daily, so running more often only repeats the same data.

## Requests per Run

The schedule and the number of assets decide how many requests the bot makes.

```
requests per run    = number of assets
requests per month  = runs per month x number of assets
```

With the defaults, a run makes one request for each of the three assets, and a
daily schedule means about thirty runs a month. See the
[pricing page](https://assetfeed.com/pricing) for what a request costs on your
plan and how many credits it includes, and the
[API page](https://assetfeed.com/market-data/api) for the request details.
To make fewer requests, watch fewer assets or run less often.

## When Credits Run Out

When the key has no credits left, the bot stops at once without sending more
requests, emits a `credits_exhausted` metric and ends the run with this error.

```
AssetFeed credits for this period are used up. They reset on 2027-01-01T00:00:00Z. The bot is working and resumes after the reset.
```

Nothing is broken. The next scheduled run after the reset works again by itself.

## Other Errors

| Situation | What the bot does |
|-----------|-------------------|
| `api_key` missing or malformed | Ends with an error before any request |
| Key rejected by the API | Stops after one request and asks you to check `api_key` |
| `days` is more history than the key allows | Stops after one request and asks you to lower `days` |
| Rate limit reached | Stops and asks you to run again later or watch fewer assets |
| Unknown asset | Skips that asset, reports it in the run result and carries on |
| Every asset failed | Ends with an error that lists the failures |

Redirects are not followed, so the key cannot be forwarded to another host.

## Queries

```bash
the0 bot query <bot_id> /spikes
the0 bot query <bot_id> /spikes --params '{"identifier": "bitcoin"}'
the0 bot query <bot_id> /status
```

`/status` never returns the API key.

## Running Locally

```bash
pip install -r requirements.txt
python main.py
```

For a local run the key can come from the `ASSETFEED_API_KEY` environment
variable, set only for that command. On a deployed bot it always comes from the
config.

## Running the Tests

The tests never touch the network.

```bash
python -m unittest
```

## Deploying

```bash
the0 custom-bot deploy
```

## Example Output

```json
{"_metric": "mention_level", "class": "crypto", "identifier": "bitcoin", "status": "spike", "date": "2026-12-20", "age_days": 2, "value": 1840, "baseline_mean": 520.33, "baseline_days": 6, "ratio": 3.54}
{"_metric": "mention_spike", "class": "crypto", "identifier": "bitcoin", "status": "spike", "date": "2026-12-20", "age_days": 2, "value": 1840, "baseline_mean": 520.33, "baseline_days": 6, "ratio": 3.54}
{"_metric": "mention_level", "class": "crypto", "identifier": "ethereum", "status": "normal", "date": "2026-12-20", "age_days": 2, "value": 610, "baseline_mean": 575.0, "baseline_days": 6, "ratio": 1.06}
{"_metric": "run_summary", "assets": 3, "requests": 3, "spikes": 1, "failed": 0}
```
