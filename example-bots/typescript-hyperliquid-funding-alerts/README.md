# Hyperliquid Funding Alerts Bot

A realtime bot that watches Hyperliquid perpetual markets and raises alerts
when funding rates or 24 hour price moves pass a threshold. It reads public
market data through the [`@siebly/hyperliquid-api`](https://www.npmjs.com/package/@siebly/hyperliquid-api)
TypeScript SDK, so it needs no wallet, private key or API key.

## What It Does

This bot runs continuously and:
1. Loads the perpetual universe and a first snapshot over REST with `getPerpAssetContexts()`
2. Subscribes to the `activeAssetCtx` WebSocket channel for each watched coin
3. Emits a `market` metric per coin at a configurable interval
4. Emits an `alert` metric when hourly funding or the 24 hour mark price move crosses its threshold
5. Falls back to REST polling if the WebSocket stream goes quiet
6. Stores the latest snapshots and recent alerts in state for the query endpoints

Positive funding means longs pay shorts, and negative funding means shorts
pay longs. The default funding threshold of 0.00125% per hour is the
baseline rate on Hyperliquid.

## Metrics Emitted

| Metric | Description |
|--------|-------------|
| `market` | Mark, mid and oracle price, 24h change, hourly and annualised funding, premium, open interest and daily volume |
| `alert` | Funding rate or 24h price move beyond its threshold, with severity |

## Configuration

| Parameter | Type | Default | Description |
|-----------|------|---------|-------------|
| `coins` | array | ["BTC", "ETH", "SOL"] | Hyperliquid perpetual coins to watch |
| `testnet` | boolean | false | Read Hyperliquid testnet market data instead of mainnet |
| `funding_alert_hourly_pct` | number | 0.00125 | Absolute hourly funding rate in percent that triggers a funding alert |
| `price_move_alert_pct` | number | 5 | Absolute 24 hour mark price change in percent that triggers a price alert |
| `emit_interval_ms` | number | 10000 | Milliseconds between market metric updates |
| `alert_cooldown_ms` | number | 300000 | Milliseconds before the same alert for the same coin can fire again |

## Queries

```bash
the0 bot query <bot_id> /markets
the0 bot query <bot_id> /markets --params '{"coin": "BTC"}'
the0 bot query <bot_id> /funding
the0 bot query <bot_id> /alerts
the0 bot query <bot_id> /statistics
```

| Query | Description |
|-------|-------------|
| `/markets` | Latest snapshot for each watched coin, optionally filtered by coin |
| `/funding` | Watched coins ranked by absolute hourly funding rate |
| `/alerts` | Recent alerts and the total alert count |
| `/statistics` | Configuration summary and last update time |

## Running Locally

```bash
yarn install
yarn build

export BOT_ID=local-hyperliquid-funding-alerts
export BOT_CONFIG='{"coins":["BTC","ETH","SOL"]}'
export STATE_DIR=/tmp/hyperliquid-funding-alerts
node -e "require('./main.js').main()"
```

## Deploying

```bash
yarn install
yarn build
the0 custom-bot deploy
```

## Example Output

```json
{"_metric":"market","coin":"BTC","mark_px":46093,"mid_px":46090.5,"oracle_px":46107.9,"prev_day_px":43812,"change_24h_pct":5.206,"funding_hourly_pct":0.001116,"funding_annualised_pct":9.78,"premium_pct":-0.0367,"open_interest":46397.913,"open_interest_usd":2138619003.91,"day_volume_usd":3790917185.15,"updated_at":"2026-12-17T20:54:32.986Z","timestamp":"2026-12-17T20:54:32.986Z"}
{"_metric":"alert","coin":"BTC","type":"price_up_24h","value":5.206,"threshold":5,"message":"BTC is up 5.21% over 24 hours at 46093","severity":"low","total_alerts":1,"timestamp":"2026-12-17T20:54:32.987Z"}
{"_metric":"market","coin":"ETH","mark_px":1488.14,"mid_px":1488.15,"oracle_px":1488.69,"prev_day_px":1353.6,"change_24h_pct":9.939,"funding_hourly_pct":0.000879,"funding_annualised_pct":7.7,"premium_pct":-0.0329,"open_interest":787030.1062,"open_interest_usd":1171210982.24,"day_volume_usd":1425232062.87,"updated_at":"2026-12-17T20:54:32.987Z","timestamp":"2026-12-17T20:54:32.987Z"}
{"_metric":"market","coin":"SOL","mark_px":57.95,"mid_px":57.9465,"oracle_px":57.975,"prev_day_px":53.901,"change_24h_pct":7.512,"funding_hourly_pct":0.00125,"funding_annualised_pct":10.95,"premium_pct":-0.0483,"open_interest":4768768.36,"open_interest_usd":276350126.46,"day_volume_usd":208605548.97,"updated_at":"2026-12-17T20:54:32.987Z","timestamp":"2026-12-17T20:54:32.987Z"}
{"_metric":"alert","coin":"SOL","type":"funding_longs_pay_shorts","value":0.00125,"threshold":0.00125,"message":"SOL hourly funding is 0.00125% (10.95% annualised), longs pay shorts","severity":"low","total_alerts":3,"timestamp":"2026-12-17T20:54:32.987Z"}
```
