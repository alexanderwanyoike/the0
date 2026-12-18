---
title: "Hyperliquid Funding Alerts"
description: "Build a realtime TypeScript bot that watches Hyperliquid perpetual funding rates and prices"
tags: ["recipes", "typescript", "realtime", "crypto", "alerts"]
order: 2
---

# Hyperliquid Funding Alerts

::: info Community recipe
Thanks to [harbourlark](https://github.com/harbourlark) of
[Siebly](https://github.com/sieblyio), who contributed this bot in
[#523](https://github.com/alexanderwanyoike/the0/pull/523). The full source is in
[`example-bots/typescript-hyperliquid-funding-alerts`](https://github.com/alexanderwanyoike/the0/tree/dev/example-bots/typescript-hyperliquid-funding-alerts).
:::

A perpetual future has no expiry date. To keep its price close to the spot
price, traders on one side pay traders on the other side a funding rate. On
Hyperliquid this payment happens every hour. When the rate is positive, longs
pay shorts. When it is negative, shorts pay longs. A large funding rate shows a
crowded position, and it is a cost for every position on the paying side.

In this recipe you will build a realtime bot that watches a set of Hyperliquid
perpetual markets. It emits a market snapshot for each coin at a fixed interval
and raises an alert when funding or the 24 hour price move passes a threshold.
Along the way you will see how to:

- Declare a realtime bot with a query entrypoint
- Keep the decision logic in pure functions that you can test
- Combine a WebSocket stream with a REST fallback
- Stop a repeated condition from sending an alert on every tick
- Share live state with query handlers while the bot runs
- Save state on every pass, so a stop loses no state

The bot reads only public market data through the
[`@siebly/hyperliquid-api`](https://www.npmjs.com/package/@siebly/hyperliquid-api)
SDK. You do not need a wallet, a private key or an API key to follow along.

## Prerequisites

- Node.js 22 and yarn
- The [the0 CLI](/the0-cli/installation), authenticated against your instance
- Familiarity with the [Node.js quick start](/custom-bot-development/nodejs-quick-start)

## Project Layout

```
typescript-hyperliquid-funding-alerts/
├── bot-config.yaml      # What the bot is and how to run it
├── bot-schema.json      # The configuration users can set
├── config.json          # A ready-to-deploy instance configuration
├── alerts.ts            # Pure functions: snapshots, alert checks, cooldown
├── alerts.test.ts       # Tests for alerts.ts
├── main.ts              # The realtime loop
├── query.ts             # Read-only query handlers
├── package.json
├── tsconfig.json
└── README.md
```

There is no `frontend/` directory. The bot's metrics show up in the default
dashboard, and you can add a [custom frontend](/custom-bot-development/custom-frontends)
later.

## Step 1: Declare the Bot

`bot-config.yaml` tells the platform what kind of bot this is and which files
to run:

```yaml
name: hyperliquid-funding-alerts
description: "Watches Hyperliquid perpetual markets and emits funding rate and price alerts"
version: 1.0.0
author: "the0"
type: realtime
runtime: nodejs22

entrypoints:
  bot: main.js
  query: query.js

schema:
  bot: bot-schema.json

readme: README.md

hasFrontend: false
```

Two choices matter here:

- **`type: realtime`.** Funding and prices change all the time, and the bot
  holds a WebSocket connection open to receive them. A realtime bot starts once
  and runs until someone stops it. See [Bot Types](/custom-bot-development/bot-types)
  for how this compares with a scheduled bot.
- **The entrypoints are JavaScript files.** The source is TypeScript, and the
  build script in `package.json` uses esbuild to bundle each entrypoint with
  its dependencies into one file:

  ```json
  "build": "esbuild main.ts --bundle --platform=node --target=node22 --outfile=main.js && esbuild query.ts --bundle --platform=node --target=node22 --outfile=query.js"
  ```

  Run `yarn build` before you deploy. If you do not, the platform runs an old
  `main.js` or none at all.

## Step 2: Define the Configuration Schema

`bot-schema.json` describes what a user can configure when they deploy an
instance:

```json
{
  "$schema": "http://json-schema.org/draft-07/schema#",
  "type": "object",
  "properties": {
    "coins": { "type": "array", "items": { "type": "string" }, "default": ["BTC", "ETH", "SOL"] },
    "testnet": { "type": "boolean", "default": false },
    "funding_alert_hourly_pct": { "type": "number", "default": 0.00125, "minimum": 0 },
    "price_move_alert_pct": { "type": "number", "default": 5, "minimum": 0.1 },
    "emit_interval_ms": { "type": "number", "default": 10000, "minimum": 1000, "maximum": 300000 },
    "alert_cooldown_ms": { "type": "number", "default": 300000, "minimum": 0 }
  },
  "additionalProperties": false
}
```

The source file also gives each field a description, which is left out here.

- **Thresholds are percentages.** `funding_alert_hourly_pct: 0.00125` means
  0.00125% per hour. This is the baseline rate on Hyperliquid, so the default
  alerts on any coin at or above it. You will see the effect of that in
  [Step 8](#step-8-test-and-run-it-locally).
- **The interval has bounds.** An `emit_interval_ms` below one second would
  flood the logs with metrics, and the schema rejects it at deploy time.
- **Unknown keys are dropped, not rejected.** With `additionalProperties:
  false`, the platform strips keys the schema does not declare before it
  validates. A misspelt `coin` is ignored and the bot falls back to the
  default coins, so check field names carefully.

The sample `config.json` is an instance of this schema plus the fields every
bot instance needs:

```json
{
  "name": "my-hyperliquid-funding-alerts",
  "type": "realtime/hyperliquid-funding-alerts",
  "version": "1.0.0",
  "coins": ["BTC", "ETH", "SOL"],
  "testnet": false,
  "funding_alert_hourly_pct": 0.00125,
  "price_move_alert_pct": 5,
  "emit_interval_ms": 10000,
  "alert_cooldown_ms": 300000
}
```

`type` combines the bot type with the `name` from `bot-config.yaml`. A realtime
instance has no `schedule`.

## Step 3: Turn Market Data into a Snapshot

Hyperliquid sends a perpetual asset context for each coin, with every number as
a string. `alerts.ts` turns one context into the snapshot that the bot emits:

```typescript
const HOURS_PER_YEAR = 24 * 365;

export function toSnapshot(
  coin: string,
  ctx: PerpAssetContext,
  now: Date = new Date()
): MarketSnapshot {
  const mark = Number(ctx.markPx);
  const prevDay = Number(ctx.prevDayPx);
  const fundingHourly = Number(ctx.funding);
  const openInterest = Number(ctx.openInterest);

  return {
    coin,
    mark_px: mark,
    mid_px: ctx.midPx === null ? null : Number(ctx.midPx),
    oracle_px: Number(ctx.oraclePx),
    prev_day_px: prevDay,
    change_24h_pct: prevDay > 0 ? round(((mark - prevDay) / prevDay) * 100, 3) : 0,
    funding_hourly_pct: round(fundingHourly * 100, 6),
    funding_annualised_pct: round(fundingHourly * HOURS_PER_YEAR * 100, 2),
    premium_pct: ctx.premium === null ? null : round(Number(ctx.premium) * 100, 4),
    open_interest: round(openInterest, 6),
    open_interest_usd: round(openInterest * mark, 2),
    day_volume_usd: round(Number(ctx.dayNtlVlm), 2),
    updated_at: now.toISOString(),
  };
}
```

Some details to notice:

- **Units change once, here.** The API gives funding as an hourly fraction
  (`0.0000125`). The snapshot gives it as a percentage per hour and per year,
  so every later step and every dashboard reads the same units.
- **Missing values stay missing.** `midPx` and `premium` can be `null`. The
  snapshot keeps `null` instead of turning it into `0`, because a zero mid
  price would look like a real price.
- **Division by zero is guarded.** A coin with no previous day price reports a
  change of `0` instead of `Infinity`.
- **`now` is a parameter.** The default is the current time, but a test can
  pass a fixed date and check `updated_at` exactly.

## Step 4: Decide When to Alert

Two more pure functions in `alerts.ts` look at a snapshot and return an alert
or `null`. This is the funding check:

```typescript
export function checkFundingAlert(
  snapshot: MarketSnapshot,
  thresholds: AlertThresholds
): Alert | null {
  const rate = snapshot.funding_hourly_pct;
  if (Math.abs(rate) < thresholds.funding_alert_hourly_pct) {
    return null;
  }
  const side = rate >= 0 ? "longs_pay_shorts" : "shorts_pay_longs";
  return {
    coin: snapshot.coin,
    type: "funding_" + side,
    value: rate,
    threshold: thresholds.funding_alert_hourly_pct,
    message:
      snapshot.coin +
      " hourly funding is " +
      rate.toFixed(5) +
      "% (" +
      snapshot.funding_annualised_pct.toFixed(2) +
      "% annualised), " +
      (rate >= 0 ? "longs pay shorts" : "shorts pay longs"),
    severity: severityFor(rate, thresholds.funding_alert_hourly_pct),
  };
}
```

`checkPriceMoveAlert` has the same shape. It compares `change_24h_pct` with
`price_move_alert_pct` and returns `price_up_24h` or `price_down_24h`. Both
checks use the absolute value, so one threshold covers both directions, and the
alert `type` says which direction it was.

Severity comes from how far past the threshold the value is:

```typescript
function severityFor(value: number, threshold: number): Alert["severity"] {
  const ratio = threshold > 0 ? Math.abs(value) / threshold : 1;
  return ratio >= 3 ? "high" : ratio >= 2 ? "medium" : "low";
}
```

### Hold back repeats with a cooldown

A funding rate can stay above the threshold for hours. If the bot alerted on
every tick, a 10 second interval would give 360 alerts an hour for one coin.
`AlertCooldown` remembers when it last let each alert through:

```typescript
export class AlertCooldown {
  private lastSent = new Map<string, number>();

  constructor(private readonly cooldownMs: number) {}

  allow(alert: Alert, now: number = Date.now()): boolean {
    const key = alert.coin + ":" + alert.type;
    const last = this.lastSent.get(key);
    if (last !== undefined && now - last < this.cooldownMs) {
      return false;
    }
    this.lastSent.set(key, now);
    return true;
  }
}
```

The key is the coin and the alert type together. A BTC funding alert does not
hold back an ETH funding alert, and a BTC price alert does not hold back a BTC
funding alert. With the default of 5 minutes, a condition that does not change
sends one alert every 5 minutes, not one on every tick.

## Step 5: Connect to Hyperliquid

`main.ts` starts by reading the config with defaults that match the schema, and
creating a REST client and a WebSocket client:

```typescript
const { id, config } = parse<BotConfig>();

const coins = (config.coins && config.coins.length > 0 ? config.coins : ["BTC", "ETH", "SOL"]).map(
  (coin) => coin.trim()
);
const testnet = config.testnet === true;
const thresholds = {
  funding_alert_hourly_pct: config.funding_alert_hourly_pct ?? 0.00125,
  price_move_alert_pct: config.price_move_alert_pct ?? 5,
};
const emitInterval = config.emit_interval_ms ?? 10000;
const cooldown = new AlertCooldown(config.alert_cooldown_ms ?? 300000);
const rest = new RestClient({ testnet });
const ws = new WebsocketClient(
  { testnet, connectionTimeout: 10000 },
  { trace() {}, info() {}, error() {} }
);
```

The `??` operator keeps a value of `0`, where `||` would replace it with the
default. That matters for `alert_cooldown_ms`, where `0` is a valid choice that
turns the cooldown off.

### Check the coins first

The bot loads the full perpetual universe and a first snapshot over REST. It
uses that list to check each configured coin before it subscribes to anything:

```typescript
const [meta, contexts] = await rest.getPerpAssetContexts();
const watched: string[] = [];
const latest = new Map<string, PerpAssetContext>();
let lastWsUpdate = 0;

for (const coin of coins) {
  const index = meta.universe.findIndex(
    (asset) => asset.name === coin && !asset.isDelisted
  );
  if (index === -1) {
    logger.warn({ coin }, "Coin is not a listed Hyperliquid perpetual, skipping");
    continue;
  }
  watched.push(coin);
  latest.set(coin, contexts[index]);
}

if (watched.length === 0) {
  throw new Error(
    "None of the configured coins are listed Hyperliquid perpetuals. Check the coins config field."
  );
}
```

A typo in one coin gives a warning and the other coins still run. If no coin
is valid, the bot fails at once with a message that tells the user what to fix.
That is better than a bot that runs and never emits anything.

The REST call also means `latest` has data for every coin before the first
tick, so the first metrics do not wait for the WebSocket.

### Keep each coin current over the WebSocket

```typescript
ws.on("message", (event) => {
  if (event.channel !== "activeAssetCtx") {
    return;
  }
  const { coin, ctx } = event.data;
  if (latest.has(coin) && "funding" in ctx) {
    latest.set(coin, ctx);
    lastWsUpdate = Date.now();
  }
});

await ws.subscribe(watched.map((coin) => ({ type: "activeAssetCtx" as const, coin })));
```

The handler only writes to the `latest` map. It does not emit metrics or check
alerts. The main loop does that at a fixed interval, so the number of metrics
does not depend on how often Hyperliquid sends updates.

The `"funding" in ctx` check makes sure that only a perpetual context reaches
the map. A spot context has no funding field, and the snapshot in Step 3 needs
one.

## Step 6: Write the Loop

The loop runs until the bot gets a stop signal. Each pass has four parts.

### Fall back to REST when the stream is quiet

```typescript
// Fall back to REST when the stream has been silent for three intervals
if (lastWsUpdate !== 0 && Date.now() - lastWsUpdate > emitInterval * 3) {
  try {
    await refreshFromRest();
  } catch (err) {
    logger.warn({ error: (err as Error).message }, "REST refresh failed");
  }
} else if (lastWsUpdate === 0 && Date.now() - startedAt > emitInterval * 3) {
  try {
    await refreshFromRest();
  } catch (err) {
    logger.warn({ error: (err as Error).message }, "REST refresh failed");
  }
}
```

The first branch covers a stream that stopped. The second covers a stream that
never started. In both cases the bot polls REST, so it does not emit the same
old prices for hours. A failed REST call is only logged, because the next pass
will try again.

### Emit metrics and alerts

```typescript
for (const coin of watched) {
  const ctx = latest.get(coin);
  if (!ctx) {
    continue;
  }
  const snapshot = toSnapshot(coin, ctx);
  snapshots[coin] = snapshot;
  metric("market", { ...snapshot });

  for (const alert of [
    checkFundingAlert(snapshot, thresholds),
    checkPriceMoveAlert(snapshot, thresholds),
  ]) {
    if (alert && cooldown.allow(alert)) {
      alertCount++;
      recentAlerts = [...recentAlerts, alert].slice(-RECENT_ALERTS_LIMIT);
      metric("alert", { ...alert, total_alerts: alertCount });
    }
  }
}
```

Each coin gives one `market` metric per pass, and at most one `alert` metric
for each check. See [Metrics](/custom-bot-development/metrics) for how they are
stored and shown on the dashboard.

`recentAlerts` keeps only the last 50 alerts. State is a file on disk, so a
list that grows without a limit would make every read and write slower.

### Save state

```typescript
state.set("latest_markets", snapshots);
state.set("alert_count", alertCount);
state.set("recent_alerts", recentAlerts);
state.set("last_update", new Date().toISOString());
```

The bot writes state on every pass, not only at the end, for two reasons. The
query handlers in [Step 7](#step-7-answer-queries-from-live-state) read these
values while the bot runs. Also, when you stop a realtime bot on the platform,
the runtime kills the process, so code after the loop does not run there. State
that is saved on every pass survives the stop. `alert_count` and
`recent_alerts` are read back at start-up, so the totals continue after a
restart.

### Sleep, but stay ready to stop

```typescript
const stop = () => {
  stopping = true;
};
process.on("SIGTERM", stop);
process.on("SIGINT", stop);

// ...

// Sleep in short steps so a stop signal is handled promptly
const wakeAt = Date.now() + emitInterval;
while (!stopping && Date.now() < wakeAt) {
  await sleep(Math.min(500, Math.max(0, wakeAt - Date.now())));
}
```

This handles a stop when you run the bot yourself, for example with `Ctrl+C`
in [Step 8](#step-8-test-and-run-it-locally). The signal handler only sets a
flag. The loop sees the flag within half a second, leaves the `while` loop,
and runs its clean-up:

```typescript
ws.close();
logger.info({ botId: id, alertCount }, "Bot stopped");
success("Bot stopped", { alerts: alertCount, coins: watched });
```

If the bot slept for the full interval in one call, `Ctrl+C` could wait up to
five minutes with the largest `emit_interval_ms`.

On the platform, this clean-up does not run, because the runtime kills the
process. Do not put work that must happen at the end in this clean-up. Save it
to state on every pass instead.

## Step 7: Answer Queries from Live State

A realtime bot runs its query handlers in a small HTTP server on port 9476,
next to the main loop. The handlers read the state that the loop wrote on its
last pass, so an answer is never older than one interval. For a realtime bot
the SDK does not stop a query handler from writing state, so keep each handler
read-only. Then a query can never change what the loop is doing. See
[Query Handlers](/custom-bot-development/queries) for the details.

`query.ts` registers four handlers. The `/funding` handler ranks the watched
coins by the size of their funding rate:

```typescript
query.handler("/funding", () => {
  const ranked = Object.values(latestMarkets())
    .map((m) => ({
      coin: m.coin,
      funding_hourly_pct: m.funding_hourly_pct,
      funding_annualised_pct: m.funding_annualised_pct,
      mark_px: m.mark_px,
      open_interest_usd: m.open_interest_usd,
    }))
    .sort((a, b) => Math.abs(b.funding_hourly_pct) - Math.abs(a.funding_hourly_pct));

  return {
    funding: ranked,
    last_update: state.get<string | null>("last_update", null),
  };
});
```

The other handlers follow the same pattern:

| Query | Returns |
|-------|---------|
| `/markets` | The latest snapshot for each coin. Add `coin` to filter. The value is changed to uppercase, so `btc` finds `BTC` |
| `/funding` | Coins ranked by absolute hourly funding |
| `/alerts` | The total alert count and the most recent alerts, newest first. Add `limit` to change the default of 10 |
| `/statistics` | The total alert count, the watched coins, the last update and the active configuration |

Every handler that returns market data also returns `last_update`. If the
loop stops, `last_update` stops changing, and the caller can see that the
answer is old.

## Step 8: Test and Run It Locally

Install the dependencies, check the types and build the entrypoints:

```bash
cd example-bots/typescript-hyperliquid-funding-alerts
yarn install
yarn typecheck
yarn build
```

### Run the tests

`alerts.test.ts` uses the built-in Node.js test runner. Bundle it first, the
same way as the entrypoints:

```bash
yarn esbuild alerts.test.ts --bundle --platform=node --outfile=alerts.test.js
node --test alerts.test.js
```

The tests cover the snapshot conversion, funding alerts in both directions, a
rate below the threshold, price moves up and down, and the cooldown. They need
no network, because the functions in `alerts.ts` only use their arguments.

### Run the bot

The runtime normally sets the bot ID, the config, the state directory and the
code directory. Set them yourself and call the exported `main` in the same way
that the runtime does:

```bash
export BOT_ID=local-hyperliquid-funding-alerts
export BOT_CONFIG='{"coins":["BTC","ETH","SOL"],"emit_interval_ms":5000}'
export STATE_DIR=/tmp/hyperliquid-funding-alerts
export CODE_MOUNT_DIR=tmp
node -e "require('./main.js').main()"
```

`CODE_MOUNT_DIR` is where the final result goes. With `tmp`, the bot writes
it to `/tmp/result.json` when it stops.

Each metric is a JSON line. On a quiet day the first pass gives output like
this:

```json
{"_metric":"market","coin":"BTC","mark_px":45870,"mid_px":45853.5,"oracle_px":45888,"prev_day_px":45778,"change_24h_pct":0.201,"funding_hourly_pct":0.00125,"funding_annualised_pct":10.95,"premium_pct":-0.0741,"open_interest":47877.35506,"open_interest_usd":2196134276.6,"day_volume_usd":3699792281.67,"updated_at":"2026-12-18T22:45:47.330Z","timestamp":"2026-12-18T22:45:47.331Z"}
{"_metric":"alert","coin":"BTC","type":"funding_longs_pay_shorts","value":0.00125,"threshold":0.00125,"message":"BTC hourly funding is 0.00125% (10.95% annualised), longs pay shorts","severity":"low","total_alerts":1,"timestamp":"2026-12-18T22:45:47.331Z"}
```

All three coins sat at the 0.00125% baseline, so each one raised a funding
alert on the first pass. With the default cooldown, each will alert again
every 5 minutes for as long as funding stays there. See
[Going Further](#going-further) for how to make the alerts quieter.

Press `Ctrl+C` to stop. The bot closes the WebSocket, logs `Bot stopped` and
writes its result.

### Query it while it runs

In a second terminal, start the query server on a free port against the same
state directory, then call it with curl:

```bash
cd example-bots/typescript-hyperliquid-funding-alerts
BOT_TYPE=realtime THE0_QUERY_PORT=19476 STATE_DIR=/tmp/hyperliquid-funding-alerts \
  BOT_CONFIG='{"coins":["BTC","ETH","SOL"]}' node query.js
```

```bash
curl -s 'http://localhost:19476/funding'
curl -s 'http://localhost:19476/alerts?limit=2'
curl -s 'http://localhost:19476/markets?coin=btc'
```

## Step 9: Deploy

Build, deploy the custom bot, then deploy an instance of it from `config.json`:

```bash
yarn build
the0 custom-bot deploy
the0 bot deploy config.json
```

The instance starts at once and runs until you stop it. Follow its logs and
query it:

```bash
the0 bot logs <bot_id> -w
the0 bot query <bot_id> /funding
the0 bot query <bot_id> /markets --params '{"coin": "BTC"}'
the0 bot query <bot_id> /alerts
the0 bot query <bot_id> /statistics
```

Set `testnet` to `true` in the instance config to read Hyperliquid testnet
data instead.

## Going Further

- **Make the alerts quieter.** Hyperliquid funding often sits at the 0.00125%
  baseline, and the default threshold alerts at that level. Set
  `funding_alert_hourly_pct` to a value above the baseline, for example
  `0.005`, to alert only when funding is four times the baseline. You can also
  change `AlertCooldown` so that a condition alerts once when it starts and
  again only after it has ended.
- **Watch more markets.** Add coins to `coins`. Each coin gets its own
  subscription and its own metrics.
- **Act on the alerts.** The `@siebly/hyperliquid-api` SDK can also place
  orders. That needs an API wallet and a private key, so store the key in the
  instance config, never log it, and try it on testnet first.
- **Add a funding dashboard.** The `market` metrics carry everything a funding
  table or chart needs. See [Custom Frontends](/custom-bot-development/custom-frontends).
- **Write more tests.** The alert logic is pure, so a new rule in `alerts.ts`
  is easy to test before it runs against live data. See
  [Testing](/custom-bot-development/testing).
