/**
 * Hyperliquid Funding Alerts Bot
 * ==============================
 * A realtime bot that watches Hyperliquid perpetual markets and emits
 * funding rate and price alerts.
 *
 * Data comes from the Hyperliquid info API and WebSocket through the
 * @siebly/hyperliquid-api SDK. Only public market data is read, so the bot
 * needs no wallet, private key or API key.
 *
 * Flow:
 * - REST getPerpAssetContexts() loads the universe and a first snapshot
 * - WebSocket activeAssetCtx pushes keep each watched coin up to date
 * - Every emit_interval_ms the bot emits one market metric per coin and
 *   checks the funding and price move thresholds
 * - REST is polled again if the WebSocket has gone quiet, so a dropped
 *   stream never leaves the bot on stale data
 *
 * Metrics emitted:
 * - market: mark, mid and oracle price, 24h change, funding, premium, open interest
 * - alert: funding rate or 24h price move beyond its threshold
 *
 * State Usage:
 * - latest_markets: the most recent snapshot per coin, for the query endpoints
 * - alert_count: total alerts emitted
 * - recent_alerts: the last alerts, newest last
 */

import { parse, metric, sleep, success, state } from "the0-node";
import {
  RestClient,
  WebsocketClient,
  type PerpAssetContext,
} from "@siebly/hyperliquid-api";
import pino from "pino";
import {
  AlertCooldown,
  checkFundingAlert,
  checkPriceMoveAlert,
  toSnapshot,
  type Alert,
  type MarketSnapshot,
} from "./alerts";

const logger = pino({
  level: "info",
});

interface BotConfig {
  coins?: string[];
  testnet?: boolean;
  funding_alert_hourly_pct?: number;
  price_move_alert_pct?: number;
  emit_interval_ms?: number;
  alert_cooldown_ms?: number;
  run_seconds?: number;
}

const RECENT_ALERTS_LIMIT = 50;

async function main(): Promise<void> {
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

  logger.info(
    { botId: id, coins, network: testnet ? "testnet" : "mainnet", thresholds },
    "Bot started"
  );

  // Resolve the watched coins against the perp universe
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
  ws.on("exception", (event) => {
    logger.warn({ error: JSON.stringify(event.data ?? event.channel ?? "") }, "WebSocket exception");
  });

  await ws.subscribe(watched.map((coin) => ({ type: "activeAssetCtx" as const, coin })));

  let alertCount = state.get<number>("alert_count", 0) ?? 0;
  let recentAlerts = state.get<Alert[]>("recent_alerts", []) ?? [];
  const startedAt = Date.now();
  let stopping = false;

  const stop = () => {
    stopping = true;
  };
  process.on("SIGTERM", stop);
  process.on("SIGINT", stop);

  const refreshFromRest = async () => {
    const [freshMeta, freshContexts] = await rest.getPerpAssetContexts();
    for (const coin of watched) {
      const index = freshMeta.universe.findIndex((asset) => asset.name === coin);
      if (index !== -1) {
        latest.set(coin, freshContexts[index]);
      }
    }
  };

  while (!stopping) {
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

    const snapshots: Record<string, MarketSnapshot> = {};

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

    state.set("latest_markets", snapshots);
    state.set("alert_count", alertCount);
    state.set("recent_alerts", recentAlerts);
    state.set("last_update", new Date().toISOString());

    // Sleep in short steps so a stop signal is handled promptly
    const wakeAt = Date.now() + emitInterval;
    while (!stopping && Date.now() < wakeAt) {
      await sleep(Math.min(500, Math.max(0, wakeAt - Date.now())));
    }
  }

  ws.close();
  logger.info({ botId: id, alertCount }, "Bot stopped");
  success("Bot stopped", { alerts: alertCount, coins: watched });
}

export { main };
