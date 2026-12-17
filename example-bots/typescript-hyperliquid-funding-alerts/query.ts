/**
 * Hyperliquid Funding Alerts Query Handlers
 * =========================================
 * Read-only views of the latest market snapshots and alerts.
 *
 * These handlers can be executed via:
 *   - CLI: the0 bot query <bot_id> /markets
 *   - API: POST /bot/:id/query
 *
 * Available queries:
 *   /markets    - Latest snapshot for each watched coin (optional ?coin=BTC)
 *   /funding    - Watched coins ranked by absolute hourly funding rate
 *   /alerts     - Recent alerts and the total alert count
 *   /statistics - Bot configuration summary and last update time
 */

import { query, state } from "the0-node";
import type { Alert, MarketSnapshot } from "./alerts";

function latestMarkets(): Record<string, MarketSnapshot> {
  return state.get<Record<string, MarketSnapshot>>("latest_markets", {}) ?? {};
}

/**
 * Get the latest market snapshot per coin.
 *
 * Query params:
 *   coin: Optional coin to filter on, for example BTC
 */
query.handler("/markets", (req) => {
  const markets = latestMarkets();
  const coin = req.get("coin");
  const selected = coin
    ? Object.values(markets).filter((m) => m.coin === coin.toUpperCase())
    : Object.values(markets);

  if (selected.length === 0) {
    return {
      status: "no_data",
      message: "No market data available yet",
    };
  }

  return {
    markets: selected,
    last_update: state.get<string | null>("last_update", null),
  };
});

/**
 * Get watched coins ranked by absolute hourly funding rate, highest first.
 */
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

/**
 * Get recent alerts.
 *
 * Query params:
 *   limit: Maximum number of alerts to return (default 10)
 */
query.handler("/alerts", (req) => {
  const limit = Math.max(1, parseInt(req.get("limit", "10") || "10", 10) || 10);
  const recent = state.get<Alert[]>("recent_alerts", []) ?? [];

  return {
    total_alerts: state.get<number>("alert_count", 0) ?? 0,
    alerts: recent.slice(-limit).reverse(),
  };
});

/**
 * Get bot statistics and configuration.
 */
query.handler("/statistics", () => {
  const config = query.getConfig();

  return {
    total_alerts: state.get<number>("alert_count", 0) ?? 0,
    watched_coins: Object.keys(latestMarkets()),
    last_update: state.get<string | null>("last_update", null),
    config: {
      coins: config.coins ?? ["BTC", "ETH", "SOL"],
      network: config.testnet === true ? "testnet" : "mainnet",
      funding_alert_hourly_pct: config.funding_alert_hourly_pct ?? 0.00125,
      price_move_alert_pct: config.price_move_alert_pct ?? 5,
      emit_interval_ms: config.emit_interval_ms ?? 10000,
      alert_cooldown_ms: config.alert_cooldown_ms ?? 300000,
    },
  };
});

// Run query system
query.run();
