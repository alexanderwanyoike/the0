/**
 * Hyperliquid alert logic
 * =======================
 * Pure functions that turn Hyperliquid perp asset contexts into the0 metrics.
 * They are kept separate from main.ts so the checks can run on their own.
 */

import type { PerpAssetContext } from "@siebly/hyperliquid-api";

export interface MarketSnapshot {
  coin: string;
  mark_px: number;
  mid_px: number | null;
  oracle_px: number;
  prev_day_px: number;
  change_24h_pct: number;
  funding_hourly_pct: number;
  funding_annualised_pct: number;
  premium_pct: number | null;
  open_interest: number;
  open_interest_usd: number;
  day_volume_usd: number;
  updated_at: string;
}

export interface Alert {
  coin: string;
  type: string;
  value: number;
  threshold: number;
  message: string;
  severity: "low" | "medium" | "high";
}

export interface AlertThresholds {
  funding_alert_hourly_pct: number;
  price_move_alert_pct: number;
}

const HOURS_PER_YEAR = 24 * 365;

export function round(value: number, decimals: number): number {
  const factor = 10 ** decimals;
  return Math.round(value * factor) / factor;
}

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

function severityFor(value: number, threshold: number): Alert["severity"] {
  const ratio = threshold > 0 ? Math.abs(value) / threshold : 1;
  return ratio >= 3 ? "high" : ratio >= 2 ? "medium" : "low";
}

/**
 * Funding alert: fires when the absolute hourly funding rate reaches the
 * threshold. Positive funding means longs pay shorts.
 */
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

/**
 * Price move alert: fires when the mark price has moved by at least the
 * threshold against the previous day's price.
 */
export function checkPriceMoveAlert(
  snapshot: MarketSnapshot,
  thresholds: AlertThresholds
): Alert | null {
  const change = snapshot.change_24h_pct;
  if (Math.abs(change) < thresholds.price_move_alert_pct) {
    return null;
  }
  const direction = change >= 0 ? "up" : "down";
  return {
    coin: snapshot.coin,
    type: "price_" + direction + "_24h",
    value: change,
    threshold: thresholds.price_move_alert_pct,
    message:
      snapshot.coin +
      " is " +
      direction +
      " " +
      Math.abs(change).toFixed(2) +
      "% over 24 hours at " +
      snapshot.mark_px,
    severity: severityFor(change, thresholds.price_move_alert_pct),
  };
}

/**
 * Keeps repeated alerts for the same coin and type quiet for a cooldown
 * period, so a rate that stays above the threshold does not alert every tick.
 */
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
