/**
 * Checks for the alert logic, run with: node --test alerts.test.js
 * (after esbuild alerts.test.ts --bundle --platform=node --outfile=alerts.test.js)
 */

import { test } from "node:test";
import assert from "node:assert/strict";
import type { PerpAssetContext } from "@siebly/hyperliquid-api";
import {
  AlertCooldown,
  checkFundingAlert,
  checkPriceMoveAlert,
  toSnapshot,
} from "./alerts";

const baseCtx: PerpAssetContext = {
  dayBaseVlm: "1000",
  dayNtlVlm: "50000000",
  funding: "0.0000125",
  impactPxs: ["99.9", "100.1"],
  markPx: "100",
  midPx: "100.05",
  openInterest: "2000",
  oraclePx: "100.02",
  premium: "0.0003",
  prevDayPx: "95",
};

const thresholds = { funding_alert_hourly_pct: 0.00125, price_move_alert_pct: 5 };

test("a snapshot converts funding to hourly and annualised percentages", () => {
  const s = toSnapshot("BTC", baseCtx, new Date("2026-01-01T00:00:00Z"));
  assert.equal(s.funding_hourly_pct, 0.00125);
  assert.equal(s.funding_annualised_pct, 10.95);
  assert.equal(s.change_24h_pct, 5.263);
  assert.equal(s.open_interest_usd, 200000);
  assert.equal(s.updated_at, "2026-01-01T00:00:00.000Z");
});

test("funding at the baseline rate raises a longs pay shorts alert", () => {
  const alert = checkFundingAlert(toSnapshot("ETH", baseCtx), thresholds);
  assert.ok(alert);
  assert.equal(alert.type, "funding_longs_pay_shorts");
  assert.equal(alert.severity, "low");
});

test("negative funding raises a shorts pay longs alert", () => {
  const alert = checkFundingAlert(
    toSnapshot("ETH", { ...baseCtx, funding: "-0.00005" }),
    thresholds
  );
  assert.ok(alert);
  assert.equal(alert.type, "funding_shorts_pay_longs");
  assert.equal(alert.severity, "high");
});

test("funding below the threshold raises no alert", () => {
  const alert = checkFundingAlert(
    toSnapshot("SOL", { ...baseCtx, funding: "0.000005" }),
    thresholds
  );
  assert.equal(alert, null);
});

test("a 24 hour move past the threshold raises a price alert", () => {
  const up = checkPriceMoveAlert(toSnapshot("BTC", baseCtx), thresholds);
  assert.ok(up);
  assert.equal(up.type, "price_up_24h");

  const down = checkPriceMoveAlert(
    toSnapshot("BTC", { ...baseCtx, markPx: "90" }),
    thresholds
  );
  assert.ok(down);
  assert.equal(down.type, "price_down_24h");

  const flat = checkPriceMoveAlert(
    toSnapshot("BTC", { ...baseCtx, markPx: "96" }),
    thresholds
  );
  assert.equal(flat, null);
});

test("the cooldown holds back a repeat of the same alert", () => {
  const cooldown = new AlertCooldown(60000);
  const alert = checkFundingAlert(toSnapshot("BTC", baseCtx), thresholds);
  assert.ok(alert);
  assert.equal(cooldown.allow(alert, 1000), true);
  assert.equal(cooldown.allow(alert, 30000), false);
  assert.equal(cooldown.allow(alert, 62000), true);
  assert.equal(cooldown.allow({ ...alert, coin: "ETH" }, 63000), true);
});
