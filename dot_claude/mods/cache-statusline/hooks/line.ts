import type { Palette, Rgb, Snapshot } from "../types";
import { formatDuration, formatUsd, resendCost, ttlMs } from "./cost";

const paint = ([r, g, b]: Rgb, text: string) => `\x1b[38;2;${r};${g};${b}m${text}\x1b[0m`;

const reasonLabel = { "model-switch": "expired (model switch)", compact: "expired (compact)" } as const;

export const cacheLine = (
  snap: Snapshot,
  at: number,
  isWorking: boolean,
  { colors, thresholds, barCells, separator }: Palette
): string | null => {
  if (snap.cacheStartedAt === null || snap.model === null || snap.ttl === "off") {
    return null;
  }

  const colorForPercent = (percent: number): Rgb =>
    percent < thresholds.warn ? colors.green : percent < thresholds.critical ? colors.yellow : colors.red;

  const bar = (percent: number, color: Rgb) => {
    const filled = Math.min(barCells, Math.max(0, Math.floor((percent * barCells) / 100)));

    return paint(color, "█".repeat(filled)) + paint(colors.gray, "░".repeat(barCells - filled));
  };

  const icon = paint(colors.gray, "💾 ");
  const costPart = (next: number, other: string) =>
    `${paint(colors.gray, separator)}${paint(colors.gray, "📤 next ")}${paint(colors.gold, formatUsd(next))}${paint(colors.gray, ` (${other})`)}`;
  const label = `${snap.ttl}:`;

  if (isWorking) {
    return `${icon}${paint(colors.gray, label)} ${bar(0, colors.gray)} ${paint(colors.gray, "refreshing")}`;
  }

  const elapsedMs = at - snap.cacheStartedAt;
  const remainingMs = ttlMs(snap.ttl) - elapsedMs;
  const cost = resendCost(snap.model, snap.contextTokens, snap.ttl);

  if (snap.coldReason !== null || remainingMs <= 0) {
    const state =
      snap.coldReason === null ? `expired ${formatDuration(-remainingMs)} ago` : reasonLabel[snap.coldReason];
    const head = `${icon}${paint(colors.red, label)} ${bar(100, colors.red)} ${paint(colors.red, state)}`;

    return cost === null ? head : head + costPart(cost.cold, `warm ${formatUsd(cost.warm)}`);
  }

  const elapsedPercent = Math.floor((elapsedMs / ttlMs(snap.ttl)) * 100);
  const color = colorForPercent(elapsedPercent);
  const head = `${icon}${paint(color, label)} ${bar(elapsedPercent, color)} ${paint(color, formatDuration(remainingMs))}`;

  return cost === null ? head : head + costPart(cost.warm, `cold ${formatUsd(cost.cold)}`);
};
