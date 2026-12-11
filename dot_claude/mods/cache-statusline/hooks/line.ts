import type { Palette, Rgb, Snapshot } from "../types";
import { formatDuration, formatUsd, resendCost, ttlMs } from "./cost";

const paint = ([r, g, b]: Rgb, text: string) => `\x1b[38;2;${r};${g};${b}m${text}\x1b[0m`;

export const cacheLine = (
  snap: Snapshot,
  at: number,
  isWorking: boolean,
  { colors, thresholds, barCells, separator }: Palette
): string | null => {
  if (snap.expiresAt === null) {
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

  const remainingMs = snap.expiresAt - at;
  const cost = snap.model === null ? null : resendCost(snap.model, snap.contextTokens, snap.ttl);

  if (snap.rewritten || remainingMs <= 0) {
    const state = snap.rewritten ? "expired (history rewritten)" : `expired ${formatDuration(-remainingMs)} ago`;
    const head = `${icon}${paint(colors.red, label)} ${bar(100, colors.red)} ${paint(colors.red, state)}`;

    return cost === null ? head : head + costPart(cost.cold, `warm ${formatUsd(cost.warm)}`);
  }

  const elapsedPercent = Math.floor(((ttlMs(snap.ttl) - remainingMs) / ttlMs(snap.ttl)) * 100);
  const color = colorForPercent(elapsedPercent);
  const miss =
    snap.missCauses === null ? "" : paint(colors.gray, ` (recached: ${snap.missCauses.join(", ").replace(/_/g, " ")})`);
  const head = `${icon}${paint(color, label)} ${bar(elapsedPercent, color)} ${paint(color, formatDuration(remainingMs))}${miss}`;

  return cost === null ? head : head + costPart(cost.warm, `cold ${formatUsd(cost.cold)}`);
};
