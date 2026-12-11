import { expect, test } from "claude-code/testing";

import type { Palette, Snapshot } from "../types";
import { formatUsd, priceOf, resendCost } from "../hooks/cost";
import { cacheLine } from "../hooks/line";

const START = 1_000_000;
const SECOND = 1000;
const MINUTE = 60 * SECOND;

const WARM: Snapshot = {
  expiresAt: START + 5 * MINUTE,
  ttl: "5m",
  model: "claude-opus-5-5",
  contextTokens: 200_000,
  rewritten: false,
  missCauses: null,
};

const PALETTE: Palette = {
  colors: { green: [0, 255, 0], yellow: [255, 255, 0], red: [255, 0, 0], gray: [128, 128, 128], gold: [255, 215, 0] },
  thresholds: { warn: 50, critical: 80 },
  barCells: 8,
  separator: " │ ",
};

const plain = (line: string | null) => line?.replace(/\x1b\[[0-9;]*m/g, "") ?? null;

test("キャッシュが有効な間は、残り時間と、今送った場合と失効後に送った場合のコストを表示する", () => {
  expect(plain(cacheLine(WARM, START + 30 * SECOND, false, PALETTE))).toBe(
    "💾 5m: ░░░░░░░░ 4:30 │ 📤 next $0.040 (cold $1.00)"
  );
});

test("TTL を過ぎたら、失効してからの経過時間と、今送った場合のコストを表示する", () => {
  expect(plain(cacheLine(WARM, START + 7 * MINUTE, false, PALETTE))).toBe(
    "💾 5m: ████████ expired 2:00 ago │ 📤 next $1.00 (warm $0.040)"
  );
});

test("TTL のうち経過した割合に応じてバーを埋める", () => {
  expect(plain(cacheLine(WARM, START + 4 * MINUTE, false, PALETTE))).toMatch(/^💾 5m: ██████░░ 1:00 │/);
});

test("配色ファイルの色、バーの幅、区切りで表示する", () => {
  const custom: Palette = { ...PALETTE, colors: { ...PALETTE.colors, green: [1, 2, 3] }, barCells: 4, separator: " | " };
  const line = cacheLine(WARM, START + 30 * SECOND, false, custom);

  expect(line).toContain("\x1b[38;2;1;2;3m5m:");
  expect(plain(line)).toBe("💾 5m: ░░░░ 4:30 | 📤 next $0.040 (cold $1.00)");
});

test("リクエスト中は、残り時間の代わりに refreshing と表示する", () => {
  expect(plain(cacheLine(WARM, START, true, PALETTE))).toBe("💾 5m: ░░░░░░░░ refreshing");
});

test("compact などで会話が書き換えられたら、TTL 内でも失効として扱い、その理由を表示する", () => {
  const snap: Snapshot = { ...WARM, rewritten: true };
  expect(plain(cacheLine(snap, START + SECOND, false, PALETTE))).toMatch(/^💾 5m: ████████ expired \(history rewritten\) │/);
});

test("直前のリクエストがキャッシュを作り直したときは、その原因を残り時間の後に表示する", () => {
  const snap: Snapshot = { ...WARM, missCauses: ["model_changed"] };
  expect(plain(cacheLine(snap, START + 30 * SECOND, false, PALETTE))).toMatch(/^💾 5m: ░░░░░░░░ 4:30 \(recached: model changed\) │/);
});

test("キャッシュされたものがないときは、行を表示しない", () => {
  expect(cacheLine({ ...WARM, expiresAt: null }, START, false, PALETTE)).toBe(null);
});

test("モデルがまだわからないときは、残り時間だけを表示する", () => {
  expect(plain(cacheLine({ ...WARM, model: null }, START, false, PALETTE))).toBe("💾 5m: ░░░░░░░░ 5:00");
});

test("価格表にないモデルでは、残り時間だけを表示する", () => {
  expect(plain(cacheLine({ ...WARM, model: "unknown" }, START, false, PALETTE))).toBe("💾 5m: ░░░░░░░░ 5:00");
});

test("1h TTL では、失効後に送った場合のコストを入力単価の 2 倍で計算する", () => {
  const cost = resendCost("claude-opus-5-5", 200_000, "1h");
  expect(cost && formatUsd(cost.cold)).toBe("$1.60");
});

test("モデル ID が複数の料金に一致するときは、長い方の ID の料金を使う", () => {
  expect(priceOf("claude-fable-5-2", 1)).toEqual({ inputUsdPerMTok: 8, cacheReadUsdPerMTok: 0.2 });
  expect(priceOf("claude-fable-5", 1)).toEqual({ inputUsdPerMTok: 10, cacheReadUsdPerMTok: 1 });
  expect(priceOf("claude-sonnet-5-5", 1)?.cacheReadUsdPerMTok).toBe(0.1);
});

test("Haiku 5.5 は、100k tokens を超えると長文の単価で計算する", () => {
  expect(priceOf("claude-haiku-5-5", 100_000)?.inputUsdPerMTok).toBe(0.1);
  expect(priceOf("claude-haiku-5-5", 100_001)?.inputUsdPerMTok).toBe(0.5);
});
