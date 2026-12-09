import type { Ttl } from "../types";

type Price = { inputUsdPerMTok: number; cacheReadUsdPerMTok: number };
type ModelPrice = Price & { longContext?: { aboveTokens: number; price: Price } };

/** Prices follow the claude-api skill's table, cached 2026-11-03. */
const PRICES: Record<string, ModelPrice> = {
  "fable-5-2": { inputUsdPerMTok: 8, cacheReadUsdPerMTok: 0.2 },
  "mythos-5-2": { inputUsdPerMTok: 8, cacheReadUsdPerMTok: 0.2 },
  "fable-5-1": { inputUsdPerMTok: 10, cacheReadUsdPerMTok: 0.25 },
  "mythos-5-1": { inputUsdPerMTok: 10, cacheReadUsdPerMTok: 0.25 },
  "fable-5": { inputUsdPerMTok: 10, cacheReadUsdPerMTok: 1 },
  "mythos-5": { inputUsdPerMTok: 10, cacheReadUsdPerMTok: 1 },
  "opus-5-5": { inputUsdPerMTok: 4, cacheReadUsdPerMTok: 0.2 },
  "opus-5": { inputUsdPerMTok: 5, cacheReadUsdPerMTok: 0.5 },
  "opus-4": { inputUsdPerMTok: 5, cacheReadUsdPerMTok: 0.5 },
  "sonnet-5-5": { inputUsdPerMTok: 2, cacheReadUsdPerMTok: 0.1 },
  "sonnet-5": { inputUsdPerMTok: 2, cacheReadUsdPerMTok: 0.2 },
  "sonnet-4": { inputUsdPerMTok: 3, cacheReadUsdPerMTok: 0.3 },
  "haiku-5-5": {
    inputUsdPerMTok: 0.1,
    cacheReadUsdPerMTok: 0.01,
    longContext: { aboveTokens: 100_000, price: { inputUsdPerMTok: 0.5, cacheReadUsdPerMTok: 0.05 } },
  },
  "haiku-4": { inputUsdPerMTok: 1, cacheReadUsdPerMTok: 0.1 },
};

const WRITE_MULTIPLIER: Record<Exclude<Ttl, "off">, number> = { "5m": 1.25, "1h": 2 };
const TTL_MS: Record<Ttl, number> = { "5m": 5 * 60_000, "1h": 60 * 60_000, off: 0 };
const TOKENS_PER_MTOK = 1_000_000;

export const ttlMs = (ttl: Ttl): number => TTL_MS[ttl];

export const priceOf = (model: string, tokens: number): Price | null => {
  const [, price] =
    Object.entries(PRICES)
      .filter(([id]) => model.includes(id))
      .sort(([a], [b]) => b.length - a.length)[0] ?? [];

  if (price === undefined) {
    return null;
  }

  const { longContext, ...base } = price;

  return longContext !== undefined && tokens > longContext.aboveTokens ? longContext.price : base;
};

export const resendCost = (
  model: string,
  tokens: number,
  ttl: Exclude<Ttl, "off">
): { cold: number; warm: number } | null => {
  const price = priceOf(model, tokens);

  if (price === null) {
    return null;
  }

  const mtok = tokens / TOKENS_PER_MTOK;

  return {
    cold: mtok * price.inputUsdPerMTok * WRITE_MULTIPLIER[ttl],
    warm: mtok * price.cacheReadUsdPerMTok,
  };
};

export const formatUsd = (usd: number): string =>
  usd >= 1 ? `$${usd.toFixed(2)}` : `$${usd.toFixed(3)}`;

export const formatDuration = (ms: number): string => {
  const total = Math.max(0, Math.floor(ms / 1000));
  const minutes = Math.floor(total / 60);
  const seconds = total % 60;

  if (minutes > 60) {
    return `${Math.floor(minutes / 60)}h${String(minutes % 60).padStart(2, "0")}m`;
  }

  return `${minutes}:${String(seconds).padStart(2, "0")}`;
};
