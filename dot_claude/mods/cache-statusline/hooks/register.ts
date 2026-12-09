import { atom, read, update } from "claude-code";
import type { EngineInterface as Engine, Register, SessionRateLimit } from "claude-code";

import type { ColdReason, Palette, Snapshot, Ttl } from "../types";
import { cacheLine } from "./line";

const TICK_MS = 1000;
const SECOND_MS = 1000;
const FULL_PERCENT = 100;

const EMPTY: Snapshot = { cacheStartedAt: null, model: null, contextTokens: 0, ttl: "5m", coldReason: null };

// A reload keeps the value the old code stored. The field names change the shape by themselves,
// so add a version to it when a field keeps its name but changes its type.
const snapshot = atom({ plugin: "cache-statusline", key: "snapshot" } as const, EMPTY, {
  shape: Object.keys(EMPTY).join(","),
});
const tick = atom({ plugin: "cache-statusline", key: "tick" } as const, 0);
const palette = atom({ plugin: "cache-statusline", key: "palette" } as const, null);

const PALETTE_PATH = ".claude/statusline-palette.json";

const isTtl = (value: unknown): value is "5m" | "1h" => value === "5m" || value === "1h";

/** Follows the order in which Claude Code itself resolves the main conversation's TTL. */
const resolveTtl = async ($: Engine, rateLimits: readonly SessionRateLimit[]): Promise<Ttl> => {
  if (await $.env.get("DISABLE_PROMPT_CACHING")) {
    return "off";
  }

  if (await $.env.get("FORCE_PROMPT_CACHING_5M")) {
    return "5m";
  }

  const fromEnv = await $.env.get("CLAUDE_CODE_PROMPT_CACHE_TTL");

  if (isTtl(fromEnv)) {
    return fromEnv;
  }

  const settings = (await $.settings.read()) as Record<string, unknown>;

  if (isTtl(settings.promptCacheTtl)) {
    return settings.promptCacheTtl;
  }

  if (await $.env.get("ENABLE_PROMPT_CACHING_1H")) {
    return "1h";
  }

  const isCloud =
    Boolean(await $.env.get("CLAUDE_CODE_USE_BEDROCK")) ||
    Boolean(await $.env.get("CLAUDE_CODE_USE_VERTEX")) ||
    Boolean(await $.env.get("CLAUDE_CODE_USE_FOUNDRY"));

  if (isCloud) {
    return "5m";
  }

  const hasSubscriptionLimits = rateLimits.length > 0;

  if (hasSubscriptionLimits) {
    return rateLimits.every((limit) => limit.percentUsed < FULL_PERCENT) ? "1h" : "5m";
  }

  const usesApiKey = Boolean(await $.env.get("ANTHROPIC_API_KEY"));

  return usesApiKey ? "5m" : "1h";
};

const refreshTtl = async ($: Engine, rateLimits?: readonly SessionRateLimit[]) => {
  const ttl = await resolveTtl($, rateLimits ?? (await $.session.usage()).rateLimits);
  await update($, snapshot, (current) => ({ ...current, ttl }));
};

const invalidate = (current: Snapshot, reason: ColdReason): Snapshot => ({
  ...current,
  coldReason: current.cacheStartedAt === null ? null : reason,
});

export const register: Register = (on) => {
  on("session.start", { isInteractive: true }, async ($, e, next) => {
    const loaded = JSON.parse(await $.fs.read(`${await $.env.get("HOME")}/${PALETTE_PATH}`)) as Palette;
    await update($, palette, () => loaded);
    $.clock.every(TICK_MS, async () => {
      const at = await $.clock.now();
      await update($, tick, () => at);
    });
    await refreshTtl($);

    return next(e);
  });

  on("session.measure", async ($, e, next) => {
    if (e.changed.includes("rateLimits")) {
      await refreshTtl($, e.rateLimits);
    }

    return next(e);
  }).catch(($, e, next) => next(e));

  // Each main-thread request reads, and so restarts, the cache entry from the moment it is sent.
  on("turn.step", async function* ($, e, next) {
    const sentAt = await $.clock.now();
    const result = yield* next(e);

    if (e.agentId === undefined && result.usage !== null) {
      const { usage } = result;
      const contextTokens =
        usage.input_tokens +
        usage.cache_read_input_tokens +
        usage.cache_creation_input_tokens +
        usage.output_tokens;
      await update($, snapshot, (current) => ({
        ...current,
        cacheStartedAt: sentAt,
        model: usage.model,
        contextTokens,
        coldReason: null,
      }));
      await refreshTtl($);
    }

    return result;
  }).catch(async function* ($, e, next) {
    return yield* next(e);
  });

  on("classic.SessionStart", async ($, e, next) => {
    if (e.source === "clear") {
      await update($, snapshot, (current) => ({ ...EMPTY, ttl: current.ttl }));
    }

    if (e.seconds_since_last_response !== undefined) {
      const at = await $.clock.now();
      const seconds = e.seconds_since_last_response;
      await update($, snapshot, (current) => ({
        ...current,
        cacheStartedAt: at - seconds * SECOND_MS,
        model: e.model ?? current.model,
        contextTokens: e.context_tokens ?? current.contextTokens,
      }));
    }

    return next(e);
  }).catch(($, e, next) => next(e));

  on("classic.PostModelSwitch", async ($, e, next) => {
    await update($, snapshot, (current) => ({
      ...invalidate(current, "model-switch"),
      model: e.to_model,
      contextTokens: e.context_tokens || current.contextTokens,
      ttl: e.cache_ttl,
    }));

    return next(e);
  }).catch(($, e, next) => next(e));

  on("classic.PostCompact", async ($, e, next) => {
    const { context } = await $.session.usage();
    await update($, snapshot, (current) => ({
      ...invalidate(current, "compact"),
      contextTokens: context.tokens ?? current.contextTokens,
    }));

    return next(e);
  }).catch(($, e, next) => next(e));

  on("ui.render", { component: "StatusLine" }, async ($, e, next) => {
    // Reading subscribes this drawing, so each tick redraws the row.
    await read($, tick);
    const shared = await read($, palette);
    const line =
      shared === null ? null : cacheLine(await read($, snapshot), await $.clock.now(), e.props.isWorking, shared);

    if (line === null) {
      return next(e);
    }

    const above = e.props.text?.replace(/\n+$/, "");
    const text = above ? `${above}\n${line}` : line;

    return next({ ...e, props: { ...e.props, text } });
  });
};
