import { atom, read, update } from "claude-code";
import type { Register, SessionMeasureInput } from "claude-code";

import type { Palette, Snapshot } from "../types";
import { cacheLine } from "./line";

const TICK_MS = 1000;

const EMPTY: Snapshot = {
  expiresAt: null,
  ttl: "5m",
  model: null,
  contextTokens: 0,
  rewritten: false,
  missCauses: null,
};

// A reload keeps the value the old code stored. The field names change the shape by themselves,
// so add a version to it when a field keeps its name but changes its type.
const snapshot = atom({ plugin: "cache-statusline", key: "snapshot" } as const, EMPTY, {
  shape: Object.keys(EMPTY).join(","),
});
const tick = atom({ plugin: "cache-statusline", key: "tick" } as const, 0);
const palette = atom({ plugin: "cache-statusline", key: "palette" } as const, null);

const PALETTE_PATH = ".claude/statusline-palette.json";

const measured = (
  current: Snapshot,
  { promptCache, context }: Pick<SessionMeasureInput, "promptCache" | "context">
): Snapshot => {
  if (promptCache === undefined) {
    return current;
  }

  return {
    ...current,
    expiresAt: promptCache.expiresAt ?? current.expiresAt,
    ttl: promptCache.ttl,
    contextTokens: promptCache.recacheTokens ?? context.tokens ?? current.contextTokens,
    // The engine leaves recacheTokens out from a rewrite of the conversation to the next response.
    rewritten: promptCache.expiresAt !== undefined && promptCache.recacheTokens === undefined,
  };
};

export const register: Register = (on) => {
  on("session.start", { isInteractive: true }, async ($, e, next) => {
    const loaded = JSON.parse(await $.fs.read(`${await $.env.get("HOME")}/${PALETTE_PATH}`)) as Palette;
    await update($, palette, () => loaded);
    $.clock.every(TICK_MS, async () => {
      const at = await $.clock.now();
      await update($, tick, () => at);
    });

    return next(e);
  });

  on("session.measure", async ($, e, next) => {
    if (e.changed.includes("promptCache") || e.changed.includes("context")) {
      await update($, snapshot, (current) => measured(current, e));
    }

    return next(e);
  }).catch(($, e, next) => next(e));

  on("turn.step", async function* ($, e, next) {
    const result = yield* next(e);

    if (e.agentId === undefined && result.usage !== null) {
      const { usage } = result;
      const recached = usage.cache_creation_input_tokens > usage.cache_read_input_tokens;
      const now = await $.session.usage();
      const causes = now.promptCache?.lastMissCauses ?? [];
      await update($, snapshot, (current) => ({
        ...measured(current, now),
        model: usage.model,
        missCauses: recached && causes.length > 0 ? [...causes] : null,
      }));
    }

    return result;
  }).catch(async function* ($, e, next) {
    return yield* next(e);
  });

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
