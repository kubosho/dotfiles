import { expect, test } from "claude-code/testing";
import type { On } from "claude-code";

const STATUS_LINE = {
  plugin: "cache-statusline",
  surface: "terminal",
  component: "StatusLine",
  props: { text: "line 1\nline 2\n", isManaged: false, isWorking: false, maxRows: 5, columns: 120 },
} as const;

const USAGE = {
  model: "claude-opus-5-5",
  input_tokens: 10,
  output_tokens: 10,
  cache_read_input_tokens: 199_980,
  cache_creation_input_tokens: 0,
};

const PALETTE = {
  colors: { green: [0, 255, 0], yellow: [255, 255, 0], red: [255, 0, 0], gray: [128, 128, 128], gold: [255, 215, 0] },
  thresholds: { warn: 50, critical: 80 },
  barCells: 8,
  separator: " │ ",
};

const stubEngine = (on: On) => {
  on("ui.render", ($, e) => {
    const { Text } = $.ui.resolve(e);
    const props = e.props as { text: string | null };

    // The engine draws the SGR styles in `text`. A Text child refuses them.
    return <Text>{(props.text ?? "").replace(/\x1b\[[0-9;]*m/g, "")}</Text>;
  });
  on("turn.step", async function* (_, e) {
    return { turnId: e.turnId, index: e.index, answer: "", toolUses: [], stopReason: "end_turn", usage: USAGE };
  });
  on("clock.now", () => ({ value: 1_000_000 }));
  on("clock.every", () => ({ value: undefined }));
  on("env.get", (_, e) => ({ value: e.name === "HOME" ? "/home/test" : undefined }));
  on("fs.read", (_, e) => {
    expect(e.path).toBe("/home/test/.claude/statusline-palette.json");

    return { value: JSON.stringify(PALETTE) };
  });
  on("settings.read", () => ({ value: {} }));
  on("session.start", (_, e) => ({ cwd: e.cwd }));
  on("session.usage", () => ({ value: { startedAt: 0, rateLimits: [], context: { tokens: 200_000, window: 1_000_000 } } }));
};

test("前のバージョンのコードが保存した、形の違う snapshot は読まずに、行を表示しない", async ($, on) => {
  stubEngine(on);
  on("state.get", () => ({
    value: {
      value: { lastAt: 1_000_000, model: "claude-opus-5-5", contextTokens: 200_000, ttl: "1h", coldReason: null },
      version: 1,
    },
  }));
  await $.session.start({ cwd: "/", surface: "terminal", isInteractive: true });

  const ui = await $.ui.mount(STATUS_LINE);
  expect((await ui.find({ type: "Text" }))?.text).toBe("line 1\nline 2\n");
  await ui.unmount();
});

test("メインスレッドのリクエストの後は、ステータスラインのコマンドの出力の下にキャッシュの行を足す", async ($, on) => {
  stubEngine(on);
  await $.session.start({ cwd: "/", surface: "terminal", isInteractive: true });

  const before = await $.ui.mount(STATUS_LINE);
  expect((await before.find({ type: "Text" }))?.text).toBe("line 1\nline 2\n");
  await before.unmount();

  const step = $.turn.step({ turnId: "t1", index: 0, model: "claude-opus-5-5", messageCount: 1 });
  for await (const _ of step) {}
  await step.result;

  const ui = await $.ui.mount(STATUS_LINE);
  expect((await ui.find({ type: "Text" }))?.text).toMatch(/^line 1\nline 2\n💾 (5m|1h): [█░]{8} \d+:\d{2} │ 📤 next \$/);
  await ui.unmount();
});
