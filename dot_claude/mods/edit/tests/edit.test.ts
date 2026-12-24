import { expect, test } from "claude-code/testing";
import type { On } from "claude-code";

type Exit = { stdout?: string; stderr?: string; code: number };

const stubEngine = (on: On, { stdout, stderr, code }: Exit) => {
  const seen = {
    argv: [] as string[][],
    runs: [] as string[][],
    prompts: [] as string[],
    toasts: [] as string[],
  };

  on("session.start", (_, e) => ({ cwd: e.cwd }));
  on("command.register", (_, e) => ({ value: { command: e.name } }));
  on("process.hookEnv", () => ({ value: { CLAUDE_PLUGIN_ROOT: "/plugin" } }));
  on("process.spawn", async function* (_, e) {
    seen.argv.push([...e.argv]);
    if (stdout !== undefined) yield { stream: "stdout", text: stdout };
    if (stderr !== undefined) yield { stream: "stderr", text: stderr };
    return { value: { code, signal: null } };
  });
  on("process.run", (_, e) => {
    seen.runs.push([...e.argv]);
    return {
      value: {
        exitCode: 0,
        stdout: "",
        stderr: "",
        isStdoutTruncated: false,
        isStderrTruncated: false,
      },
    };
  });
  on("prompt.submit", (_, e) => {
    seen.prompts.push(e.text);
    return { text: e.text };
  });
  on("ui.toast", (_, e) => {
    seen.toasts.push(e.text);
    return { value: undefined };
  });

  return seen;
};

const typed = (args: string, command = "edit") =>
  ({
    command,
    args,
    origin: { kind: "composer" },
    presentation: { isFullscreen: false, columns: 120 },
  }) as const;

const settle = async (isDone: () => boolean) => {
  for (let i = 0; i < 200 && !isDone(); i++) await Promise.resolve();
};

test("変更せずに閉じたときは、何も表示せず、agent にも何も送らない", async ($, on) => {
  const seen = stubEngine(on, { code: 0 });
  const result = await $.command.run(typed("README.md"));
  await settle(() => seen.argv.length > 0);
  await settle(() => false);

  expect(result.text).toBe(undefined);
  expect(seen.argv).toEqual([["sh", "/plugin/scripts/open-editor.sh", "edit", "README.md"]]);
  expect(seen.prompts).toEqual([]);
  expect(seen.toasts).toEqual([]);
});

test("編集して閉じたときは、差分を agent に送る", async ($, on) => {
  const seen = stubEngine(on, { stdout: "-old\n+new\n", code: 0 });
  await $.command.run(typed('@"my notes.md" 42'));
  await settle(() => seen.prompts.length > 0);

  expect(seen.argv).toEqual([
    ["sh", "/plugin/scripts/open-editor.sh", "edit", "my notes.md", "42"],
  ]);
  expect(seen.prompts.length).toBe(1);
  expect(seen.prompts[0]).toMatch(/-old\n\+new\n$/);
});

test("エディタを開けなかったときは、理由をトーストで伝える", async ($, on) => {
  const seen = stubEngine(on, { stderr: "no pane\n", code: 1 });
  await $.command.run(typed("README.md"));
  await settle(() => seen.toasts.length > 0);

  expect(seen.toasts).toEqual(["/edit: no pane"]);
  expect(seen.prompts).toEqual([]);
});

test("ファイルを指定しないときは、使い方を表示する", async ($, on) => {
  const seen = stubEngine(on, { code: 0 });
  const result = await $.command.run(typed(" "));

  expect(result.text).toMatch(/使い方/);
  expect(seen.argv).toEqual([]);
});

test("/view は、読み取り専用で開くようスクリプトに伝える", async ($, on) => {
  const seen = stubEngine(on, { stderr: "no file\n", code: 1 });
  await $.command.run(typed("README.md 42", "view"));
  await settle(() => seen.toasts.length > 0);

  expect(seen.argv).toEqual([["sh", "/plugin/scripts/open-editor.sh", "view", "README.md", "42"]]);
  expect(seen.toasts).toEqual(["/view: no file"]);
});

test("agent のツールの実行前と実行後に、同じ呼び出しの ID をスクリプトに渡す", async ($, on) => {
  const seen = stubEngine(on, { code: 0 });
  const edited = {
    filePath: "/repo/note.md",
    oldString: "base",
    newString: "agent",
    originalFile: "base\n",
    structuredPatch: [],
    userModified: false,
    replaceAll: false,
  };
  on("tool.run", { tool: "Edit" }, () => {
    seen.runs.push(["Edit"]);
    return { result: edited };
  });

  const { result } = await $.tool.call({
    tool: "Edit",
    tool_use_id: "toolu_1",
    file_path: "/repo/note.md",
    old_string: "base",
    new_string: "agent",
  });

  expect(result).toEqual(edited);
  expect(seen.runs).toEqual([
    ["sh", "/plugin/scripts/exclude-agent-edit.sh", "before", "toolu_1"],
    ["Edit"],
    ["sh", "/plugin/scripts/exclude-agent-edit.sh", "after", "toolu_1"],
  ]);
});

test("agent の Bash が失敗しても、実行後のスクリプトを実行する", async ($, on) => {
  const seen = stubEngine(on, { code: 0 });
  on("tool.run", { tool: "Bash" }, () => ({ deny: "exit 1" }));

  const { isError } = await $.tool.call({ tool: "Bash", tool_use_id: "toolu_1", command: "false" });

  expect(isError).toBe(true);
  expect(seen.runs.map(([, , phase]) => phase)).toEqual(["before", "after"]);
});
