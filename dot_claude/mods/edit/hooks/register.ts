import type { EngineInterface, Register } from "claude-code";

import { commitPrompt, parseRequest } from "./request";
import type { FileRequest } from "./request";

const COMMANDS = [
  {
    name: "edit",
    description: "ファイルを agent の右のエディタで開き、閉じたら編集をコミットする",
  },
  { name: "view", description: "ファイルを agent の右のエディタで、読み取り専用で開く" },
] as const;

type Mode = (typeof COMMANDS)[number]["name"];

const openEditor = async (
  $: EngineInterface,
  mode: Mode,
  { path, line }: FileRequest,
): Promise<void> => {
  const { CLAUDE_PLUGIN_ROOT } = await $.process.hookEnv();
  const script = `${CLAUDE_PLUGIN_ROOT}/scripts/open-editor.sh`;
  const editor = $.process.spawn({
    argv: ["sh", script, mode, path, ...(line === null ? [] : [line])],
  });
  const output = { stdout: "", stderr: "" };

  for await (const { stream, text } of editor) {
    output[stream] += text;
  }

  const { code } = await editor.result;

  if (code !== 0) {
    throw new Error(output.stderr.trim() || `open-editor.sh exited with ${code}`);
  }

  if (output.stdout !== "") {
    await $.prompt.submit({ text: commitPrompt(output.stdout) });
  }
};

export const register: Register = (on) => {
  on("session.start", async ($, e, next) => {
    for (const { name, description } of COMMANDS) {
      await $.command.register({
        name,
        description,
        argumentHint: "<file> [line]",
        immediate: true,
        isTerminalOnly: true,
      });
    }

    return next(e);
  });

  on("tool.run", { tool: ["Bash", "Edit", "Write"] }, async ($, e, next) => {
    const { CLAUDE_PLUGIN_ROOT } = await $.process.hookEnv();
    const script = `${CLAUDE_PLUGIN_ROOT}/scripts/exclude-agent-edit.sh`;
    const excludeAgentEdit = (phase: "before" | "after") =>
      $.process
        .run(["sh", script, phase, e.tool_use_id])
        .catch((error: Error) => $.ui.toast(`/edit: ${error.message}`));

    await excludeAgentEdit("before");
    const ran = await next(e);
    await excludeAgentEdit("after");

    return ran;
  });

  for (const { name } of COMMANDS) {
    on("command.run", { command: name }, async ($, e) => {
      const request = parseRequest(e.args);

      if (request === null) {
        return { text: `使い方: /${name} <ファイル> [行番号]`, isTextDisplayOnly: true };
      }

      void openEditor($, name, request).catch((error: Error) =>
        $.ui.toast(`/${name}: ${error.message}`),
      );

      return {};
    });
  }
};
