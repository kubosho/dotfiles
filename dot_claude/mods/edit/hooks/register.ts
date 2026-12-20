import type { EngineInterface, Register } from "claude-code";

import { commitPrompt, parseRequest } from "./request";
import type { EditRequest } from "./request";

const COMMAND = "edit";
const USAGE = "使い方: /edit <ファイル> [行番号]";

const editThenCommit = async ($: EngineInterface, { path, line }: EditRequest): Promise<void> => {
  const { CLAUDE_PLUGIN_ROOT } = await $.process.hookEnv();
  const script = `${CLAUDE_PLUGIN_ROOT}/scripts/open-editor.sh`;
  const editor = $.process.spawn({ argv: ["sh", script, path, ...(line === null ? [] : [line])] });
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
    await $.command.register({
      name: COMMAND,
      description: "ファイルを agent の右のエディタで開き、閉じたら編集をコミットする",
      argumentHint: "<file> [line]",
      immediate: true,
      isTerminalOnly: true,
    });

    return next(e);
  });

  on("command.run", { command: COMMAND }, async ($, e) => {
    const request = parseRequest(e.args);

    if (request === null) {
      return { text: USAGE, isTextDisplayOnly: true };
    }

    void editThenCommit($, request).catch((error: Error) => $.ui.toast(`/edit: ${error.message}`));

    return {};
  });
};
