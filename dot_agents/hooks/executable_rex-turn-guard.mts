#!/usr/bin/env node
// In a turn started with /rex, allow only single rex commands and scratchpad writes.
// UserPromptExpansion marks the turn and UserPromptSubmit clears the mark on any
// other prompt, so the result does not depend on which of the two fires first.

import { existsSync, mkdirSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

const input = JSON.parse(readFileSync(0, "utf8"));
const stateDir = join(tmpdir(), "claude-rex-turn");
const marker = join(stateDir, input.session_id);

// Operators inside quotes belong to the command Rex runs in its own pane,
// such as `sh -c 'make && exec ./server'`, so only unquoted ones are rejected.
function isSingleRexCommand(command: string): boolean {
  if (!/^\s*rex(\s|$)/.test(command) || command.includes("$(") || command.includes("`")) {
    return false;
  }
  let quote = "";
  for (let i = 0; i < command.length; i++) {
    const char = command[i];
    if (quote === "'") {
      if (char === "'") quote = "";
    } else if (char === "\\") {
      i++;
    } else if (quote === '"') {
      if (char === '"') quote = "";
    } else if (char === "'" || char === '"') {
      quote = char;
    } else if (";&|<>()\n".includes(char)) {
      return false;
    }
  }
  return quote === "";
}

function deny(reason: string) {
  process.stdout.write(
    JSON.stringify({
      hookSpecificOutput: {
        hookEventName: "PreToolUse",
        permissionDecision: "deny",
        permissionDecisionReason: `[rex-turn] The user started this turn with /rex. ${reason}`,
      },
    }),
  );
}

if (input.hook_event_name === "UserPromptExpansion") {
  mkdirSync(stateDir, { recursive: true });
  writeFileSync(marker, "");
} else if (input.hook_event_name === "UserPromptSubmit") {
  if (!/^\s*\/rex(\s|$)/.test(input.prompt)) rmSync(marker, { force: true });
} else if (existsSync(marker)) {
  if (input.tool_name === "Bash") {
    if (!isSingleRexCommand(input.tool_input.command)) {
      deny(
        "Run one rex command per call, without unquoted pipes, redirects, chains or command substitution.",
      );
    }
  } else if (!/^(\/private)?\/tmp\/claude-\d+\//.test(input.tool_input.file_path)) {
    deny("Hand file changes to an agent in a Rex pane. Only the session scratchpad is writable.");
  }
}
