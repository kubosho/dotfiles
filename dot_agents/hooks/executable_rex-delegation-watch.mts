#!/usr/bin/env node
// Work handed to a coding agent in another Rex pane must be watched by the
// agent that handed it over, not by the user.
// PostToolUse (Bash): a rex command that starts an agent in a pane, or sends
// text to a pane running one, marks that pane as pending.
// PostToolUse (Monitor): `rex-wait-agent <pane>` run as a Monitor clears the
// mark. A Monitor reports every state change of the pane, so the user hears
// when the agent stops to ask something or resumes, not only when it ends.
// Stop: the turn cannot end while a pane is pending.

import { execFileSync } from "node:child_process";
import { mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { basename, join } from "node:path";

const AGENT = /^(claude|codex|pi|opencode|gemini)$/;
// A pane ID written out, or a shell variable that holds one.
const BLOCK = String.raw`["']?(block:[0-9A-Za-z-]+|\$\{?[A-Za-z_][A-Za-z0-9_]*\}?)["']?`;

// Resolve `$B` or `${B}` from an assignment such as `B=block:...` in the same command.
export function resolveBlock(ref: string, command: string): string | null {
  if (ref.startsWith("block:")) return ref;
  const name = ref.replace(/^\$\{?|\}$/g, "");
  const match = new RegExp(String.raw`(?:^|[\s;&|(])${name}=["']?(block:[0-9A-Za-z-]+)`).exec(command);
  return match?.[1] ?? null;
}

export function isAgentProgram(program: string): boolean {
  return AGENT.test(basename(program.replace(/^["']|["']$/g, "")));
}

// `rex run|new|split|window new ... -- claude ...`
export function startsAgent(command: string): boolean {
  const match = /^\s*rex\s+(?:-\S+\s+\S+\s+)*(run|new|split|window\s+new)\b.*?\s--\s+(\S+)/.exec(command);
  return match !== null && isAgentProgram(match[2]);
}

// `rex send -b <pane> ...`, the text that hands over a task
export function sendTarget(command: string): string | null {
  const match = new RegExp(String.raw`(?:^|[\s;&|(])rex\s+send\s+(?:\S+\s+)*?-b\s+${BLOCK}`).exec(command);
  return match ? resolveBlock(match[1], command) : null;
}

// `rex-wait-agent <pane>`, run as a Monitor
export function waitTarget(command: string, toolName: string): string | null {
  if (toolName !== "Monitor") return null;
  const match = new RegExp(String.raw`(?:^|[\s;&|(])rex-wait-agent\s+${BLOCK}`).exec(command);
  return match ? resolveBlock(match[1], command) : null;
}

// The pane a start command created, from the JSON that rex prints.
export function startedBlock(stdout: string): string | null {
  const start = stdout.indexOf("{");
  if (start === -1) return null;
  try {
    const result = JSON.parse(stdout.slice(start));
    return result.block_ids?.[0] ?? result.initial_windows?.[0]?.block_ids?.[0] ?? null;
  } catch {
    return null;
  }
}

function runsAgent(block: string): boolean {
  try {
    const process = JSON.parse(
      execFileSync("rex", ["block", "call", "-b", block, "process"], { encoding: "utf8", timeout: 5000 }),
    );
    return isAgentProgram(process.foreground?.argv0 ?? "");
  } catch {
    return false;
  }
}

function statePath(sessionId: string): string {
  const dir = join(tmpdir(), "claude-rex-watch");
  mkdirSync(dir, { recursive: true });
  return join(dir, `${sessionId}.json`);
}

function readPending(path: string): string[] {
  try {
    return JSON.parse(readFileSync(path, "utf8"));
  } catch {
    return [];
  }
}

function watchInstruction(block: string): string {
  return (
    `Start a Monitor (timeout_ms 1800000) with the command \`rex-wait-agent ${block}\`. ` +
    "Tell the user about each state change it reports, re-arm it if it expires before the agent is done, " +
    "and when it ends, read the saved file in full and verify the result yourself before reporting."
  );
}

function main() {
  const input = JSON.parse(readFileSync(0, "utf8"));
  const path = statePath(input.session_id);
  const pending = new Set(readPending(path));

  if (input.hook_event_name === "Stop") {
    if (pending.size === 0 || input.stop_hook_active) return;
    const panes = [...pending];
    process.stdout.write(
      JSON.stringify({
        decision: "block",
        reason:
          `[rex-watch] You handed work to the agent in ${panes.join(", ")} and nobody is watching it. ` +
          "Do not ask the user to watch it or to tell you when it finishes. One Monitor per pane. " +
          watchInstruction(panes[0]),
      }),
    );
    return;
  }

  const command: string = input.tool_input?.command ?? "";
  const self = process.env.REX_BLOCK;
  let handedTo: string | null = null;

  const watched = waitTarget(command, input.tool_name ?? "");
  if (watched) {
    pending.delete(watched);
  } else if (startsAgent(command)) {
    handedTo = startedBlock(input.tool_response?.stdout ?? "");
    if (!handedTo) {
      process.stdout.write(
        JSON.stringify({
          hookSpecificOutput: {
            hookEventName: "PostToolUse",
            additionalContext:
              "[rex-watch] You started an agent in a Rex pane, but its pane ID is unknown because the command " +
              "printed no JSON. Find the pane with `rex block ls --json`. Watching it is your job, not the user's. " +
              watchInstruction("<pane>"),
          },
        }),
      );
      return;
    }
  } else {
    const target = sendTarget(command);
    if (target && target !== self && runsAgent(target)) handedTo = target;
  }

  if (handedTo) pending.add(handedTo);
  writeFileSync(path, JSON.stringify([...pending]));

  if (handedTo) {
    process.stdout.write(
      JSON.stringify({
        hookSpecificOutput: {
          hookEventName: "PostToolUse",
          additionalContext:
            `[rex-watch] You handed work to the agent in ${handedTo}. Watching it is your job, not the user's. ` +
            "Once the hand-off is complete: " +
            watchInstruction(handedTo),
        },
      }),
    );
  }
}

if (import.meta.main) main();
