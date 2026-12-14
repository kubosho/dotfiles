#!/usr/bin/env node

import { readFileSync } from "node:fs";

import { findTruncation, type Kind } from "./output-truncation.mts";

const REASONS: Record<Kind, string> = {
  output: "Cut-off output can hide failures and the summary line, wherever they appear.",
  instructions:
    "Skill and agent instructions apply as a whole. A cut-off copy drops the later steps.",
};

const ADVICE: Record<Kind, string> = {
  output:
    "Run it without cutting the output. If the output is long, save it whole and search it:\n\n" +
    '  <command> > "$TMPDIR/out.log" 2>&1; echo "exit=$?"\n' +
    '  grep -nE "FAIL|Error|error|failed|passed" "$TMPDIR/out.log"\n\n' +
    "Then report from the full output.",
  instructions:
    "Read the whole file or command output to the end before acting on it. If the output is long, save it whole and read the file:\n\n" +
    '  <command> > "$TMPDIR/instructions.md"',
};

const AGENT_NOTE =
  "In Claude Code, run it without cutting: long output is saved to a file whose path is returned. " +
  "In Codex, long output loses its middle, so save it to a file first as shown above.";

const input = JSON.parse(readFileSync(0, "utf8"));
const hit = findTruncation(input.tool_input?.command ?? "");
if (hit) {
  const what =
    hit.source === hit.truncator
      ? `\`${hit.truncator}\` cuts the file.`
      : `\`${hit.source}\` is piped into \`${hit.truncator}\`.`;
  process.stderr.write(
    `[output-truncation] ${what} ${REASONS[hit.kind]}\n\n${ADVICE[hit.kind]}\n\n${AGENT_NOTE}\n`,
  );
  process.exit(2);
}
