#!/usr/bin/env node

import { readFileSync } from "node:fs";

import { findTruncation } from "./output-truncation.mts";

const AGENT_NOTE =
  "In Claude Code, run it without cutting: long output is saved to a file whose path is returned. " +
  "In Codex, long output loses its middle, so save it to a file first as shown above.";

const input = JSON.parse(readFileSync(0, "utf8"));
const hit = findTruncation(input.tool_input?.command ?? "");
if (hit) {
  process.stderr.write(
    `[output-truncation] \`${hit.source}\` is piped into \`${hit.truncator}\`. ` +
      "Cut-off output can hide failures and the summary line, wherever they appear.\n\n" +
      "Run it without cutting the output. If the output is long, save it whole and search it:\n\n" +
      '  <command> > "$TMPDIR/out.log" 2>&1; echo "exit=$?"\n' +
      '  grep -nE "FAIL|Error|error|failed|passed" "$TMPDIR/out.log"\n\n' +
      `Then report from the full output.\n\n${AGENT_NOTE}\n`,
  );
  process.exit(2);
}
