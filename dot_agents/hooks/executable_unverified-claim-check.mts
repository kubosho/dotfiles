#!/usr/bin/env node
// Stop hook: when the last reply says a point was not verified, block it and ask
// for sources, unless the user asked for an answer without searching.

import { readFileSync } from "node:fs";

const CODE_BLOCK = /```[\s\S]*?```/g;
const QUOTE_LINE = /^\s*>.*$/gm;

const UNVERIFIED = new RegExp(
  "確かめていな|確かめてな|確かめていません" +
    "|確認していな|確認してな|確認していません" +
    "|検証していな|検証していません" +
    "|未確認|未検証" +
    "|推測(?!じゃ|せず)" +
    "|unverified|not verified|haven.t (?:verified|checked)|didn.t (?:verify|check)",
  "gi",
);
const CANNOT_CHECK = new RegExp(
  "確かめられな|確かめようがな|確かめる手段がな|確かめる方法がな" +
    "|確認できな|確認しようがな|確認する手段がな|確認する方法がな" +
    "|cannot (?:verify|check)|can.t (?:verify|check)|no way to (?:verify|check)",
  "i",
);
const NEGATED = /[^、,]{0,6}?ではな/y;

// The user can ask for an answer from memory alone. The condition holds for
// the rest of the session until a later message asks for a search again.
const NO_SEARCH = new RegExp(
  "(?:検索|ググ)(?:を|は|も)?(?:一切|絶対に?)?(?:せず|しない(?!と|の|か|なら|場合|ほう|方)|しちゃだめ|禁止|なし)" +
    "|検索(?:ツール)?(?:を|は)?(?:一切)?使わ(?:ず|ない)" +
    "|調べ(?:ず|ないで)" +
    "|(?:知っている|知ってる|持っている|持ってる)(?:知識|情報|範囲)(?:だけ|のみ|で|を出|から|を教え)" +
    "|(?:知識|記憶)(?:だけ|のみ)" +
    "|without (?:searching|browsing|(?:a |any )?web search)|(?:don.t|do not|no) (?:web )?search" +
    "|from (?:your )?memory|only what you (?:already )?know",
  "i",
);
const ASKS_SEARCH =
  /(?:検索|ググ|調べ)(?:して|てほし|てみて|って)|search (?:for|the web)|look (?:it )?up/i;

type TranscriptEntry = {
  type?: string;
  isMeta?: boolean;
  isCompactSummary?: boolean;
  isSidechain?: boolean;
  origin?: { kind?: string } | null;
  message?: { content?: string | { type?: string; text?: unknown }[] } | null;
};

function claimsUnverified(sentence: string): boolean {
  for (const match of sentence.matchAll(UNVERIFIED)) {
    NEGATED.lastIndex = match.index + match[0].length;
    if (!NEGATED.test(sentence)) return true;
  }
  return false;
}

function unverifiedSentences(reply: string): string[] {
  const prose = reply
    .replace(CODE_BLOCK, "\n")
    .replace(/`[^`\n]*`/g, " ")
    .replace(/「[^」]*」/g, "")
    .replace(QUOTE_LINE, "");
  return prose
    .split(/[。！？!?\n]+/)
    .filter((sentence) => claimsUnverified(sentence) && !CANNOT_CHECK.test(sentence))
    .map((sentence) => sentence.trim());
}

// Only the user's own words count: tool results, hook output, skill bodies and
// task notifications also arrive as user-role entries.
function humanText(entry: TranscriptEntry): string | null {
  if (entry.type !== "user" || entry.isMeta || entry.isCompactSummary || entry.isSidechain) {
    return null;
  }
  if (entry.origin && entry.origin.kind !== "human") return null;
  let content = entry.message?.content;
  if (Array.isArray(content)) {
    content = content
      .filter((part) => part?.type === "text" && typeof part.text === "string")
      .map((part) => part.text)
      .join("\n");
  }
  if (
    typeof content !== "string" ||
    !content.trim() ||
    content.startsWith("[Request interrupted")
  ) {
    return null;
  }
  return content
    .replace(/<system-reminder>[\s\S]*?<\/system-reminder>/g, " ")
    .replace(CODE_BLOCK, " ")
    .replace(QUOTE_LINE, "");
}

function readUserMessages(path: string): string[] {
  const messages: string[] = [];
  for (const line of readFileSync(path, "utf8").split("\n")) {
    if (!line.trim()) continue;
    const entry: unknown = JSON.parse(line);
    if (typeof entry !== "object" || entry === null || Array.isArray(entry)) {
      throw new TypeError("transcript line is not a JSON object");
    }
    const text = humanText(entry);
    if (text !== null) messages.push(text);
  }
  return messages;
}

function searchForbidden(messages: string[]): boolean {
  let forbidden = false;
  for (const message of messages) {
    if (NO_SEARCH.test(message)) forbidden = true;
    else if (ASKS_SEARCH.test(message)) forbidden = false;
  }
  return forbidden;
}

const hook = JSON.parse(readFileSync(0, "utf8"));
const reply = hook.last_assistant_message;

if (!hook.stop_hook_active && typeof reply === "string" && reply.trim()) {
  let hits = unverifiedSentences(reply);

  // A transcript that is missing or does not parse lifts nothing, so the check
  // runs as it would without the exemption. Stderr from a hook that exits 0
  // reaches only the debug log, so the notice also goes out as systemMessage,
  // which the user sees.
  let problem: string | undefined;
  if (hits.length > 0) {
    const path = hook.transcript_path;
    if (typeof path !== "string") {
      problem = "transcript_path missing";
    } else {
      try {
        const messages = readUserMessages(path);
        if (messages.length === 0) problem = `no user-authored message found in ${path}`;
        else if (searchForbidden(messages)) hits = [];
      } catch (error) {
        const { code, name } = error as { code?: string; name?: string };
        problem = `transcript unreadable (${code ?? name}) in ${path}`;
      }
    }
  }
  const notice = problem && `[unverified-claim] no-search exemption skipped: ${problem}`;
  if (notice) process.stderr.write(`${notice}\n`);

  if (hits.length > 0) {
    const quoted = hits
      .slice(0, 5)
      .map((sentence) => `- ${sentence}`)
      .join("\n");
    process.stdout.write(
      JSON.stringify({
        decision: "block",
        reason:
          "[unverified-claim] Please provide proof for these unverified points from your last reply.\n" +
          `${quoted}\n` +
          "Rewrite the reply using only verified facts from the official documentation or the source, " +
          "and do not guess. " +
          "For each verified point, include the exact URL and quote the relevant passage directly from the page.",
        ...(notice && { systemMessage: notice }),
      }) + "\n",
    );
  }
}
