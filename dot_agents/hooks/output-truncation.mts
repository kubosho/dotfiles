export type Kind = "output" | "instructions";

export type Truncation = { kind: Kind; source: string; truncator: string };

const INSTRUCTION_FILE =
  /(^|[\s'"\/=])(SKILL|AGENTS|CLAUDE)\.md\b|\/skills\/\S+\.md\b|\/\.claude\/(commands|agents|rules|output-styles)\/\S+\.md\b/;

const INSTRUCTION_COMMANDS = [
  /^rex\s+(__internal\s+)?skill(\s|$)/,
  new RegExp(String.raw`^(cat|bat|less|more)\s.*(${INSTRUCTION_FILE.source})`),
];

const WHOLE_FILE_READ = /^(cat|bat)(\s+[^-|<>\s]\S*)+$/;

const HEAD_OR_TAIL = /^(head|tail)(\s|$)/;
const SED_LINE_ADDRESS = /^g?sed\s(.*[\s'";])?\d+(,(\d+|\$))?\s*[pqd]/;
const AWK_LINE_LIMIT = /^g?awk\s.*(\bNR\s*[<>=!]|\bexit\b)/;
const GREP_MATCH_LIMIT = /^(grep|egrep|rg)\s(.*\s)?(-[A-Za-z]*m\s*\d+|--max-count(=|\s+)\d+)(\s|$)/;

const LINE_TRUNCATORS = [HEAD_OR_TAIL, SED_LINE_ADDRESS, AWK_LINE_LIMIT];
const TRUNCATORS = [...LINE_TRUNCATORS, GREP_MATCH_LIMIT];

const ENV_ASSIGNMENT = /^[A-Za-z_][A-Za-z0-9_]*=("[^"]*"|'[^']*'|\S*)\s+/;
const COMMAND_WRAPPER =
  /^(time|command|env|nohup|nice(\s+-n\s+\S+)?|stdbuf(\s+-\S+)+|g?timeout(\s+-\S+)*\s+\S+)\s+/;

function splitIntoPipelines(command: string): string[][] {
  const pipelines: string[][] = [];
  let stages: string[] = [];
  let current = "";
  let quote = "";
  let substitutionDepth = 0;
  let inBackticks = false;
  const endStage = () => {
    stages.push(current.trim());
    current = "";
  };
  const endPipeline = () => {
    endStage();
    pipelines.push(stages);
    stages = [];
  };
  for (let i = 0; i < command.length; i++) {
    const char = command[i];
    if (quote === "'") {
      if (char === "'") quote = "";
      current += char;
    } else if (char === "\\") {
      current += char + (command[i + 1] ?? "");
      i++;
    } else if (quote === '"') {
      if (char === '"') quote = "";
      current += char;
    } else if (char === "$" && command[i + 1] === "(") {
      substitutionDepth++;
      current += "$(";
      i++;
    } else if (char === "`") {
      inBackticks = !inBackticks;
      current += char;
    } else if (char === "'" || char === '"') {
      quote = char;
      current += char;
    } else if (inBackticks) {
      current += char;
    } else if (substitutionDepth > 0) {
      if (char === "(") substitutionDepth++;
      if (char === ")") substitutionDepth--;
      current += char;
    } else if (char === "|" && command[i + 1] === "|") {
      endPipeline();
      i++;
    } else if (char === "|") {
      if (command[i + 1] === "&") i++;
      endStage();
    } else if (char === "&" && command[i + 1] === "&") {
      endPipeline();
      i++;
    } else if (char === ";" || char === "\n") {
      endPipeline();
    } else {
      current += char;
    }
  }
  endPipeline();
  return pipelines;
}

function stripCommandPrefix(stage: string): string {
  let s = stage.replace(/^[({\s]+/, "").replace(/[\s;)}]+$/, "");
  for (;;) {
    const next = s.replace(ENV_ASSIGNMENT, "").replace(COMMAND_WRAPPER, "");
    if (next === s) return s;
    s = next;
  }
}

function isTruncator(stage: string): boolean {
  const s = stripCommandPrefix(stage);
  return TRUNCATORS.some((re) => re.test(s));
}

function savesToFile(stage: string): boolean {
  const [name, ...args] = stripCommandPrefix(stage).split(/\s+/);
  return name === "tee" && args.some((arg) => !arg.startsWith("-") && !arg.startsWith("/dev/"));
}

function cutsInstructionFileDirectly(source: string): boolean {
  return LINE_TRUNCATORS.some((re) => re.test(source)) && INSTRUCTION_FILE.test(source);
}

function readsOrdinaryFileWhole(source: string): boolean {
  return WHOLE_FILE_READ.test(source) && !INSTRUCTION_FILE.test(source);
}

function sourceKind(source: string): Kind {
  return INSTRUCTION_COMMANDS.some((re) => re.test(source)) ? "instructions" : "output";
}

export function findTruncation(command: string): Truncation | null {
  for (const [first, ...rest] of splitIntoPipelines(command)) {
    const source = stripCommandPrefix(first);
    if (cutsInstructionFileDirectly(source)) {
      return { kind: "instructions", source: first, truncator: first };
    }
    if (readsOrdinaryFileWhole(source)) continue;
    for (const stage of rest) {
      if (savesToFile(stage)) break;
      if (isTruncator(stage)) return { kind: sourceKind(source), source: first, truncator: stage };
    }
  }
  return null;
}
