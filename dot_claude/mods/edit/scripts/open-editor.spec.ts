import { spawnSync } from "node:child_process";
import { chmodSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

import { afterEach, beforeEach, describe, expect, test } from "vitest";

const SCRIPT = fileURLToPath(new URL("./open-editor.sh", import.meta.url));
const EXCLUDE_AGENT_EDIT = fileURLToPath(new URL("./exclude-agent-edit.sh", import.meta.url));

const FAKE_REX = `#!/bin/sh
case $1 in
  api) echo '{"blocks":[]}' ;;
  split) echo "$*" >> "$REX_LOG"; (cd "$REPO" && sh -euc "$WHILE_OPEN") >&2 && echo editor ;;
  capture) cat "$SCREEN" ;;
  send-key) echo "$*" >> "$REX_LOG"; echo 'Reloaded from disk' >> "$SCREEN" ;;
  wait) sleep "$OPEN_SECONDS" ;;
esac
`;

const JJ_CONFIG = `user.name = "Test"
user.email = "test@example.com"
signing.behavior = "drop"
`;

const AGENT_EDITS = "printf 'agent\\n' > note.md";
const USER_EDITS = "printf 'user\\n' > note.md";
const HOOK_RUNS_JJ = "jj status";
const agentRunsTool = (command: string, call = "call") => `
  sh '${EXCLUDE_AGENT_EDIT}' before ${call}
  ${command}
  sh '${EXCLUDE_AGENT_EDIT}' after ${call}
`;

let sandbox: string;
let repo: string;
let env: NodeJS.ProcessEnv;

beforeEach(() => {
  sandbox = mkdtempSync(join(tmpdir(), "open-editor-test."));
  repo = join(sandbox, "repo");
  const bin = join(sandbox, "bin");
  mkdirSync(repo);
  mkdirSync(bin);
  writeFileSync(join(bin, "rex"), FAKE_REX);
  chmodSync(join(bin, "rex"), 0o755);
  writeFileSync(join(sandbox, "jj.toml"), JJ_CONFIG);
  env = {
    PATH: `${bin}:${process.env.PATH}`,
    HOME: sandbox,
    TMPDIR: sandbox,
    REPO: repo,
    REX_BLOCK: "agent",
    OPEN_SECONDS: "0",
    REX_LOG: join(sandbox, "rex.log"),
    SCREEN: join(sandbox, "screen"),
    JJ_CONFIG: join(sandbox, "jj.toml"),
    GIT_CONFIG_GLOBAL: "/dev/null",
    GIT_CONFIG_NOSYSTEM: "1",
    GIT_CEILING_DIRECTORIES: sandbox,
    GIT_AUTHOR_NAME: "Test",
    GIT_AUTHOR_EMAIL: "test@example.com",
    GIT_COMMITTER_NAME: "Test",
    GIT_COMMITTER_EMAIL: "test@example.com",
  };
});

afterEach(() => rmSync(sandbox, { recursive: true }));

const run = (command: string) => {
  const { status, stderr } = spawnSync("sh", ["-euc", command], {
    cwd: repo,
    env,
    encoding: "utf8",
  });
  if (status !== 0) throw new Error(`${command}\n${stderr}`);
};

const edit = (whileOpen: string[], file = "note.md") => {
  const { status, stdout, stderr } = spawnSync("sh", [SCRIPT, "edit", join(repo, file)], {
    cwd: sandbox,
    env: { ...env, WHILE_OPEN: whileOpen.join("\n") },
    encoding: "utf8",
  });
  if (status !== 0) throw new Error(stderr);
  return stdout;
};

const USER_DIFF = /-base\n\+user\n$/;

describe("jj", () => {
  beforeEach(() => run("jj git init; printf 'base\\n' > note.md; jj commit -m base"));

  test("agent が変更して describe し、ユーザーは編集していないなら、何も出力しない", () => {
    expect(edit([AGENT_EDITS, "jj describe -m agent"])).toBe("");
  });

  test.each([
    ["jj commit", ["jj commit -m agent"]],
    ["describe のあと jj new", ["jj describe -m agent", "jj new"]],
    ["親への squash", ["jj squash"]],
  ])("agent の変更が %s で確定したなら、何も出力しない", (_, commands) => {
    expect(edit([AGENT_EDITS, ...commands])).toBe("");
  });

  test("fetch したコミットの内容と同じなら、何も出力しない", () => {
    run(
      "git init -q ../upstream; cd ../upstream; printf 'agent\\n' > note.md; git add .; git commit -qm upstream",
    );
    expect(
      edit(["jj git remote add origin ../upstream", "jj git fetch", "jj new 'remote_bookmarks()'"]),
    ).toBe("");
  });

  test("agent の変更に説明が付いていないなら、差分を出力する", () => {
    expect(edit([AGENT_EDITS, HOOK_RUNS_JJ])).toMatch(/\+agent\n$/);
  });

  test("ユーザーが編集したなら、差分を出力する", () => {
    expect(edit([USER_EDITS])).toMatch(USER_DIFF);
  });

  test("ユーザーの編集が説明のない @ に取り込まれても、差分を出力する", () => {
    expect(edit([USER_EDITS, HOOK_RUNS_JJ])).toMatch(USER_DIFF);
  });

  test("ユーザーの編集が開く前から説明のある @ に取り込まれても、差分を出力する", () => {
    run("jj describe -m agent");
    expect(edit([USER_EDITS, HOOK_RUNS_JJ])).toMatch(USER_DIFF);
  });

  test("ユーザーの編集が開いているあいだに説明の付いた @ に取り込まれても、差分を出力する", () => {
    expect(edit(["jj describe -m agent", USER_EDITS, HOOK_RUNS_JJ])).toMatch(USER_DIFF);
  });

  test("ユーザーの編集を取り込んだ @ から agent が jj new で離れても、差分を出力する", () => {
    run("jj describe -m agent");
    expect(edit([USER_EDITS, "jj new"])).toMatch(USER_DIFF);
  });

  test.each([
    [
      "@ の rebase",
      "jj new --no-edit @- -m sibling; jj rebase -r @ -o 'description(substring:sibling)'",
    ],
    ["親の describe", "jj describe @- -m reworded"],
    ["説明の書き換え", "jj describe -m reworded"],
    ["親への squash", "jj squash -u"],
  ])("ユーザーの編集を取り込んだ @ が %s で書き換わっても、差分を出力する", (_, rewrite) => {
    run("jj describe -m agent");
    expect(edit([USER_EDITS, HOOK_RUNS_JJ, rewrite])).toMatch(USER_DIFF);
  });

  test("agent が describe した変更をユーザーが元に戻したなら、差分を出力する", () => {
    run(`${AGENT_EDITS}; jj describe -m agent`);
    expect(edit(["printf 'base\\n' > note.md", HOOK_RUNS_JJ])).toMatch(/-agent\n\+base\n$/);
  });

  test("agent が describe した変更が親の describe で書き換わっても、何も出力しない", () => {
    expect(edit([AGENT_EDITS, "jj describe -m agent", "jj describe @- -m reworded"])).toBe("");
  });

  test("agent が jj new -m のあとにツールで変更したなら、@ に取り込まれても何も出力しない", () => {
    expect(edit(["jj new -m agent", agentRunsTool(AGENT_EDITS), HOOK_RUNS_JJ])).toBe("");
  });

  test("agent が describe のあとにツールで変更し直したなら、@ に取り込まれても何も出力しない", () => {
    const describe = agentRunsTool(`${AGENT_EDITS}; jj describe -m agent`);
    const editAgain = agentRunsTool("echo again > note.md; jj status");
    expect(edit([describe, editAgain])).toBe("");
  });

  test("ユーザーが作った新規ファイルは、@ に取り込まれても差分を出力する", () => {
    run("jj describe -m agent");
    expect(edit(["echo new > new.md", HOOK_RUNS_JJ], "new.md")).toMatch(/\+new\n$/);
  });

  test("ユーザーが作った無視対象のファイルは、差分を出力する", () => {
    run("echo ignored.md > .gitignore; jj commit -m ignore");
    expect(edit(["echo new > ignored.md", HOOK_RUNS_JJ], "ignored.md")).toMatch(/\+new\n$/);
  });

  test("空白、引用符、日本語を含むファイル名でも、agent の確定済みの変更は出力しない", () => {
    const file = 'メモ "a" [b].md';
    expect(edit([`echo agent > '${file}'`, "jj commit -m agent"], file)).toBe("");
  });
});

describe("Git", () => {
  beforeEach(() => run("git init -q; printf 'base\\n' > note.md; git add .; git commit -qm base"));

  test("agent が変更してコミットし、ユーザーは編集していないなら、何も出力しない", () => {
    expect(edit([AGENT_EDITS, "git commit -qam agent"])).toBe("");
  });

  test("ユーザーが編集したなら、差分を出力する", () => {
    expect(edit([USER_EDITS])).toMatch(USER_DIFF);
  });

  test("ユーザーの編集がステージされただけなら、差分を出力する", () => {
    expect(edit([USER_EDITS, "git add ."])).toMatch(USER_DIFF);
  });

  test("ユーザーが作った未追跡のファイルは、差分を出力する", () => {
    expect(edit(["echo new > new.md"], "new.md")).toMatch(/\+new\n$/);
  });

  test("コミットがまだないリポジトリでは、差分を出力する", () => {
    run("rm -r .git; git init -q");
    expect(edit([USER_EDITS])).toMatch(USER_DIFF);
  });

  test("jj のリポジトリ内にある Git のリポジトリでも、agent のコミット済みの変更は出力しない", () => {
    writeFileSync(join(sandbox, ".gitignore"), "*\n");
    const { status } = spawnSync("jj", ["git", "init", sandbox], { cwd: sandbox, env });
    expect(status).toBe(0);
    expect(edit([AGENT_EDITS, "git commit -qam agent"])).toBe("");
  });
});

describe("VCS の管理外", () => {
  beforeEach(() => writeFileSync(join(repo, "note.md"), "base\n"));

  test("ファイルが変わったなら、差分を出力する", () => {
    expect(edit([USER_EDITS])).toMatch(USER_DIFF);
  });

  test("ファイルが変わっていないなら、何も出力しない", () => {
    expect(edit(["true"])).toBe("");
    expect(readFileSync(join(repo, "note.md"), "utf8")).toBe("base\n");
  });
});

describe("開いているあいだの agent のツールの実行", () => {
  const AGENT_EDITS_FIRST_LINE = agentRunsTool("sed -i.bak 's/^first$/agent/' note.md");
  const USER_EDITS_LAST_LINE = "sed -i.bak 's/^last$/user/' note.md";

  beforeEach(() => writeFileSync(join(repo, "note.md"), "first\n2\n3\n4\nlast\n"));

  test.each([
    ["agent、ユーザー", [AGENT_EDITS_FIRST_LINE, USER_EDITS_LAST_LINE]],
    ["ユーザー、agent", [USER_EDITS_LAST_LINE, AGENT_EDITS_FIRST_LINE]],
  ])("%s の順に別の行を変更したなら、ユーザーの変更だけを出力する", (_, commands) => {
    const diff = edit(commands);
    expect(diff.match(/^[-+](?![-+]).*$/gm)).toEqual(["-last", "+user"]);
  });

  test("ユーザーの編集を agent が元に戻したなら、何も出力しない", () => {
    const revert = agentRunsTool("sed -i.bak 's/^user$/last/' note.md");
    expect(edit([USER_EDITS_LAST_LINE, revert])).toBe("");
  });

  test("agent が新規ファイルを作ったなら、何も出力しない", () => {
    expect(edit([agentRunsTool("echo new > new.md")], "new.md")).toBe("");
  });

  test("シンボリックリンクで開いたファイルを実体のパスで変更したなら、何も出力しない", () => {
    run("ln -s note.md link.md");
    expect(edit([AGENT_EDITS_FIRST_LINE], "link.md")).toBe("");
  });

  test("ユーザーの編集した行を agent がさらに変更したなら、両方の変更を出力する", () => {
    const overwrite = agentRunsTool("sed -i.bak 's/^user$/agent/' note.md");
    expect(edit([USER_EDITS_LAST_LINE, overwrite])).toMatch(/-last\n\+agent\n$/);
  });

  test("2つのツールの実行が重なっても、ユーザーの変更だけを出力する", () => {
    const editSecondLine = agentRunsTool("sed -i.bak 's/^2$/agent/' note.md", "inner");
    const overlapping = agentRunsTool(`sed -i.bak 's/^first$/agent/' note.md; ${editSecondLine}`);
    const diff = edit([overlapping, USER_EDITS_LAST_LINE]);
    expect(diff.match(/^[-+](?![-+]).*$/gm)).toEqual(["-last", "+user"]);
  });

  test("agent がファイルを消したなら、削除を出力する", () => {
    expect(edit([agentRunsTool("rm note.md")])).toMatch(/^-last$/m);
  });

  test("スナップショットの場所がシンボリックリンクなら、リンク先のファイルを書き換えない", () => {
    run(`
      mkdir ../planted
      echo "$PWD/note.md" > ../planted/path
      cp note.md ../planted/before
      ln -s planted ../edit.planted
      ${AGENT_EDITS_FIRST_LINE}
    `);
    expect(readFileSync(join(sandbox, "planted", "before"), "utf8")).toBe("first\n2\n3\n4\nlast\n");
  });

  test("agent が別のファイルを変更しても、ユーザーの変更を出力する", () => {
    const editOther = agentRunsTool("echo agent > other.md");
    expect(edit([USER_EDITS_LAST_LINE, editOther])).toMatch(/-last\n\+user\n$/);
  });
});

describe("開いているあいだの外部からの変更", () => {
  const CLEAN = " NOR     note.md   1 sel  1:1\n";
  const reloads = (screen: string, whileOpen: string, mode = "edit") => {
    writeFileSync(join(repo, "note.md"), "base\n");
    writeFileSync(join(sandbox, "screen"), screen);
    const { status, stderr } = spawnSync("sh", [SCRIPT, mode, join(repo, "note.md")], {
      cwd: sandbox,
      env: { ...env, WHILE_OPEN: whileOpen, OPEN_SECONDS: "2.7" },
      encoding: "utf8",
    });
    if (status !== 0) throw new Error(stderr);
    return readFileSync(join(sandbox, "rex.log"), "utf8").match(/^send-key .* f5$/gm)?.length ?? 0;
  };

  test("未保存の編集がない Normal モードなら、1 回だけ再読み込みする", () => {
    expect(reloads(CLEAN, AGENT_EDITS)).toBe(1);
  });

  test("変更がなければ、再読み込みしない", () => {
    expect(reloads(CLEAN, "true")).toBe(0);
  });

  test.each([
    ["未保存の編集がある", " NOR [+] note.md   1 sel  1:1\n"],
    ["Insert モードの", " INS     note.md   1 sel  1:1\n"],
  ])("%sあいだは、再読み込みしない", (_, screen) => {
    expect(reloads(screen, AGENT_EDITS)).toBe(0);
  });

  test.runIf(process.platform === "darwin")("/view でも再読み込みする", () => {
    expect(reloads(CLEAN, AGENT_EDITS, "view")).toBe(1);
  });
});

describe("/view", () => {
  const view = (file: string) =>
    spawnSync("sh", [SCRIPT, "view", join(repo, file)], {
      cwd: sandbox,
      env: { ...env, WHILE_OPEN: AGENT_EDITS },
      encoding: "utf8",
    });

  test("ファイルがなければ、理由を出力して失敗する", () => {
    const { status, stderr } = view("missing.md");
    expect(status).toBe(1);
    expect(stderr).toMatch(/ファイルがありません/);
  });

  test.runIf(process.platform === "darwin")(
    "書き込みを拒否して開き、変更があっても差分を出力しない",
    () => {
      writeFileSync(join(repo, "note.md"), "base\n");
      const { status, stdout } = view("note.md");
      expect(status).toBe(0);
      expect(stdout).toBe("");
      expect(readFileSync(join(sandbox, "rex.log"), "utf8")).toMatch(
        /sandbox-exec .*deny file-write/,
      );
    },
  );
});
