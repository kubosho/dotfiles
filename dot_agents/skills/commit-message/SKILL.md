---
name: commit-message
description: |
  Split changes into commits with one logical context each and write their messages. Use this whenever you create or describe a commit in any VCS, including `jj describe`, `jj new -m`, `jj split`, and `git commit`, and when the PreToolUse hook shows `jj diff --stat` before `jj describe`.
---

Each commit carries a single reason and states its motivation in the language of recent project history, so the history alone reveals intent.

## Constraints

- Claude Code has no TTY. Commands that open an editor or take `--interactive` always fail. Pass `-m "message"` and filesets as arguments instead.
- Match the message language (subject and body) to the last 5 commits in the repository. Code comments written in the same change follow the same language.
- Do not introduce a new language convention without explicit user instruction.

## One context per commit

Before describing a commit, read `jj diff --stat` (the PreToolUse hook shows it before `jj describe`) and judge:

- The change can be described without "and": proceed.
- The change is describable only with "and": separate it with `jj split -m "type: summary" <filesets>`, then describe the remaining commit separately.
- The changes address several review comments: each comment is its own context. Split per comment.
- When executing a plan with Phase, Step, or numbered headings: commit per top-level heading.

In jj, `jj describe -m "..."` sets the message of the working-copy commit. `jj new -m "..."` stacks a new commit on top.

## Message format

```
type: summary

body

trailers
```

- Types: feat, fix, refactor, docs, test, chore, perf, ci
- Body: why the change was made (the reason or motivation), not what changed. The diff already shows what. Use the minimum words needed, without line breaks. Omit the body when the summary alone conveys the reason.
- Trailers: optional, such as `Co-Authored-By`. Separate them from the body with a blank line.
