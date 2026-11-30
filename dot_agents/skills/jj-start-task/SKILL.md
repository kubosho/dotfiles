---
name: jj-start-task
description: |
  Start work in a Jujutsu (jj) repository so the working copy belongs to the current task. Use this before the first edit in a repository whose root has `.jj`, when the SessionStart hook reports undescribed changes in the working copy, when switching to a new task in the same session, or whenever you would reach for `git checkout -b`, `git switch -c`, or `git branch <name>` in a jj repository.
---

The working copy holds changes for the current task only, so each commit can carry a single reason.

## Constraints

- Claude Code has no TTY. Commands that open an editor or take `--interactive` always fail. Pass `-m "message"`, filesets, and revsets as arguments instead.
- Do not create branches with git in a jj repository. The git-prefer-jj hook blocks `git checkout -b`, `git switch -c`, `git branch <name>`, and `git commit`.

## Steps

1. If the SessionStart hook reported undescribed changes, ask the user how to handle them with AskUserQuestion before any other work. Offer only the options the hook lists:
   - `jj describe -m "..."` to describe the changes
   - `jj abandon` to discard them
   - `jj new <base>` to leave them as they are and start a new working copy
2. Start the task with `jj new <base>`. `<base>` is the bookmark the task depends on. Use `main` when the task depends on nothing else.
3. When a new task begins in the same session, finish the current commit first (see the commit-message skill), then run `jj new <base>` again.
