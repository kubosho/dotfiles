---
name: jj-rewrite
description: |
  Rewrite existing commits in a Jujutsu (jj) repository without losing bookmarks. Use this whenever you run `jj squash`, `jj rebase`, `jj abandon`, or `jj split` on commits that already exist, including folding review fixes into an earlier commit or moving changes between commits.
---

Bookmarks stay attached to the rewritten commits, so a later push updates the branch the user expects.

## Constraints

- Claude Code has no TTY. Commands that open an editor or take `--interactive` always fail. Pass `-m "message"`, filesets, and revsets as arguments instead.

## Steps

1. Run the rewrite command.
2. Check bookmark attachment with `jj log -r '::@ ~ root()' --limit 10`.
3. Act on the output:
   - Every bookmark appears with a local name on the expected commit: proceed.
   - A bookmark appears only as `<name>@origin` with no local counterpart: reattach it with `jj bookmark set <name> -r <rev>`, then run the log again to confirm.
