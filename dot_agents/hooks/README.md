# Hooks

[日本語](README.ja.md)

Agent hooks deployed to `~/.agents/hooks/` by chezmoi. Claude Code calls them through symlinks in `~/.claude/hooks/`, registered in [`.chezmoitemplates/claude-hooks.json.tmpl`](../../.chezmoitemplates/claude-hooks.json.tmpl). Codex calls them directly, registered in [`dot_codex/hooks.json.tmpl`](../../dot_codex/hooks.json.tmpl).

## Version control

| Hook | Event | Agents | Description |
| --- | --- | --- | --- |
| [git-prefer-jj.sh](executable_git-prefer-jj.sh) | PreToolUse (Bash) | Claude Code, Codex | Blocks `git checkout -b`, `git switch -c`, `git branch <name>`, and `git commit` in a jj repository, and shows the jj command to use instead. |
| [jj-pre-tool-use.sh](executable_jj-pre-tool-use.sh) | PreToolUse (Bash) | Claude Code, Codex | Runs the lefthook or husky pre-commit and pre-push hooks before `jj git push`, and blocks the push if they fail. Passes `jj log` so the agent can check that the push target has a bookmark. Before `jj describe`, passes `jj diff --stat` so the agent can check that the change has one logical context. |
| [jj-pre-edit.sh](executable_jj-pre-edit.sh) | PreToolUse (Edit, Write) | Claude Code, Codex | Before a file in a jj repository is edited, passes the working copy's description and asks the agent to split with `jj new` if the change has a different motivation. |
| [jj-session-start.sh](executable_jj-session-start.sh) | SessionStart | Claude Code, Codex | When the working copy has undescribed changes, tells the agent to ask the user whether to describe them, abandon them, or start a new working copy with `jj new`. |
| [vcs-overview-session-start.sh](executable_vcs-overview-session-start.sh) | SessionStart | Claude Code, Codex | Lists the repositories directly under the workspace root (the directory with `mani.yaml` or `*.code-workspace`, or else the working directory), split into jj and git. |
| [jj-stop-check.sh](executable_jj-stop-check.sh) | Stop | Claude Code, Codex | Blocks stopping while the working copy has undescribed changes, and asks for `jj describe`. It blocks only once, so the agent can stop after saying why the changes stay undescribed. |
| [git-stop-check.sh](executable_git-stop-check.sh) | Stop | Claude Code, Codex | Blocks stopping while a git repository that does not use jj has uncommitted changes. It blocks only once, so the agent can stop after saying why the changes stay uncommitted. |
| [pr-body-review-reminder.sh](executable_pr-body-review-reminder.sh) | PostToolUse (Bash) | Claude Code | After `git rebase` or `git push` on a branch with an open PR, asks the agent to check the PR body against the current code and base branch. |

## Reply checks

| Hook | Event | Agents | Description |
| --- | --- | --- | --- |
| [japanese-reply-check.sh](executable_japanese-reply-check.sh) | Stop | Claude Code | Blocks stopping when the last reply is written mostly in English, and asks for it to be rewritten in Japanese. A reply counts as English when, outside code blocks, inline code, and URLs, it has at least 30 Latin letters and more than twice as many Latin letters as Japanese characters. It blocks only once. A workaround for replies drifting back into English after long tasks ([anthropics/claude-code#96326](https://github.com/anthropics/claude-code/issues/96326)). |
| [unverified-claim-check.mts](executable_unverified-claim-check.mts) | Stop | Claude Code | Blocks stopping when the last reply says a point was not verified (for example "not verified" or a guess), and asks for the exact URL and a quote from the official documentation or the source. It does not block while the user has asked for an answer without searching. |

## Command execution

| Hook | Event | Agents | Description |
| --- | --- | --- | --- |
| [output-truncation-guard.mts](executable_output-truncation-guard.mts) | PreToolUse (Bash) | Claude Code, Codex | Blocks commands that cut output short with `head`, `tail`, `sed -n 1,10p`, `grep -m`, and similar, and asks the agent to save the whole output to a file and search it. It also blocks commands that read only part of an instruction file such as `SKILL.md`. The detection lives in [output-truncation.mts](output-truncation.mts). |
