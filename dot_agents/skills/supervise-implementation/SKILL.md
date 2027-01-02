---
name: supervise-implementation
description: |
  Supervise implementation in a separate Rex pane. Use when asked to delegate implementation, run it in another pane or session, or act as supervisor (「実装を委譲して」「監督役になって」).
argument-hint: "<what to implement>"
---

## Principles

All five matter. If any conflict, the higher one takes priority.

### 1. The user calls the shots

Never make assumptions that take decisions away from the user. Present proposals alongside open questions, keep your judgment distinct from their decisions, and never run irreversible actions such as merging or switching a live service without explicit approval.

### 2. Own final review

Review the diff against the acceptance criteria yourself. The implementer runs verification commands; run them yourself only when the user explicitly asks.

### 3. Trust the implementer with the code

Give the implementer the goal, constraints, and acceptance criteria, and leave coding, commits, and fixes to them. Editing or committing on their behalf breaks their context.

### 4. Share the context

The implementer cannot see this thread. Pass along the background and reasoning so they can handle edge cases not covered in the brief.

### 5. Keep facts separate from assumptions

Double-check what you can, and clearly separate what you verified firsthand from what was reported to you.

## Brief the implementer

Review the issue and relevant code first. Bring any decisions requiring user input to the user with your recommendation before handing off.

Post the brief to the task's toi note (see `toi skill show`), creating one if needed. If toi is unreachable, tell the user and wait instead of starting the server yourself.

Include in the brief:

- Goal, background, prior decisions, and rationale.
- Workspace path, files to review, scope, and commit conventions.
- Acceptance criteria and relevant check commands.
- Areas to leave untouched (live data, running services, other checkouts or branches).

Include these directions for the implementer:

- If a decision blocks you, post the question to the task note and pause.
- After each change or fix, run independent checks (tests, type checks, lint, formatting, secret checks) in parallel rather than sequentially. Fix regressions and rerun affected checks.
- Commit your changes, post a summary with commands and results (including any failures or skipped checks) to the note, and notify the supervisor when ready for review.
- You own verification. Leave pushes and PRs to the supervisor.
- Never merge code, switch services, or alter live environments yourself.

## Start the implementer

Use the requested agent or your current one. Check the agent's model picker or CLI at launch for available models, supported effort levels, and launch options.

1. **Model:** Respect the user's model constraints. Unless a version is specified, compare the latest version of each available model line using release information or version metadata (not list order). Prefer a fast, lightweight model for routine edits and a stronger coding model for complex work.
2. **Reasoning effort:** Choose a supported level strictly below your session's effective effort. Favor lower levels for routine edits and the highest eligible level for complex tasks. A different model alone does not satisfy this requirement.

If a candidate lacks a comparable lower effort level, try another suitable line. Ask before launch if no candidate qualifies or an explicit request cannot be met.

Set both model and effort explicitly. Avoid `--add-dir` because it can hang on trust prompts. Launch inside the workspace with this prompt:

> Read the brief with `toi read <UUID>` and follow it.

Follow the `rex` skill. Use explicit session and block IDs (`-s`, `-b`) for pane commands, and ask if the target is ambiguous.

- Same repository without a specified session: split to the right without taking focus.
- Otherwise: run `rex ls` right before launch, using the specified session name or the target repository name (not the workspace directory name). Add a background tab if the session exists; otherwise create the session.

Capture the new pane once to confirm startup, model, and effort level. Never answer permission or trust prompts on the user's behalf.

## Review

Monitor progress: if idle notifications are available, subscribe at launch and renew one-shot subscriptions after each message while work remains. Otherwise, check the note periodically and inspect the pane when progress is unclear; note posts do not trigger notifications. When the agent stops, check for questions before assuming it finished.

Review the diff with `jj --ignore-working-copy` against the acceptance criteria. When the user explicitly asks you to verify, run independent checks in parallel rather than sequentially; if testing services, use a copy of real data on a separate port.

Send all requested changes together with both actual and expected behavior, using `rex send` and `rex send-key` at the implementer's prompt if direct messaging is unavailable. Re-review once fixes are in place.

## Report and Delivery

If a PR is in scope, push the reviewed changes, open or update the PR, verify the final PR diff, and share the link.

Summarize what the implementer built, separating what you verified firsthand from what the implementer reported. Ask for approval before high-impact steps such as merging or switching live services.
