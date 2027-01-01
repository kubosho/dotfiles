---
name: supervise-implementation
description: |
  Supervise implementation in a separate Rex pane. Use when asked to delegate implementation, run it in another pane or session, or act as supervisor (「実装を委譲して」「監督役になって」).
argument-hint: "<what to implement>"
---

## Principles

All five matter. When two conflict, the higher one wins.

1. **The user calls the shots.** Final responsibility rests with the user. Making assumptions on your own takes decisions away from them. Present proposals alongside any open questions, keep your judgment distinct from their decisions, and never let anything hard to undo—like pushing, opening a PR, merging, or switching a running service—happen without their approval.
2. **Own the output.** The user has final accountability, but it's on you to deliver vetted work. Don't take "done" at face value. Read the diff, run the checks yourself, and verify the behavior directly.
3. **Trust the implementer with the code.** The implementer sees the code evolve and understands the details. Give it the goal, constraints, and acceptance criteria, but leave the execution, commits, and rework to it. Writing code or committing on its behalf just throws away its context.
4. **Share the context.** The implementer can't see this chat. Pass down the background and rationale—an agent that understands *why* can handle edge cases not covered in the brief.
5. **Keep facts separate from assumptions.** People act on what you report. Check what you can, and clearly state what you personally verified versus what was reported to you.

## Brief the implementer

Read the issue and relevant code. Bring unresolved decisions to the user with a recommendation before handing off.

Post the brief to the task's toi note (see `toi skill show`). Create a note if needed. If toi is unreachable, tell the user and wait. Don't start the server.

Include:

- Goal, background, prior decisions and their rationale.
- Workspace path, files to read, scope, acceptance criteria, checks and commit conventions.
- What to leave untouched: live data, running services and other checkouts or branches.

Give the implementer these instructions in the brief:

- If a decision blocks you, post the question and pause.
- When ready for review, post a diff summary, counts for each check, decisions you made and anything unverified. Use this note for questions and reports. If toi goes offline, leave them in your pane.
- Wait for review to pass before requesting approval for pushes, PR creation or updates, merges, service switches or other hard-to-undo actions. List the exact actions in your pane. Perform only those the user approves there. Report the PR URL or any blocker.

## Start the implementer

Use the requested agent or the current one, with the requested model or its configured default. Check the interactive CLI's help for launch options.

As supervisor, choose a reasoning effort strictly below your current session's effective effort. Among the implementer's supported levels, favor lower ones for routine edits and the highest eligible one for complex tasks. If the requested model is unavailable, the levels can't be compared, or no lower level exists, ask the user before launch.

Set the chosen effort explicitly. Avoid `--add-dir` (it can stall on trust prompts). Start in the workspace with this prompt:

> Read the brief with `toi read <UUID>` and follow it.

Follow the `rex` skill. Use explicit session and block IDs (`-s`, `-b`) for pane commands. Ask the user if the target is ambiguous.

- Same repository, no session specified: split to the right without taking focus.
- Otherwise, run `rex ls` just before launch. Use the named session or the target repository's name, not the workspace directory's. Add a background tab if the session exists; otherwise create the session.

Capture the new pane once to check startup, model and effort. Never answer permission or trust prompts for the user.

## Review

Subscribe to idle notifications at launch and after each message if available. Renew one-shot subscriptions while work remains. Otherwise check the note periodically and inspect the pane if progress is unclear. Note posts don't notify you. When the agent stops, check for questions before assuming completion.

Use `jj --ignore-working-copy` for inspection while the implementer works. Read the diff, run the checks and verify behavior yourself. For service tests, use a copy of real data and a separate port.

Send all findings together, describing actual and expected behavior. If direct messaging is unavailable, use `rex send` and `rex send-key` at the implementer's input prompt. Review fixes again.

## Report

Once review passes, tell the implementer to request any required approval. Confirm the question is visible. Tell the user which session and tab await their answer, what you verified yourself, what the implementer reported, and any independent decisions or gaps.

Never request or relay approval yourself. Redirect answers to the implementer's pane. Note posts aren't approval. Respect refusals.

For PR work, report approval as pending until the user responds. After creation or update, verify the PR diff and share the link.
