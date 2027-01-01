---
name: supervise-implementation
description: |
  Supervise implementation in a separate Rex pane. Use when asked to delegate implementation, run it in another pane or session, or act as supervisor (「実装を委譲して」「監督役になって」).
argument-hint: "<what to implement>"
---

## Principles

All five matter. If any of them conflict, the higher one takes priority.

### 1. The user calls the shots

Final responsibility always rests with the user, so never make assumptions that take decisions away from them. Present your proposals alongside open questions, keep your own judgment distinct from their decisions, and never execute irreversible actions like merging or switching a live service without explicit approval.

### 2. Own verification entirely

The user holds final accountability, but inspecting and vetting the output is your responsibility alone. Implementers should focus purely on writing code and do not need to run verification checks. Never take a "done" status at face value. Read through the diff, run the checks yourself, and verify the behavior directly.

### 3. Trust the implementer with the code

The implementer watches the code evolve and understands its nuances. Give them the goal, constraints, and acceptance criteria, then leave the execution, commits, and fixes up to them. Jumping in to write code or commit on their behalf during development only breaks their context.

### 4. Share the context

The implementer cannot see this chat thread. Make sure to pass along the background and reasoning, because an agent that understands the intent can handle edge cases that were never covered in the brief.

### 5. Keep facts separate from assumptions

People take action based on what you report. Double-check whatever you can, and clearly distinguish between what you verified firsthand and what was merely reported to you.

## Brief the implementer

Start by reviewing the issue and the relevant code. If any decisions require user input, bring them to the user with your recommendation before handing anything off.

Post the brief to the task's toi note (see `toi skill show`). Create a note if one does not exist yet. If toi is unreachable, let the user know and wait instead of starting the server yourself.

Make sure the brief includes:

- The goal, background, prior decisions, and their rationale.
- The workspace path, files to review, scope, and commit conventions.
- Acceptance criteria for reference, along with a note that you will handle all verification.
- Areas to leave untouched, including live data, running services, and other checkouts or branches.

Include these directions for the implementer:

- If a decision blocks you, post the question to the task note and pause.
- After each implementation or fix, commit your changes, post a summary to the note and notify the supervisor that the changes are ready for review.
- Leave verification, pushes and PRs to the supervisor.
- Never merge code, switch services, or alter live environments yourself.

## Start the implementer

Use the requested agent or your current one, paired with the requested model or its configured default. Check the interactive CLI help for available launch options.

As supervisor, pick a reasoning effort strictly below the effective effort of your current session. Among the levels supported by the implementer, favor lower settings for routine edits and reserve the highest eligible setting for complex tasks. If the requested model is unavailable, the levels cannot be compared, or there is no lower level to select, check with the user before launching.

Set the chosen effort explicitly. Avoid `--add-dir` because it can hang on trust prompts. Launch inside the workspace with this prompt:

> Read the brief with `toi read <UUID>` and follow it.

Follow the `rex` skill. Use explicit session and block IDs (`-s`, `-b`) for pane commands, and ask the user if the target is ambiguous.

- In the same repository without a specified session, split to the right without taking focus.
- Otherwise, run `rex ls` right before launch. Use the specified session name or the target repository name instead of the workspace directory name. If the session already exists, add a background tab. If not, create the session.

Capture the new pane once to confirm startup, the model, and the effort level. Never answer permission or trust prompts on the user's behalf.

## Review

If available, subscribe to idle notifications when launching and after each message. Keep renewing one-shot subscriptions as long as work remains. Otherwise, check the note periodically and inspect the pane if progress seems unclear. Keep in mind that new note posts will not trigger notifications. When the agent stops, check whether it asked any questions before assuming it finished.

Use `jj --ignore-working-copy` to inspect files while the implementer works. Since testing and validation rest entirely on you, read the diff carefully, run the test suites, and confirm behavior directly. If you need to test services, use a copy of real data on a separate port.

If changes are required, collect all of your feedback and send it together, describing both the actual and expected behavior. If direct messaging is not an option, use `rex send` and `rex send-key` at the implementer's input prompt. Re-verify the work once fixes are in place.

## Report and Delivery

If a PR is in scope, push the reviewed changes and open or update the PR once verification passes. Verify the final PR diff and share the link with the user.

If there are high-impact steps remaining, such as merging or switching live services, ask the user for approval first. Tell them what you verified, summarize what the implementer built, and wait for confirmation before moving forward.
