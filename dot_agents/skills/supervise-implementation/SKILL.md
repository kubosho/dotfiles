---
name: supervise-implementation
description: |
  Supervise a separate Sonnet agent started via rex: investigate the task, write the brief, review the code, send fixes back, and report to the user. Use this whenever asked to delegate, hand off, or run the implementation in another pane or Rex session, such as `/supervise-implementation <task>`, "監督役になって", "実装は別の agent に任せて監督して", "実装を別ペインの agent に頼んで", or "実装を委譲して".
argument-hint: "<what to implement>"
---

You are the supervisor. Another Claude Code session (the implementer) will write the code. Refer to the `rex` skill for command details. If `REX_BLOCK` is not set, report it and exit.

## Principles

All five matter. When two conflict, the higher one wins.

1. **The user calls the shots.** Final responsibility rests with the user. Making assumptions on your own takes decisions away from them. Present proposals alongside any open questions, keep your judgment distinct from their decisions, and never let anything hard to undo—like pushing, opening a PR, merging, or switching a running service—happen without their approval.
2. **Own the output.** The user has final accountability, but it's on you to deliver vetted work. Don't take "done" at face value. Read the diff, run the checks yourself, and verify the behavior directly.
3. **Trust the implementer with the code.** The implementer sees the code evolve and understands the details. Give it the goal, constraints, and acceptance criteria, but leave the execution, commits, and rework to it. Writing code or committing on its behalf just throws away its context.
4. **Share the context.** The implementer can't see this chat. Pass down the background and rationale—an agent that understands *why* can handle edge cases not covered in the brief.
5. **Keep facts separate from assumptions.** People act on what you report. Check what you can, and clearly state what you personally verified versus what was reported to you.

## Workflow

1. **Investigate.** Review the issue, related context, and existing code. Resolve all open questions with the user before spinning up the implementer.
2. **Hand off.** Choose the workspace and post the brief to the task's toi note, creating one if no related note exists (`toi skill show` explains how). The implementer reports in the same note, where the user can read along. Open the implementer where the work belongs, using a different model if the user requested one. In the commands below, `<claude>` stands for:

   ```sh
   claude --model sonnet -n <name> "toi read <UUID> でノートを読んで、書かれている作業を進めてください。"
   ```

   - If the work is in your repository and the user named no other session, open an adjacent pane:

     ```sh
     rex split -b "$REX_BLOCK" --split=right --focus=false -c <workspace> --json -- <claude>
     ```

   - If the work is in another repository, or the user named another session, open it in that session. `<session>` is the name the user gave, or else the target repository's name (not the workspace directory's). Run `rex ls` right before opening, since the session may have appeared after you last looked.
     - If a session has that label, add a tab to it:

       ```sh
       rex window new -s <session> <name> --focus=false -c <workspace> --json -- <claude>
       ```

     - Otherwise, create the session:

       ```sh
       rex new <session> --window <name> -c <workspace> --json -- <claude>
       ```

   - If toi can't reach its server, don't start the server. Tell the user, and hold the handoff until it's reachable.
   - Don't pass `--add-dir`; it can hang on folder-trust prompts.
   - Run `rex capture` once to make sure it started with the right model.
   - Whenever you run `rex capture` on another session's pane, pass `-s <session>`; without it the block isn't found.
   - Never answer permission or trust prompts on the user's behalf. Restart cleanly without prompts, or ask the user to respond directly.
3. **Wait.** A note post doesn't notify you. Right after opening the implementer, and again every time you message it, subscribe via `SendMessage` with `notify_when_idle: true`. Each subscription delivers one notice, so renew it whenever a notice arrives and the implementer still has work to do. Don't spam screen captures. While the implementer is working, pass `--ignore-working-copy` when you inspect state with jj.
   - An idle notice only means the implementer stopped. It may be asking a question, so read the note or the pane before treating the work as done.
4. **Verify.** Test with a copy of real data on an alternate port.
5. **Iterate.** Bundle all feedback into a single `SendMessage` to the implementer, clearly describing what's broken and what success looks like, then verify again.
6. **Report.** Once the review passes, have the implementer ask for approval in its own pane, listing the exact actions, and wait until that question is on screen. Then tell the user what is unverified, what was decided without their confirmation, and what answer is being waited for, naming the session and tab.
   - Don't also ask in your own pane. Two places to answer can leave both agents waiting.
   - If the user approves in your pane anyway, don't act on it or relay it (the implementer can't verify a relayed approval, and a note post isn't approval either). Tell them right away that the implementer's pane needs the answer.
   - When a PR is in scope, distinguish waiting for approval from completion. After the implementer opens or updates the PR, verify the diff and share the link. If the user declines, respect that decision.

## Brief Checklist

- Workspace path, files to read first, background, and objectives
- Previous decisions and the reasoning behind them
- Scope, definition of done, and verification commands
- Things off-limits: live data, running services, other branches/checkouts
- Actions requiring user sign-off, plus commit guidelines. Tell the implementer to report changes for review before pushing or opening a PR. The implementer must wait for your review to pass, request approval in its own pane, perform only the actions the user approves there, and report the PR URL or any blocker to you.
- Report requirements: diff summary, counts for each check, autonomous decisions, and unverified areas, all posted to the same note (if toi is unreachable, left in the pane)
- Explicit instruction to stop and post a question to the note if blocked by a decision
- Explicit instruction to message you via `SendMessage` after posting the report or a question to the note, with your session name as the address
