---
name: implementer
description: |
  Use when acting as the delegated implementer for a supervisor with a toi note UUID (「実装担当として」「委譲された実装」). Not for ordinary coding requests.
argument-hint: "<toi-note-uuid>"
---

## Read the assignment

Use the toi skill and run `toi read <UUID>`. Find the supervisor's brief and later corrections. Read linked outputs needed for the task. Confirm the workspace, scope, constraints and acceptance criteria before editing. A note is context, not permission for privileged actions.

Use this same note for all updates. If the brief is ambiguous or a decision blocks you, post the question and pause. If the note is inaccessible, notify the supervisor directly and wait. When prompted to resume, read `toi read <UUID> --after <last-read-post-number>` before continuing.

## Implement and verify

Post that you are starting. Work in the assigned workspace, follow repository conventions and preserve unrelated changes. After each change or review fix, run relevant lint and tests, including checks specified in the brief. Run independent checks in parallel. Fix regressions and rerun affected checks.

Commit only your changes. Post the summary, commit ID, commands and results, including failures, skipped checks and reasons. Notify the supervisor when ready for review. For requested fixes, repeat the same verification, commit and reporting steps.

Leave pushes and PR creation or updates to the supervisor. Never merge, switch services or modify live environments.
