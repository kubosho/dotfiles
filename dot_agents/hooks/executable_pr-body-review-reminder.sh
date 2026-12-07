#!/bin/bash
# PostToolUse hook for Bash tool
# After git rebase or git push on a branch with an open PR, remind to check the PR body against the current code.

set -euo pipefail

command -v jq >/dev/null 2>&1 || exit 0
command -v gh >/dev/null 2>&1 || exit 0

INPUT=$(cat)
COMMAND=$(echo "$INPUT" | jq -r '.tool_input.command // ""')
CWD=$(echo "$INPUT" | jq -r '.cwd')

# Same segment rule as git-prefer-jj.sh, so `git push` inside a quoted message does not match.
GIT_LEAD='(^|[;|&(][[:space:]]*)git[[:space:]]+(-C[[:space:]]+[^[:space:]]+[[:space:]]+)?'
[[ "$COMMAND" =~ ${GIT_LEAD}(rebase|push)([[:space:]]|$) ]] || exit 0

TARGET_DIR="$CWD"
if [[ "$COMMAND" =~ cd[[:space:]]+([^[:space:]\&\;\|]+) ]]; then
  CANDIDATE="${BASH_REMATCH[1]}"
  [[ "$CANDIDATE" = /* ]] && TARGET_DIR="$CANDIDATE" || TARGET_DIR="$CWD/$CANDIDATE"
elif [[ "$COMMAND" =~ git[[:space:]]+-C[[:space:]]+([^[:space:]]+) ]]; then
  CANDIDATE="${BASH_REMATCH[1]}"
  [[ "$CANDIDATE" = /* ]] && TARGET_DIR="$CANDIDATE" || TARGET_DIR="$CWD/$CANDIDATE"
fi

PR=$(cd "$TARGET_DIR" && gh pr view --json number,url,state 2>/dev/null) || exit 0
[[ "$(echo "$PR" | jq -r '.state')" == "OPEN" ]] || exit 0

NUMBER=$(echo "$PR" | jq -r '.number')
URL=$(echo "$PR" | jq -r '.url')

jq -n --arg ctx "[pr-body-review] This branch has open PR #$NUMBER ($URL). Fetch the live body with \`gh pr view $NUMBER --json body,baseRefName\` and check it against the current code and base branch: stacked-on or base statements, comparison targets in the verification steps, test scope and paths, and changes added while resolving conflicts. Fix any statement that no longer holds before reporting the rebase or push as done." \
  '{hookSpecificOutput: {hookEventName: "PostToolUse", additionalContext: $ctx}}'
