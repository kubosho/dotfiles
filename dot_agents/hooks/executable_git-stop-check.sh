#!/bin/bash
# Stop hook
# Blocks stop if a git (non-jj) repository has uncommitted changes

set -euo pipefail

command -v jq >/dev/null 2>&1 || exit 0
command -v git >/dev/null 2>&1 || exit 0

INPUT=$(cat)
CWD=$(echo "$INPUT" | jq -r '.cwd')

# The agent already continued once because of a stop hook. Allow stop so that
# a deliberate decision not to commit does not loop forever.
[[ "$(echo "$INPUT" | jq -r '.stop_hook_active // false')" == "true" ]] && exit 0

cd "$CWD" 2>/dev/null || exit 0
ROOT=$(git rev-parse --show-toplevel 2>/dev/null) || exit 0

# jj repositories (including colocated ones) are handled by jj-stop-check.sh
[[ -d "$ROOT/.jj" ]] && exit 0

STATUS=$(git status --porcelain 2>/dev/null || echo "")
[[ -z "$STATUS" ]] && exit 0

jq -n --arg reason "[git-workflow] Working tree has uncommitted changes. Commit them with: git add <files> && git commit -m \"type: summary\"
If they should stay uncommitted (e.g. the user said not to commit), say so and stop.
Changed files:
$STATUS" \
  '{decision: "block", reason: $reason}'

exit 0
