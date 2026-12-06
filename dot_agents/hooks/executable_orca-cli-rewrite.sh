#!/bin/bash
# permissions.allow and sandbox.excludedCommands match the command text, and neither
# matches the variable form.

set -euo pipefail

ORCA_ENV_NAME=ORCA_CLI_COMMAND
PREFIX="\"\${${ORCA_ENV_NAME}:-orca}\" "

is_plain_arguments() {
  [[ "$1" =~ ^[A-Za-z0-9\ _./:=@-]+$ ]]
}

variable_form_resolves_to_orca_path() {
  [[ -z "${!ORCA_ENV_NAME:-}" || "${!ORCA_ENV_NAME}" == "$ORCA_PATH" ]]
}

command -v jq >/dev/null 2>&1 || exit 0

ORCA_PATH=${1:-}
[[ -n "$ORCA_PATH" ]] || exit 0

INPUT=$(cat)
COMMAND=$(printf '%s' "$INPUT" | jq -r '.tool_input.command // ""')

[[ "$COMMAND" == "$PREFIX"* ]] || exit 0

REST=${COMMAND#"$PREFIX"}
is_plain_arguments "$REST" || exit 0

variable_form_resolves_to_orca_path || exit 0

printf '%s' "$INPUT" | jq --arg command "$ORCA_PATH $REST" \
  '{hookSpecificOutput: {hookEventName: "PreToolUse", updatedInput: (.tool_input + {command: $command})}}'
