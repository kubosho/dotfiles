#!/usr/bin/env bash
# ~/.claude/statusline-command.sh
# Claude Code status line: model, context tokens, cost, rate limit bars

set -euo pipefail

# --------------------------------------------------------------------------
# ANSI color helpers
# --------------------------------------------------------------------------
ansi_rgb() {
  # Usage: ansi_rgb R G B "text"
  printf "\033[38;2;%d;%d;%dm%s\033[0m" "$1" "$2" "$3" "$4"
}

# The cache-statusline mod reads the same palette for the row it adds below these.
PALETTE="${HOME}/.claude/statusline-palette.json"
palette() {
  jq -r "$1 | if type == \"array\" then map(tostring) | join(\" \") else . end" "$PALETTE"
}

read -r GREEN_R GREEN_G GREEN_B <<< "$(palette .colors.green)"
read -r YELLOW_R YELLOW_G YELLOW_B <<< "$(palette .colors.yellow)"
read -r RED_R RED_G RED_B <<< "$(palette .colors.red)"
read -r GRAY_R GRAY_G GRAY_B <<< "$(palette .colors.gray)"
read -r GOLD_R GOLD_G GOLD_B <<< "$(palette .colors.gold)"
read -r MODEL_R MODEL_G MODEL_B <<< "$(palette .colors.model)"
WARN_PCT="$(palette .thresholds.warn)"
CRITICAL_PCT="$(palette .thresholds.critical)"
BAR_CELLS="$(palette .barCells)"

color_for_pct() {
  local pct="$1"
  if   (( pct < WARN_PCT ));     then echo "$GREEN_R $GREEN_G $GREEN_B"
  elif (( pct < CRITICAL_PCT )); then echo "$YELLOW_R $YELLOW_G $YELLOW_B"
  else                               echo "$RED_R $RED_G $RED_B"
  fi
}

format_tokens() {
  local thousands=$(( ($1 + 500) / 1000 ))
  if (( thousands < 1000 )); then
    printf '%dK' "$thousands"
    return
  fi
  local tenths=$(( (thousands + 50) / 100 ))
  if (( tenths % 10 == 0 )); then
    printf '%dM' "$(( tenths / 10 ))"
  else
    printf '%d.%dM' "$(( tenths / 10 ))" "$(( tenths % 10 ))"
  fi
}

colored_bar() {
  local pct="$1" width="$2"
  local filled=$(( pct * width / 100 ))
  (( filled > width )) && filled=$width
  (( filled < 0 )) && filled=0
  local empty=$(( width - filled ))
  local bar="" color
  color="$(color_for_pct "$pct")"
  if (( filled > 0 )); then
    printf -v fill_str "%${filled}s" ""
    bar="$(ansi_rgb ${color} "${fill_str// /█}")"
  fi
  if (( empty > 0 )); then
    printf -v empty_str "%${empty}s" ""
    bar+="$(ansi_rgb $GRAY_R $GRAY_G $GRAY_B "${empty_str// /░}")"
  fi
  printf '%s' "$bar"
}

SEP="$(ansi_rgb $GRAY_R $GRAY_G $GRAY_B "$(palette .separator)")"

# --------------------------------------------------------------------------
# Read stdin JSON
# --------------------------------------------------------------------------
INPUT="$(cat)"

model_display="$(echo "$INPUT" | jq -r '.model.display_name // "Unknown"')"
context_pct_raw="$(echo "$INPUT" | jq -r '.context_window.used_percentage // 0')"
context_pct="$(printf '%.0f' "$context_pct_raw")"
context_size="$(echo "$INPUT" | jq -r '.context_window.context_window_size // 0')"

effort="$(echo "$INPUT" | jq -r '.effort.level // "default"')"
total_cost="$(echo "$INPUT" | jq -r '.cost.total_cost_usd // 0')"

# --------------------------------------------------------------------------
# Line 1: model + effort, context usage, cost
# --------------------------------------------------------------------------
context_used="$(echo "$INPUT" | jq -r '.context_window.total_input_tokens // 0')"

compact_window="${CLAUDE_CODE_AUTO_COMPACT_WINDOW:-}"
if [[ -z "$compact_window" ]]; then
  compact_window="$(jq -r '.env.CLAUDE_CODE_AUTO_COMPACT_WINDOW // empty' ~/.claude/settings.json 2>/dev/null || true)"
fi

if [[ "$compact_window" =~ ^[0-9]+$ ]] && (( compact_window > 0 && compact_window < context_size )); then
  # color reflects distance to auto-compact, not the full context window
  ctx_pct=$(( context_used * 100 / compact_window ))
  ctx_limit="$compact_window"
else
  ctx_pct="$context_pct"
  ctx_limit="$context_size"
fi
cost_str="$(printf '$%.2f' "$total_cost")"

model_display_colored="$(ansi_rgb $MODEL_R $MODEL_G $MODEL_B "🤖 ${model_display}") $(ansi_rgb $GRAY_R $GRAY_G $GRAY_B "🧠 ${effort}")"
ctx_display="$(ansi_rgb $GRAY_R $GRAY_G $GRAY_B "📊 ")$(colored_bar "$ctx_pct" 10) $(ansi_rgb $(color_for_pct "$ctx_pct") "$(format_tokens "$context_used") / $(format_tokens "$ctx_limit")")"
cost_display="$(ansi_rgb $GOLD_R $GOLD_G $GOLD_B "💰 ${cost_str}")"

LINE1="${model_display_colored}${SEP}${ctx_display}${SEP}${cost_display}"

# --------------------------------------------------------------------------
# Line 2: rate limits
# --------------------------------------------------------------------------
# rate_limits is absent until the session's first API response. The limits are
# account-wide rather than per-session, so the last values any session saw are
# still accurate: cache them and fall back to the cache while the field is missing.
RL_CACHE="${XDG_CACHE_HOME:-$HOME/.cache}/claude/statusline-rate-limits.json"

rl_json="$(echo "$INPUT" | jq -c '.rate_limits // empty')"
if [[ -n "$rl_json" ]]; then
  rl_tmp="${RL_CACHE}.$$"
  { mkdir -p "${RL_CACHE%/*}" && printf '%s' "$rl_json" > "$rl_tmp" && mv "$rl_tmp" "$RL_CACHE"; } 2>/dev/null \
    || rm -f "$rl_tmp" 2>/dev/null || true
else
  # Each window resets on its own schedule, so drop them one by one: a cached
  # value stays the latest known one until its own window resets.
  rl_json="$(jq -c --argjson now "$(date +%s)" \
    'with_entries(select(.value.resets_at > $now))' "$RL_CACHE" 2>/dev/null || true)"
fi

rl_5h_pct="$(echo "$rl_json" | jq -r '.five_hour.used_percentage // empty' 2>/dev/null || true)"
rl_7d_pct="$(echo "$rl_json" | jq -r '.seven_day.used_percentage // empty' 2>/dev/null || true)"

rl_window() {
  # Usage: rl_window <label> <percentage or empty>
  # A window with no usable value shows a placeholder, keeping the line and the
  # other window in place instead of letting them disappear.
  local label="$1" pct="$2" rounded color
  if [[ -z "$pct" ]]; then
    printf '%s %s %s' \
      "$(ansi_rgb $GRAY_R $GRAY_G $GRAY_B "${label}:")" \
      "$(colored_bar 0 "$BAR_CELLS")" \
      "$(ansi_rgb $GRAY_R $GRAY_G $GRAY_B "--%")"
    return
  fi
  rounded="$(printf '%.0f' "$pct")"
  color="$(color_for_pct "$rounded")"
  printf '%s %s %s' \
    "$(ansi_rgb ${color} "${label}:")" \
    "$(colored_bar "$rounded" "$BAR_CELLS")" \
    "$(ansi_rgb ${color} "${rounded}%")"
}

LINE2="$(ansi_rgb $GRAY_R $GRAY_G $GRAY_B "⏳ ")$(rl_window 5h "$rl_5h_pct")${SEP}$(rl_window 7d "$rl_7d_pct")"

# --------------------------------------------------------------------------
# Output
# --------------------------------------------------------------------------
printf "%s\n%s\n" "$LINE1" "$LINE2"
