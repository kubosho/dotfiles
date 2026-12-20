#!/bin/sh
set -eu
: "${REX_BLOCK:?Rex のペインで実行してください}"
path=$1
line=${2:-}

case $path in "~/"*) path=$HOME/${path#"~/"} ;; esac
if [ -d "$path" ]; then
  echo "ディレクトリは開けません: $path" >&2
  exit 1
fi
dir=$(cd "$(dirname "$path")" && pwd)
path=$dir/$(basename "$path")

label=$(jq -rn --arg path "$path" '"edit " + $path[-120:]')
opened=$(rex api call -s "$REX_BLOCK" session.list_blocks '{}' |
  jq -r --arg label "$label" 'first(.blocks[] | select(.label == $label and .placement == "placed") | .block_id) // empty')
if [ -n "$opened" ]; then
  rex focus "$opened" -s "$REX_BLOCK" > /dev/null
  exit
fi

snapshot_dir=$(mktemp -d "${TMPDIR:-/tmp}/edit.XXXXXX")
trap 'rm -r "$snapshot_dir"' EXIT
if [ -e "$path" ]; then cp "$path" "$snapshot_dir/before"; fi

edit_then_focus_agent='
  agent=$1
  shift
  eval "$(git var GIT_EDITOR) \"\$@\""
  rex focus "$agent" -s "$agent"
'
editor=$(rex split -b "$REX_BLOCK" --split=right --label "$label" -c "$PWD" -- \
  sh -c "$edit_then_focus_agent" edit "$REX_BLOCK" ${line:+"+$line"} "$path")
rex wait "$editor" -s "$REX_BLOCK" > /dev/null || true

diff -uN --label "before $path" --label "after $path" "$snapshot_dir/before" "$path" || [ $? = 1 ]
