#!/bin/sh
set -eu
: "${REX_BLOCK:?Rex のペインで実行してください}"
mode=$1
path=$2
line=${3:-}

case $path in "~/"*) path=$HOME/${path#"~/"} ;; esac
if [ -d "$path" ]; then
  echo "ディレクトリは開けません: $path" >&2
  exit 1
fi
dir=$(cd "$(dirname "$path")" && pwd)
path=$dir/$(basename "$path")
if [ "$mode" = view ]; then
  if [ ! -e "$path" ]; then
    echo "ファイルがありません: $path" >&2
    exit 1
  fi
  if ! command -v sandbox-exec > /dev/null; then
    echo "/view には macOS の sandbox-exec が必要です" >&2
    exit 1
  fi
fi

label=$(jq -rn --arg mode "$mode" --arg path "$path" '$mode + " " + $path[-120:]')
opened=$(rex api call -s "$REX_BLOCK" session.list_blocks '{}' |
  jq -r --arg label "$label" 'first(.blocks[] | select(.label == $label and .placement == "placed") | .block_id) // empty')
if [ -n "$opened" ]; then
  rex focus "$opened" -s "$REX_BLOCK" > /dev/null
  exit
fi

snapshot_dir=$(mktemp -d "${TMPDIR:-/tmp}/edit.XXXXXX")
trap 'rm -r "$snapshot_dir"' EXIT
if [ -e "$path" ]; then cp "$path" "$snapshot_dir/before"; else : > "$snapshot_dir/before"; fi
printf '%s\n' "$path" > "$snapshot_dir/path"
opened_at=$(date +%Y-%m-%dT%H:%M:%S%z)

content_id() { cksum 2> /dev/null < "$path"; }
content_at_open=$(content_id) || content_at_open=

edit_then_focus_agent='
  agent=$1
  shift
  eval "$(git var GIT_EDITOR) \"\$@\""
  rex focus "$agent" -s "$agent"
'
set --
if [ "$mode" = view ]; then
  set -- sandbox-exec -D "FILE=$(realpath "$path")" \
    -p '(version 1)(allow default)(deny file-write* (literal (param "FILE")))'
fi
editor=$(rex split -b "$REX_BLOCK" --split=right --label "$label" -c "$PWD" -- \
  "$@" sh -c "$edit_then_focus_agent" edit "$REX_BLOCK" ${line:+"+$line"} "$path")

screen_has() {
  rex capture -b "$editor" -s "$REX_BLOCK" > "$snapshot_dir/screen" && grep -q "$1" "$snapshot_dir/screen"
}
reload_external_changes() {
  loaded=$content_at_open
  normal_mode_without_unsaved_edits='^ NOR    '
  while sleep 1; do
    current=$(content_id) || continue
    if [ "$current" = "$loaded" ]; then continue; fi
    screen_has "$normal_mode_without_unsaved_edits" || continue
    rex send-key -b "$editor" -s "$REX_BLOCK" f5 || continue
    sleep 0.2
    if screen_has '^Reloaded from disk'; then loaded=$current; fi
  done
}
reload_external_changes > /dev/null 2>&1 &
reloader=$!
rex wait "$editor" -s "$REX_BLOCK" > /dev/null || true
kill "$reloader" 2> /dev/null || true
wait "$reloader" 2> /dev/null || true
if [ "$mode" = view ]; then exit; fi

quoted() { jq -n --arg text "$1" '$text'; }
jj_recorded() { jj --ignore-working-copy --no-pager --color=never "$@" 2> /dev/null; }

is_already_committed() (
  [ -f "$path" ] && cd "$dir" || return
  name=${path##*/}
  file=cwd-file:$(quoted "$name")
  last_change=$(jj_recorded log -r "::@ & files($file)" -n 1 --no-graph -T commit_id) || last_change=

  if [ -z "$last_change" ]; then
    committed_blob=$(git rev-parse --verify --quiet "HEAD:./$name" 2> /dev/null) &&
      [ "$committed_blob" = "$(git hash-object "$path")" ]
    return
  fi

  snapshotted_into_described_change="
    operation && operation.snapshot() && operation.time().end().after('$opened_at') &&
    commit.description() && self.inter_diff($(quoted "$file")).files()
  "
  jj_recorded file show -r "$last_change ~ description(exact:'')" "$file" > "$snapshot_dir/committed" &&
    cmp -s "$snapshot_dir/committed" "$path" &&
    possible_user_edits=$(jj_recorded evolog -r ::@ --no-graph \
      -T "if($snapshotted_into_described_change, commit.commit_id())") &&
    [ -z "$possible_user_edits" ]
)

if is_already_committed; then exit; fi

diff -uN --label "before $path" --label "after $path" "$snapshot_dir/before" "$path" || [ $? = 1 ]
