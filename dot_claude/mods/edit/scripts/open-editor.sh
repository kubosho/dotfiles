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
opened_at=$(date +%Y-%m-%dT%H:%M:%S%z)

edit_then_focus_agent='
  agent=$1
  shift
  eval "$(git var GIT_EDITOR) \"\$@\""
  rex focus "$agent" -s "$agent"
'
editor=$(rex split -b "$REX_BLOCK" --split=right --label "$label" -c "$PWD" -- \
  sh -c "$edit_then_focus_agent" edit "$REX_BLOCK" ${line:+"+$line"} "$path")
rex wait "$editor" -s "$REX_BLOCK" > /dev/null || true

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
