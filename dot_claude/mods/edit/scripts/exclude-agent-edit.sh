#!/bin/sh
set -eu
edited=$1

work_dir=$(mktemp -d "${TMPDIR:-/tmp}/agent-edit.XXXXXX")
trap 'rm -r "$work_dir"' EXIT
cat > "$work_dir/original"

for snapshot_dir in "${TMPDIR:-/tmp}"/edit.*; do
  if [ -L "$snapshot_dir" ] || [ ! -O "$snapshot_dir" ]; then continue; fi
  opened=$(cat "$snapshot_dir/path" 2> /dev/null) || continue
  [ "$edited" -ef "$opened" ] || continue
  if git merge-file -pq "$snapshot_dir/before" "$work_dir/original" "$edited" > "$work_dir/merged"; then
    cp "$work_dir/merged" "$snapshot_dir/before"
  fi
done
