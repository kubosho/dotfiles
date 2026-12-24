#!/bin/sh
set -eu
phase=$1
call=$2

for snapshot_dir in "${TMPDIR:-/tmp}"/edit.*; do
  if [ -L "$snapshot_dir" ] || [ ! -O "$snapshot_dir" ]; then continue; fi
  path=$(cat "$snapshot_dir/path" 2> /dev/null) || continue
  original=$snapshot_dir/original.$call
  merged=$snapshot_dir/merged.$call

  if [ "$phase" = before ]; then
    if [ -e "$path" ]; then cp "$path" "$original"; else : > "$original"; fi
  elif [ -e "$original" ] && [ -e "$path" ]; then
    if git merge-file -pq "$snapshot_dir/before" "$original" "$path" > "$merged"; then
      mv "$merged" "$snapshot_dir/before"
    fi
  fi
done
