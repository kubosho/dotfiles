#!/bin/bash
# Stop hook
# Blocks stop when the final reply is written mostly in English, so that the
# reply is rewritten in Japanese before it reaches the user.

set -euo pipefail

# exit 0 = skip hook silently (allow stop)
# Conditions: python3 not installed, the hook already blocked once in this
# stop (stop_hook_active), no reply text found, or the reply is Japanese
command -v python3 >/dev/null 2>&1 || exit 0

python3 -I -c '
import json, re, sys

hook = json.load(sys.stdin)
# One retry only: a second block in the same stop could loop forever.
if hook.get("stop_hook_active"):
    sys.exit(0)

text = hook.get("last_assistant_message")
if not isinstance(text, str):
    text = None
    path = hook.get("transcript_path")
    if path:
        with open(path, encoding="utf-8") as transcript:
            for line in transcript:
                try:
                    entry = json.loads(line)
                except ValueError:
                    continue
                if entry.get("type") != "assistant":
                    continue
                content = entry.get("message", {}).get("content")
                if not isinstance(content, list):
                    continue
                parts = [c.get("text", "") for c in content if c.get("type") == "text"]
                if any(p.strip() for p in parts):
                    text = "\n".join(parts)
if not text:
    sys.exit(0)

# Code, commands, paths and URLs stay in English whatever the reply language.
# A fence closes only on a line of the same character at least as long as the
# opening one, so a ``` block nested in a ```` block stays inside it. An
# unclosed fence runs to the end of the reply. A backtick fence cannot have a
# backtick after it on the same line, so ```foo``` is inline code, not a fence.
prose_lines = []
fence = None
for line in text.split("\n"):
    if fence is None:
        opening = re.match(r"\s*(`{3,}(?=[^`]*$)|~{3,})", line)
        if opening:
            fence = opening.group(1)
        else:
            prose_lines.append(line)
    elif re.fullmatch(r"\s*" + re.escape(fence[0]) + "{" + str(len(fence)) + r",}\s*", line):
        fence = None
prose = "\n".join(prose_lines)
prose = re.sub(r"`[^`\n]*`", " ", prose)
prose = re.sub(r"https?://\S+", " ", prose)

japanese = len(re.findall(r"[぀-ヿ㐀-䶿一-鿿]", prose))
latin = len(re.findall(r"[A-Za-z]", prose))

# Japanese prose carries a few English identifiers, so a reply counts as
# English only when Latin letters clearly outweigh Japanese characters.
if latin >= 30 and japanese * 2 < latin:
    print(json.dumps({
        "decision": "block",
        "reason": (
            "[japanese-reply] The last reply is written mostly in English "
            f"({latin} Latin letters, {japanese} Japanese characters outside code). "
            "Rewrite the same reply in Japanese. Keep code, commands and identifiers as they are."
        ),
    }, ensure_ascii=False))
'

exit 0
