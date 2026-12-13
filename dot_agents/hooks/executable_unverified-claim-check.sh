#!/bin/bash

set -euo pipefail

command -v python3 >/dev/null 2>&1 || exit 0

python3 -I -c '
import json, re, sys

hook = json.load(sys.stdin)
if hook.get("stop_hook_active"):
    sys.exit(0)

text = hook.get("last_assistant_message")
if not isinstance(text, str) or not text.strip():
    sys.exit(0)

def strip_code_and_quotes(text):
    text = re.sub(r"```.*?```", "\n", text, flags=re.S)
    text = re.sub(r"`[^`\n]*`", " ", text)
    text = re.sub(r"「[^」]*」", "", text)
    return re.sub(r"^\s*>.*$", "", text, flags=re.M)

prose = strip_code_and_quotes(text)

unverified = re.compile(
    r"確かめていな|確かめてな|確かめていません"
    r"|確認していな|確認してな|確認していません"
    r"|検証していな|検証していません"
    r"|未確認|未検証"
    r"|推測(?!じゃ|せず)"
    r"|unverified|not verified|haven.t (?:verified|checked)|didn.t (?:verify|check)",
    re.I,
)
cannot_check = re.compile(
    r"確かめられな|確かめようがな|確かめる手段がな|確かめる方法がな"
    r"|確認できな|確認しようがな|確認する手段がな|確認する方法がな"
    r"|cannot (?:verify|check)|can.t (?:verify|check)|no way to (?:verify|check)",
    re.I,
)
negated = re.compile(r"[^、,]{0,6}?ではな")

def claims_unverified(sentence):
    return any(
        not negated.match(sentence, m.end())
        for m in unverified.finditer(sentence)
    )

hits = []
for sentence in re.split(r"[。！？!?\n]+", prose):
    if claims_unverified(sentence) and not cannot_check.search(sentence):
        hits.append(sentence.strip())

if hits:
    quoted = "\n".join(f"- {s}" for s in hits[:5])
    print(json.dumps({
        "decision": "block",
        "reason": (
            "[unverified-claim] Please provide proof for these unverified points from your last reply.\n"
            f"{quoted}\n"
            "Rewrite the reply using only verified facts from the official documentation or the source, "
            "and do not guess. "
            "For each verified point, include the exact URL and quote the relevant passage directly from the page."
        ),
    }, ensure_ascii=False))
'

exit 0
