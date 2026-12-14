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

# The user can ask for an answer from memory alone. The condition holds for
# the rest of the session until a later message asks for a search again.
no_search = re.compile(
    r"(?:検索|ググ)(?:を|は|も)?(?:一切|絶対に?)?(?:せず|しない(?!と|の|か|なら|場合|ほう|方)|しちゃだめ|禁止|なし)"
    r"|検索(?:ツール)?(?:を|は)?(?:一切)?使わ(?:ず|ない)"
    r"|調べ(?:ず|ないで)"
    r"|(?:知っている|知ってる|持っている|持ってる)(?:知識|情報|範囲)(?:だけ|のみ|で|を出|から|を教え)"
    r"|(?:知識|記憶)(?:だけ|のみ)"
    r"|without (?:searching|browsing|(?:a |any )?web search)|(?:don.t|do not|no) (?:web )?search"
    r"|from (?:your )?memory|only what you (?:already )?know",
    re.I,
)
asks_search = re.compile(
    r"(?:検索|ググ|調べ)(?:して|てほし|てみて|って)|search (?:for|the web)|look (?:it )?up",
    re.I,
)

def human_text(entry):
    if entry.get("type") != "user" or entry.get("isMeta") or entry.get("isCompactSummary") or entry.get("isSidechain"):
        return None
    origin = entry.get("origin")
    if origin is not None and (not isinstance(origin, dict) or origin.get("kind") != "human"):
        return None
    content = entry.get("message", {}).get("content")
    if isinstance(content, list):
        content = "\n".join(c.get("text", "") for c in content if isinstance(c, dict) and c.get("type") == "text")
    if not isinstance(content, str) or not content.strip() or content.startswith("[Request interrupted"):
        return None
    content = re.sub(r"<system-reminder>.*?</system-reminder>", " ", content, flags=re.S)
    content = re.sub(r"```.*?```", " ", content, flags=re.S)
    return re.sub(r"^\s*>.*$", "", content, flags=re.M)

# A transcript that is missing or does not parse lifts nothing: the check
# runs exactly as it would without this exemption.
def user_forbade_search(path):
    forbidden = False
    found_human = False
    problem = "no user-authored message found"
    try:
        if not isinstance(path, str):
            raise TypeError("transcript_path is not a string")
        with open(path, encoding="utf-8") as transcript:
            for line in transcript:
                if not line.strip():
                    continue
                text = human_text(json.loads(line))
                if text is None:
                    continue
                found_human = True
                if no_search.search(text):
                    forbidden = True
                elif asks_search.search(text):
                    forbidden = False
    except Exception as error:
        found_human = False
        forbidden = False
        problem = f"transcript unreadable ({type(error).__name__})"
    notice = None
    if not found_human:
        notice = f"[unverified-claim] no-search exemption skipped: {problem} in {path}"
    return forbidden, notice

# Stderr from a hook that exits 0 reaches only the debug log, so the notice
# also goes out as systemMessage, which the user sees. Without it a change in
# the transcript format would turn the exemption off without any sign.
notice = None
if hits:
    forbidden, notice = user_forbade_search(hook.get("transcript_path"))
    if forbidden:
        hits = []
if notice:
    print(notice, file=sys.stderr)

if hits:
    quoted = "\n".join(f"- {s}" for s in hits[:5])
    output = {
        "decision": "block",
        "reason": (
            "[unverified-claim] Please provide proof for these unverified points from your last reply.\n"
            f"{quoted}\n"
            "Rewrite the reply using only verified facts from the official documentation or the source, "
            "and do not guess. "
            "For each verified point, include the exact URL and quote the relevant passage directly from the page."
        ),
    }
    if notice:
        output["systemMessage"] = notice
    print(json.dumps(output, ensure_ascii=False))
'

exit 0
