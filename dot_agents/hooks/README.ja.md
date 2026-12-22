# Hooks

[English](README.md)

chezmoi で `~/.agents/hooks/` に配置するエージェント用の hook。Claude Code は `~/.claude/hooks/` のシンボリックリンクを通して [`.chezmoitemplates/claude-hooks.json.tmpl`](../../.chezmoitemplates/claude-hooks.json.tmpl) から呼び出し、Codex は [`dot_codex/hooks.json.tmpl`](../../dot_codex/hooks.json.tmpl) から直接呼び出す。

## バージョン管理

| Hook | イベント | エージェント | 説明 |
| --- | --- | --- | --- |
| [git-prefer-jj.sh](executable_git-prefer-jj.sh) | PreToolUse (Bash) | Claude Code, Codex | jj のリポジトリで `git checkout -b`、`git switch -c`、`git branch <name>`、`git commit` を止め、代わりに使う jj のコマンドを示す。 |
| [jj-pre-tool-use.sh](executable_jj-pre-tool-use.sh) | PreToolUse (Bash) | Claude Code, Codex | `jj git push` の前に lefthook か husky の pre-commit と pre-push を実行し、失敗したら push を止める。push 先に bookmark があるか確かめられるよう `jj log` を渡す。`jj describe` の前には、変更が1つの文脈か確かめられるよう `jj diff --stat` を渡す。 |
| [jj-pre-edit.sh](executable_jj-pre-edit.sh) | PreToolUse (Edit, Write) | Claude Code, Codex | jj のリポジトリのファイルを編集する前に、作業コピーに付いている説明を伝え、別の動機の変更なら `jj new` で分けるよう促す。 |
| [jj-session-start.sh](executable_jj-session-start.sh) | SessionStart | Claude Code, Codex | 作業コピーに説明の無い変更が残っていれば、describe、abandon、`jj new` のどれにするかをユーザーに確かめるよう伝える。 |
| [vcs-overview-session-start.sh](executable_vcs-overview-session-start.sh) | SessionStart | Claude Code, Codex | ワークスペースのルート（`mani.yaml` か `*.code-workspace` があるディレクトリ。無ければ作業ディレクトリ）の直下にあるリポジトリを、jj と git に分けて伝える。 |
| [jj-stop-check.sh](executable_jj-stop-check.sh) | Stop | Claude Code, Codex | 作業コピーに説明の無い変更があれば終了を止め、`jj describe` を促す。止めるのは1回だけで、説明を付けない理由を伝えれば終了できる。 |
| [git-stop-check.sh](executable_git-stop-check.sh) | Stop | Claude Code, Codex | jj を使っていない git のリポジトリにコミットしていない変更があれば終了を止める。止めるのは1回だけで、コミットしない理由を伝えれば終了できる。 |
| [pr-body-review-reminder.sh](executable_pr-body-review-reminder.sh) | PostToolUse (Bash) | Claude Code | open な PR があるブランチで `git rebase` か `git push` をしたあと、PR の本文が今のコードとベースブランチに合っているか確かめるよう促す。 |

## 返答の確認

| Hook | イベント | エージェント | 説明 |
| --- | --- | --- | --- |
| [japanese-reply-check.sh](executable_japanese-reply-check.sh) | Stop | Claude Code | 最後の返答が主に英語で書かれていれば終了を止め、日本語で書き直させる。コードブロック、インラインコード、URL を除いた英字が30文字以上あり、日本語の文字数の2倍より多いときに英語と判定する。止めるのは1回だけ。長い作業のあとに返答が英語へ戻る問題（[anthropics/claude-code#96326](https://github.com/anthropics/claude-code/issues/96326)）への対策。 |
| [unverified-claim-check.mts](executable_unverified-claim-check.mts) | Stop | Claude Code | 最後の返答に「確認していない」「推測」など未確認であることを示す記述があれば終了を止め、公式ドキュメントやソースの URL と引用で裏付けさせる。ユーザーが検索せずに答えるよう頼んでいる間は止めない。 |

## コマンドの実行

| Hook | イベント | エージェント | 説明 |
| --- | --- | --- | --- |
| [output-truncation-guard.mts](executable_output-truncation-guard.mts) | PreToolUse (Bash) | Claude Code, Codex | `head`、`tail`、`sed -n 1,10p`、`grep -m` などで出力を途中で切るコマンドを止め、出力全体をファイルに保存してから検索するよう促す。`SKILL.md` などの指示ファイルを途中までしか読まないコマンドも止める。判定は [output-truncation.mts](output-truncation.mts) で行う。 |
