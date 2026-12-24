# AGENTS.md

This file provides guidance to AI coding agents when working with code in this repository.

## Repository Overview

Dotfiles repository managed by [chezmoi](https://www.chezmoi.io/). Files use `dot_` prefix (e.g., `dot_gitconfig` → `~/.gitconfig`).

## Commands

```bash
chezmoi apply          # Apply dotfiles to home directory
chezmoi diff           # Preview changes before applying
chezmoi add ~/.file    # Add a file to be managed
chezmoi edit ~/.file   # Edit a managed file
pnpm test              # Run tests, except those in dot_claude/mods/*/tests/
pnpm lint:secret       # Check for secrets
npx oxfmt --check <changed js, mjs, ts, or json files>  # Check formatting. Fails on chezmoi templates if run on the whole repository
```

## Rules

- Keep everything working on both macOS and WSL.
- PATH order is defined only in `__setup_path` in `dot_commonenv`. Add or reorder PATH entries there, not in other shell files.
- When you add a skill to `dot_agents/skills/`, also add a symlink to it in `dot_claude/skills/`.
