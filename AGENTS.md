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
```

## Structure

- `dot_config/` → `~/.config/` (jj/, starship.toml)
- `dot_claude/` → `~/.claude/`
- `dot_agents/` → `~/.agents/`
- `dot_apm/` → `~/.apm/` (global APM manifest; skills themselves live in [kubosho/skills](https://github.com/kubosho/skills), installed via `apm install -g`)
- `dot_config/mise/config.toml` → `~/.config/mise/config.toml` (global development tool versions)
- Shell: `dot_zshenv`, `dot_zprofile`, `dot_zshrc.tmpl`, `dot_commonenv`
  - PATH order is defined only in `__setup_path` in `dot_commonenv`. Add or reorder PATH entries there, not in other shell files.
- Git: `dot_gitconfig.tmpl`

## Environment

- macOS and WSL supported
- [mise](https://mise.jdx.dev/) for global tool management
- [Starship](https://starship.rs/) prompt with Jujutsu VCS integration
- [sheldon](https://sheldon.cli.rs/) for zsh plugin management
- [lefthook](https://github.com/evilmartians/lefthook) for git hooks
