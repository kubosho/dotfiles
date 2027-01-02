# .files

My personal dotfiles, managed with [chezmoi](https://www.chezmoi.io/).

## Setup

1. Install [chezmoi](https://www.chezmoi.io/install/), [mise](https://mise.jdx.dev/getting-started.html), and [1Password CLI](https://developer.1password.com/docs/cli/get-started/), then sign in to 1Password. Templates read values from it. On macOS, also install [Homebrew](https://brew.sh/).
2. Clone this repository and set it as the chezmoi source directory:

```bash
git clone https://github.com/kubosho/dotfiles.git ~/src/github.com/kubosho/dotfiles
mkdir -p ~/.config/chezmoi
echo "sourceDir = \"$HOME/src/github.com/kubosho/dotfiles\"" > ~/.config/chezmoi/chezmoi.toml
```

3. Apply the dotfiles and install the global tools. On macOS, `chezmoi apply` uninstalls Homebrew packages that are not in `dot_config/Brewfile`.

```bash
chezmoi apply
mise bootstrap
apm install -g
```

4. Restart your shell or run `source ~/.zshrc`

## Reading secrets with a 1Password service account

Use `op-read-service-account op://vault/item/field` in zsh to read one
secret. The function writes the value to standard output, so capture it
rather than printing it. For example, in a local direnv `.envrc`:

```bash
if [[ -z ${API_TOKEN:-} ]]; then
  API_TOKEN=$(zsh -c 'op-read-service-account "op://vault/item/field"') || return 1
  [[ -n "$API_TOKEN" ]] || return 1
  export API_TOKEN
fi
```

The service account credential is cached for eight hours and passed only
to `op read`. The function does not cache the requested value.

## OS support

- macOS
- Windows (WSL)

OS-specific files are managed via `.chezmoiignore` (e.g., Ghostty is excluded on Windows).
