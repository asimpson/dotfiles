# dotfiles

Personal configuration for Linux (NixOS + i3 + Ghostty), macOS (Hammerspoon + xbar + Ghostty), Zsh, Emacs, Git, and NixOS VMs.

## Layout

- `zsh/`, `bash/`: Zsh config, shared shell aliases/functions, and plugins
- `emacs/`: Emacs config (`emacs/.emacs`), Hunspell personal dict, Lua LSP config
- `git/`: `gitconfig.local`, `gitmessage.txt`, `master_git_ignore`, `git-templates/`, and `git_words.sh`
- `.config/`: Ghostty, i3, and Rofi configs
- `hammerspoon/`, `xbar/`: macOS window management and menu bar scripts
- `linux/`: Desktop/Nix helper scripts (wired into NixOS via `nixos/scripts.nix` and `nixos/local-packages/`)
- `nixos/`: NixOS configuration (`fin2/`), display profiles, local packages, and VM definitions (`vms/general/`, `vms/llm-sandbox/`)
- `pi-extensions/`: Pi agent extensions

## Zsh

Symlink `~/.dotfiles/zsh/.zshrc` to `$HOME`:

```sh
ln -s ~/.dotfiles/zsh/.zshrc ~/.zshrc
```

## Emacs

Symlink `~/.dotfiles/emacs/.emacs` to `~/.emacs.d/`:

```sh
ln -s ~/.dotfiles/emacs/.emacs ~/.emacs.d/.emacs
```

### Non-NixOS install

```sh
nix profile install --impure --expr '
let pkgs = import <nixpkgs> {};
in ((pkgs.emacsPackagesFor pkgs.emacs).treesit-grammars.with-all-grammars)
'
```

Then symlink the tree-sitter libs into `~/.emacs.d/tree-sitter/`.

## Git

Symlink `gitmessage.txt` and `master_git_ignore` to `$HOME` (matching `git/gitconfig.local`):

```sh
ln -s ~/.dotfiles/git/gitmessage.txt ~/gitmessage.txt
ln -s ~/.dotfiles/git/master_git_ignore ~/master_git_ignore
```

Include `gitconfig.local` from `~/.gitconfig`:

```ini
[include]
    path = ~/.dotfiles/git/gitconfig.local
```

Optionally override the SSH signing key in `~/.gitconfig`:

```ini
[user]
    signingkey = ssh-rsa SOMEKEY
```

## Nix profile packages

`nix profile list --json | jq '.elements | keys | .[]'`

```sh
"age"
"bat"
"direnv"
"fzf"
"gh"
"git"
"nix-direnv"
"nix-zsh-completions"
"nodejs"
"ripgrep"
"watch"
```
