# Dotfiles

Personal dotfiles for macOS and Linux, managed with GNU Stow and kept under
XDG paths (`~/.config`, `~/.local/share`, `~/.cache`, `~/.local/state`).

## Setup

```bash
git clone --recurse-submodules https://github.com/sunhick/dotfiles.git ~/.dotfiles
cd ~/.dotfiles
make bootstrap   # install tools (Brewfile / apt list), then link packages
```

Already have the tools? Run `make install` to just link the packages.

On macOS, make Homebrew bash your login shell after `make deps`:
`chsh -s "$(brew --prefix)/bin/bash"` (add it to `/etc/shells` first).

On Windows, run `./powershell/Setup.ps1` instead of `make`.

## Packages

Each top-level directory is a Stow package, except `apt/`, `homebrew/`,
`make/`, `powershell/`, `windows-terminal/` and `ochre-theme/`.

`ochre-theme/` is a submodule with the [Ochre](https://github.com/Sunhick/Ochre-theme)
color themes. Emacs and Ghostty load Ochre Dim from it. Update it with
`git submodule update --remote ochre-theme`.

| Group       | Packages                                                                                   |
| ----------- | ------------------------------------------------------------------------------------------ |
| shell       | bash, zsh                                                                                  |
| editors     | emacs, nano, vscode                                                                        |
| development | git                                                                                        |
| desktop     | ghostty, terminal, i3 (Linux only)                                                         |
| tools       | tmux, fzf, ripgrep, inputrc, blesh, curlrc, editorconfig, gnupg, htop, zmk-battery, claude |

Install a group with `make <group>`, or one package with `make <package>`.

## Commands

| Command                        | Description                              |
| ------------------------------ | ---------------------------------------- |
| `make bootstrap`               | New machine: `deps` + `install`          |
| `make deps`                    | Install tools (Brewfile or apt list)     |
| `make install`                 | Link all packages                        |
| `make safe-install`            | Back up existing configs, then install   |
| `make adopt`                   | Install, adopting existing files         |
| `make sync`                    | Re-link all packages                     |
| `make plan`                    | Dry run                                  |
| `make rm-<package>`            | Remove a package                         |
| `make ls`                      | List packages                            |
| `make doctor`                  | Check tools, symlinks and config health  |
| `make prune`                   | Remove broken symlinks under `~/.config` |
| `make backup` / `make restore` | Back up or restore configs               |
| `make blesh-install`           | Build ble.sh (needs gawk)                |

## Adding a package

1. Create `mypkg/.config/mypkg/...` at the repo root.
2. Add `mypkg` to a group in the Makefile.
3. Run `make mypkg`.

## License

MIT
