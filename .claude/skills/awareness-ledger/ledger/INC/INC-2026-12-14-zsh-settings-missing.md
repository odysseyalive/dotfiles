# INC-2026-12-14-zsh-settings-missing

**Status:** resolved
**Tags:** zsh, bash, shell-rc, ~/.zshrc, ~/.bashrc, bash/bashrc, zsh/zshrc, setup/hooks/post/core.sh, install.sh, setup-tools, omarchy, install-scripts, .gitignore
**Related:** []

## What Happened

After installing YADRLite and running `setup.zsh tools` on a fresh Omarchy
machine, the user's shell settings were "lost": no aliases (Omarchy's `ls`/eza,
zoxide `cd`, `vi`→nvim), `EDITOR` not nvim, no `dock-audio-reset`/`speaker-ab`,
no tmux-revive hook, and command history gone whenever a terminal closed.

## Timeline

| Time/Commit | Event |
|-------------|-------|
| 2697c70 | `install.sh` on Linux uses the system zsh and `chsh`es to it (previously Linuxbrew zsh) |
| 2026-12-14 12:46 | `install.sh` symlinks `~/.bashrc` → `~/.yadrlite/bashrc` (Omarchy rc + `bash/bashrc`) |
| 2026-12-14 13:10 | Setup hooks append Go/PATH/starship lines to an otherwise empty `~/.zshrc` (502 bytes) |
| c5f34f4 | Fixed: `zsh/zshrc` added and sourced from the top of `~/.zshrc` by `core.sh` |

## Root Cause

Nothing deleted anything: the settings had never been set up for zsh.
`install.sh` makes zsh the login shell, but every shell setting
(Omarchy's `$OMARCHY_PATH/default/bash/rc`, plus `bash/bashrc` that install.sh
concatenates into `~/.yadrlite/bashrc`) loads only from `~/.bashrc`, which zsh
never reads. `~/.zshrc` only received the lines setup hooks append, and with no
`HISTFILE`/`SAVEHIST`, zsh saved no history (`~/.zsh_history` never existed).

## Contributing Factors (Swiss Cheese Layers)

1. **Login shell and settings file diverged** — zsh by `chsh`, settings in bashrc.
2. **Omarchy ships bash-only config** — `rc`, `shell`, `init`, `inputrc` use `bind`, `printf -v`, `shopt`, bash init caches; only `env-bootstrap`, `envs`, `aliases`, `fns/*` are zsh-safe.
3. **zsh defaults keep no history** — unset `HISTFILE` means silent loss rather than an error.
4. **`.gitignore` pattern `zshrc`** (meant for a generated root file) also matched a new `zsh/zshrc`, hiding it from `git status`.

## Resolution

Commit c5f34f4:
- New `zsh/zshrc`: sources Omarchy's `env-bootstrap`, `envs`, `aliases`, `fns/*`;
  sets history (`~/.zsh_history`, 32768, `share_history`), `compinit` with
  case-insensitive menu completion, emacs keys with prefix history search;
  inits mise/zoxide/fzf for zsh; then sources `bash/bashrc`.
- `setup/hooks/post/core.sh` puts `[ -r "$YADR_DIR/zsh/zshrc" ] && source …` at
  the TOP of `~/.zshrc` on every setup run (idempotent; written via `cat` so a
  symlinked `~/.zshrc` stays a symlink), so later appends still override it.
- `bash/bashrc` marked as shared and kept bash- and zsh-compatible.
- `.gitignore`: `!/zsh/zshrc` exception.
On the Z13 an interactive zsh in a real pty started with no errors,
`EDITOR=nvim`, `vi=/usr/bin/nvim`, `HISTFILE=~/.zsh_history`.

## Lessons Learned

> **"zsh is the login shell, but all the shell settings lived in bashrc"**

*— Captured 2026-12-14, source: conversation*

## Prevention

Settings meant for both shells go in `bash/bashrc` and must stay zsh-compatible
(it is sourced by `zsh/zshrc`). zsh-only settings go in `zsh/zshrc`, not
appended to `~/.zshrc`. Before sourcing another Omarchy bash file from zsh, test
it in a real pty (`script -qec "zsh -i -c exit"`): without a tty, a harmless
"can't change option: zle" appears.
