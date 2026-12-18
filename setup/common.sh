#!/usr/bin/env bash
# Common utilities for YADRLite setup scripts.
#
# Sourced by both setup.zsh (zsh) and setup.sh (bash). Definitions below
# use the (a b c) array syntax that is supported by bash 3.2+ AND zsh, so
# the same file works in both shells. It will NOT work under dash/POSIX
# sh — that's why setup.sh is now a bash script, not a sh script.

export YADR_DIR="${YADR_DIR:-$HOME/.yadrlite}"
export DOTFILES_OLD="backup"

YADR_FILES=('vim' 'vimrc' 'tmux.conf' 'bash_profile' 'bashrc' 'vimrc.after')
YADR_CONFIG=('kitty' 'nvim' 'ranger')
YADR_TMUX_PLUGINS=('https://github.com/tmux-plugins/tmux-resurrect.git' 'https://github.com/tmux-plugins/tmux-sensible')

# Space-separated mirrors for callers that prefer string iteration. Keeps
# pre-existing POSIX call sites in setup.sh working without arrays.
export YADR_FILES_STR='vim vimrc tmux.conf bash_profile bashrc vimrc.after'
export YADR_CONFIG_STR='kitty nvim ranger'
export YADR_TMUX_PLUGINS_STR='https://github.com/tmux-plugins/tmux-resurrect.git https://github.com/tmux-plugins/tmux-sensible'

sed_i() {
  if [ "$(uname)" = "Darwin" ]; then
    sed -i '' "$@"
  else
    sed -i "$@"
  fi
}

# Returns the path of the user's primary shell rc file.
#
# Priority:
#   1. $YADR_SHELL_RC env override (set by install.sh or by the user).
#   2. ~/.bashrc when the install was flagged headless ($YADR_DIR/.headless)
#      or when zsh isn't on PATH.
#   3. ~/.zshrc otherwise (workstation default).
get_shell_rc() {
  if [ -n "${YADR_SHELL_RC:-}" ]; then
    echo "$YADR_SHELL_RC"
    return
  fi
  if [ -f "${YADR_DIR:-$HOME/.yadrlite}/.headless" ] || ! command -v zsh >/dev/null 2>&1; then
    echo "$HOME/.bashrc"
  else
    echo "$HOME/.zshrc"
  fi
}

# Returns 0 when this install was flagged headless (server / no-root box).
# Hooks use it to skip anything that needs sudo or a workstation-only tool.
is_headless() {
  [ -f "${YADR_DIR:-$HOME/.yadrlite}/.headless" ]
}

# Installs or updates tmux-revive (https://github.com/odysseyalive/tmux-revive):
# saves tmux sessions on detach, every minute and before shutdown, and restores
# them (Claude Code conversations included) on the next start. Its installer is
# root-free and idempotent: it unpacks into ~/.local/share/tmux-revive, links
# ~/.local/bin/tmux-revive, and adds a marked block to the tmux.conf and shell
# rc files in use. Rerunning it updates in place and re-adds the tmux.conf
# block, which the update path needs after regenerating $YADR_DIR/tmux.conf.
# Skipped without tmux so the installer never reaches for sudo to install it.
TMUX_REVIVE_INSTALLER="https://raw.githubusercontent.com/odysseyalive/tmux-revive/main/install.sh"
TMUX_REVIVE_APP="${XDG_DATA_HOME:-$HOME/.local/share}/tmux-revive/app"
install_tmux_revive() {
  if ! command -v tmux >/dev/null 2>&1; then
    echo "  -> Skipping tmux-revive install (tmux not found)"
    return 0
  fi
  if ! command -v curl >/dev/null 2>&1; then
    echo "  -> Skipping tmux-revive install (curl not found)"
    return 0
  fi
  echo "==> Installing tmux-revive"
  _revive_sh="$(mktemp "${TMPDIR:-/tmp}/yadrlite-tmux-revive.XXXXXX")" || return 0
  if curl -fsSL --max-time 120 "$TMUX_REVIVE_INSTALLER" -o "$_revive_sh" && sh "$_revive_sh"; then
    echo "  -> tmux-revive installed"
  else
    echo "  !! tmux-revive install failed"
  fi
  rm -f "$_revive_sh"
}

# Puts YADRLite's tmux config back after something replaced it. Omarchy's menu
# (Update > Config > Tmux, omarchy-refresh-tmux) copies its stock config over
# ~/.config/tmux/tmux.conf, which lands in $YADR_DIR/tmux.conf through the
# symlink. $1 is the repo's tmux/tmux.conf. Whatever is replaced is kept in
# $YADR_DIR/backup/, and tmux-revive's block is carried over. With none to carry,
# tmux-revive puts its own back.
restore_tmux_conf() {
  _src="$1"
  _conf="$YADR_DIR/tmux.conf"
  _bak="$YADR_DIR/$DOTFILES_OLD/tmux.conf.$(date +%Y%m%d-%H%M%S)"
  if [ ! -s "$_src" ] || [ ! -d "$YADR_DIR" ]; then
    echo "Error: can't restore tmux.conf ($_src or $YADR_DIR not found)"
    return 1
  fi
  _new="$(mktemp "${TMPDIR:-/tmp}/yadrlite-tmux.XXXXXX")" || return 1
  _old="$(mktemp "${TMPDIR:-/tmp}/yadrlite-tmux.XXXXXX")" || return 1
  [ ! -f "$_conf" ] || cat "$_conf" >"$_old"
  cat "$_src" >"$_new"
  _block="$(sed -n '/^# >>> tmux-revive >>>$/,/^# <<< tmux-revive <<<$/p' "$_old")"
  [ -z "$_block" ] || printf '\n%s\n' "$_block" >>"$_new"

  echo "==> Restoring tmux.conf..."
  mkdir -p "$YADR_DIR/$DOTFILES_OLD" "$HOME/.config/tmux"
  if cmp -s "$_new" "$_old"; then
    echo "  -> $_conf is already YADRLite's"
  else
    if [ -s "$_old" ] && ! cp "$_old" "$_bak"; then
      echo "Error: couldn't back up $_conf, so it was left alone"
      rm -f "$_new" "$_old"
      return 1
    fi
    if ! cat "$_new" >"$_conf"; then
      echo "Error: couldn't write $_conf (the previous one is $_bak)"
      rm -f "$_new" "$_old"
      return 1
    fi
    echo "  -> Restored $_conf"
    [ ! -s "$_old" ] || echo "  -> Kept the replaced one as $_bak"
  fi

  for _link in "$HOME/.tmux.conf" "$HOME/.config/tmux/tmux.conf"; do
    [ "$(readlink "$_link")" != "$_conf" ] || continue
    if [ -e "$_link" ] || [ -L "$_link" ]; then
      _name="$(printf '%s' "${_link#"$HOME"/}" | tr '/' '_')"
      mv "$_link" "$_bak.$_name" || continue
      echo "  -> Kept $_link as $_bak.$_name"
    fi
    ln -s "$_conf" "$_link" && echo "  -> Linked $_link"
  done

  if command -v tmux >/dev/null 2>&1 && tmux list-sessions >/dev/null 2>&1; then
    reload_tmux_conf "$_conf" "$_old"
  fi
  rm -f "$_new" "$_old"
}

# Loads config $1 into the running tmux, sessions untouched. Sourcing alone
# would leave behind whatever the previous config ($2) set and $1 doesn't, so
# its options and every key binding go back to tmux's defaults first.
reload_tmux_conf() {
  _keys="$(mktemp "${TMPDIR:-/tmp}/yadrlite-keys.XXXXXX")" || return 1
  awk '$1 ~ /^(set|setw|set-option|set-window-option)$/ {
    for (i = 2; i <= NF; i++) if ($i !~ /^-/) { print $i; break }
  }' "$2" | sort -u | while read -r _opt; do
    case "$_opt" in
      # tmux-revive keeps its state in @revive-*; unset, default-shell is /bin/sh.
      @revive-* | default-shell) ;;
      *) tmux set-option -gu "$_opt" </dev/null 2>/dev/null ;;
    esac
  done
  tmux -L yadrlite-keys -f /dev/null start-server \; list-keys >"$_keys" 2>/dev/null
  if [ -s "$_keys" ]; then
    for _table in root prefix copy-mode copy-mode-vi; do
      tmux unbind-key -a -T "$_table" 2>/dev/null
    done
    tmux source-file "$_keys"
  fi
  rm -f "$_keys"
  if ! tmux source-file "$1"; then
    echo "  !! tmux reported errors loading $1"
    return 1
  fi
  # The key reset dropped tmux-revive's click binding; its block brings it back.
  if [ -f "$TMUX_REVIVE_APP/revive.tmux" ] && ! grep -q '^# >>> tmux-revive >>>$' "$1"; then
    tmux run-shell "'$TMUX_REVIVE_APP/revive.tmux'"
  fi
  echo "  -> Reloaded the running tmux (sessions kept)"
}
