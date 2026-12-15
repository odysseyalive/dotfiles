#!/usr/bin/env bash
# Core post-install hook. Sourced by setup.sh (bash) or setup.zsh (zsh).

SHELL_RC=$(get_shell_rc)

# zsh gets YADRLite's settings (history, completion, Omarchy and bash/bashrc
# aliases) from $YADR_DIR/zsh/zshrc. The source line goes FIRST in ~/.zshrc so
# everything appended below it -- by hooks or by hand -- still overrides it.
# Written through cat (not mv) so a symlinked ~/.zshrc stays a symlink.
if [ "$SHELL_RC" = "$HOME/.zshrc" ] && ! grep -qF "$YADR_DIR/zsh/zshrc" "$SHELL_RC" 2>/dev/null; then
  _zshrc_tmp="$(mktemp)"
  {
    echo "# YADRLite zsh settings (keep first; your own settings go below)"
    echo "[ -r \"$YADR_DIR/zsh/zshrc\" ] && source \"$YADR_DIR/zsh/zshrc\""
    [ -s "$SHELL_RC" ] && echo '' && cat "$SHELL_RC"
  } >"$_zshrc_tmp"
  cat "$_zshrc_tmp" >"$SHELL_RC"
  rm -f "$_zshrc_tmp"
fi

if ! grep -q 'export PATH="$HOME/.local/bin' "$SHELL_RC" 2>/dev/null; then
  echo '' >>"$SHELL_RC"
  echo '# Local binaries' >>"$SHELL_RC"
  echo 'export PATH="$HOME/.local/bin:$PATH"' >>"$SHELL_RC"
fi

echo "# # Installing Nerd Font"
mkdir -p ~/.local/share/fonts
_font_dir="$YADR_DIR/workstation/fonts"
if [ -d "$_font_dir" ]; then
  _found_fonts=0
  for _f in "$_font_dir"/*.ttf; do
    [ -e "$_f" ] || continue
    cp "$_f" ~/.local/share/fonts/
    _found_fonts=1
  done
  if [ "$_found_fonts" -eq 1 ] && command -v fc-cache >/dev/null 2>&1; then
    fc-cache -fv ~/.local/share/fonts
  fi
fi

echo "# # Installing config files (kitty, nvim, ranger)"
mkdir -p ~/.config
mkdir -p "$YADR_DIR/backup/config" 2>/dev/null

for cfile in "${YADR_CONFIG[@]}"; do
  # A second run finds the first run's backup already there; mv would then
  # nest or fail, leave ~/.config/$cfile in place, and cp -r would copy the
  # repo config one level down (~/.config/kitty/kitty/), where nothing reads it.
  _backup="$YADR_DIR/backup/config/$cfile"
  [ -e "$_backup" ] && _backup="$_backup.$(date +%Y%m%d%H%M%S)"
  if [ -e ~/.config/"$cfile" ] && ! mv ~/.config/"$cfile" "$_backup"; then
    echo "# # Could not back up ~/.config/$cfile; leaving it unchanged" >&2
    continue
  fi
  cp -r "$YADR_DIR/workstation/$cfile" ~/.config/"$cfile"
done
find ~/.config -type d -exec chmod 0755 {} \;
find ~/.config -type f -exec chmod 0644 {} \;
find ~/.config -name "*.sh" -execdir chmod u+x {} +

cp "$YADR_DIR/workstation/starship/starship.toml" ~/.config/starship.toml
sed "s/^palette = 'seashells'$/palette = 'seashells256'/" \
  "$YADR_DIR/workstation/starship/starship.toml" >~/.config/starship-256color.toml

# Starship init: pick the right initializer for the shell rc we're targeting.
_starship_shell="zsh"
case "$SHELL_RC" in
  */.bashrc|*/.bash_profile) _starship_shell="bash" ;;
esac
if ! grep -q "starship init ${_starship_shell}" "$SHELL_RC" 2>/dev/null; then
  echo '' >>"$SHELL_RC"
  echo '# Starship prompt' >>"$SHELL_RC"
  echo "eval \"\$(starship init ${_starship_shell})\"" >>"$SHELL_RC"
fi
if ! grep -q "starship-256color.toml" "$SHELL_RC" 2>/dev/null; then
  cat >>"$SHELL_RC" <<'EOF'
# tmux < 2.2 has no truecolor; use the 256-color starship palette there
if [ -n "$TMUX" ] && [ "$(printf '%s\n%s\n' 2.2 "$(tmux -V | cut -d' ' -f2)" | sort -V | head -n1)" != 2.2 ]; then
  export STARSHIP_CONFIG="$HOME/.config/starship-256color.toml"
fi
EOF
fi
