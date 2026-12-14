#!/bin/sh

# yadrlite
# Initial Installation Bootstrap
# # # # # # # # # # # # # # #
#
# Default (workstation) flow: on macOS, installs Homebrew if missing and
# installs Git and Zsh via Homebrew. On Linux and FreeBSD, installs any
# missing Git and Zsh with the system package manager and never touches
# Homebrew. Then sets Zsh as your default shell and symlinks dotfiles
# into $HOME.
#
# Headless flow (`--headless` or YADR_HEADLESS=1): skips Homebrew, skips
# Zsh install, skips chsh, and writes shell config to ~/.bashrc instead
# of ~/.zshrc. Use this on bash-only servers where you don't want to drag
# Homebrew or zsh onto the box. Git is required to be present already.

dir="$HOME/.yadrlite"
dotfiles_old="backup"
files="vim vimrc tmux.conf bash_profile bashrc vimrc.after"
tmuxplugins="https://github.com/tmux-plugins/tmux-resurrect.git https://github.com/tmux-plugins/tmux-sensible"

HEADLESS="${YADR_HEADLESS:-0}"
for arg in "$@"; do
  case "$arg" in
    --headless) HEADLESS=1 ;;
    -h|--help)
      cat <<'EOF'
Usage: install.sh [--headless]

Options:
  --headless    Skip Homebrew + Zsh install; configure for bash-only servers.
                Requires git to be installed already. Writes shell config to
                ~/.bashrc. Equivalent to setting YADR_HEADLESS=1.
EOF
      exit 0
      ;;
  esac
done

sed_i() {
  if [ "$(uname)" = "Darwin" ]; then
    sed -i '' "$@"
  else
    sed -i "$@"
  fi
}

echo "# # Installing Dotfiles"
echo "# # # # # # # # # # # # # # # # # # # # # #"

if [ -d "$dir/.git" ]; then
  echo ""
  echo "YADRLite is already installed in $dir."
  if [ "$HEADLESS" = "1" ]; then
    echo "Use 'bash ~/.yadrlite/setup.sh' to manage your installation."
  else
    echo "Use ~/.yadrlite/setup.sh to manage your installation."
  fi
  exit 0
fi

if [ "$HEADLESS" = "1" ]; then
  echo "Headless mode: skipping Homebrew and Zsh install."
  if ! command -v git >/dev/null 2>&1; then
    echo ""
    echo "'git' is required for headless install but is not on PATH."
    echo "Install it with your distro's package manager, e.g.:"
    echo "  Debian/Ubuntu:  sudo apt-get install -y git"
    echo "  RHEL/Fedora:    sudo dnf install -y git"
    echo "  Alpine:         sudo apk add git"
    exit 1
  fi
elif [ "$(uname)" = "Darwin" ]; then
  # Ensure Homebrew is installed and available
  if ! command -v brew >/dev/null 2>&1; then
    if [ -f "/opt/homebrew/bin/brew" ]; then
      eval "$(/opt/homebrew/bin/brew shellenv)"
    elif [ -f "/usr/local/bin/brew" ]; then
      eval "$(/usr/local/bin/brew shellenv)"
    else
      echo "Homebrew not found. Installing Homebrew..."
      /bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"
      if [ -f "/opt/homebrew/bin/brew" ]; then
        eval "$(/opt/homebrew/bin/brew shellenv)"
      elif [ -f "/usr/local/bin/brew" ]; then
        eval "$(/usr/local/bin/brew shellenv)"
      fi
    fi
  fi

  echo "Ensuring Git and Zsh are installed via Homebrew..."
  brew install git zsh

  BREW_ZSH="$(brew --prefix)/bin/zsh"
  if ! grep -q "$BREW_ZSH" /etc/shells 2>/dev/null; then
    echo "Authorizing Homebrew Zsh in /etc/shells..."
    echo "$BREW_ZSH" | sudo tee -a /etc/shells >/dev/null
  fi

  if [ "$SHELL" != "$BREW_ZSH" ]; then
    echo "Changing default shell to Homebrew Zsh..."
    chsh -s "$BREW_ZSH"
  fi
else
  # Linux / FreeBSD: use the system package manager, never Homebrew.
  missing=""
  command -v git >/dev/null 2>&1 || missing="$missing git"
  command -v zsh >/dev/null 2>&1 || missing="$missing zsh"
  if [ -n "$missing" ]; then
    echo "Installing$missing with the system package manager..."
    # $missing is a word list on purpose.
    # shellcheck disable=SC2086
    if command -v pacman >/dev/null 2>&1; then
      sudo pacman -S --needed --noconfirm $missing
    elif command -v apt-get >/dev/null 2>&1; then
      sudo apt-get update && sudo apt-get install -y $missing
    elif command -v dnf >/dev/null 2>&1; then
      sudo dnf install -y $missing
    elif command -v zypper >/dev/null 2>&1; then
      sudo zypper install -y $missing
    elif command -v apk >/dev/null 2>&1; then
      sudo apk add $missing
    elif command -v pkg >/dev/null 2>&1; then
      sudo pkg install -y $missing
    else
      echo "No supported package manager found. Install$missing yourself and re-run."
      exit 1
    fi
  fi

  SYS_ZSH="$(command -v zsh)"
  if [ -z "$SYS_ZSH" ]; then
    echo "'zsh' is still not on PATH. Installation failed."
    exit 1
  fi
  if ! grep -qx "$SYS_ZSH" /etc/shells 2>/dev/null; then
    echo "Authorizing $SYS_ZSH in /etc/shells..."
    echo "$SYS_ZSH" | sudo tee -a /etc/shells >/dev/null
  fi
  if [ "$(basename "${SHELL:-}")" != "zsh" ]; then
    echo "Changing default shell to $SYS_ZSH..."
    chsh -s "$SYS_ZSH"
  fi
fi

if ! command -v git >/dev/null 2>&1; then
  echo ""
  echo "'Git' doesn't seem to be installed. Installation failed."
  exit 1
fi

# We are bootstrapping from curl, clone the repo
git clone https://github.com/odysseyalive/dotfiles.git "$dir"

# Persist the headless marker so setup.sh/setup.zsh and hooks know to
# write to ~/.bashrc instead of ~/.zshrc on future invocations.
if [ "$HEADLESS" = "1" ]; then
  touch "$dir/.headless"
fi

echo "# # Backing up current configurations"
echo "# # # # # # # # # # # # # # # # # # # # # #"
cd "$dir" || exit 1
cat ~/.bashrc >"$dir/bashrc" 2>/dev/null
cat ~/.bash_profile >"$dir/bash_profile" 2>/dev/null
mkdir -p "$dotfiles_old" 2>/dev/null
for cfile in $files; do
  mv ~/."$cfile" "$dir/$dotfiles_old/" 2>/dev/null
done

echo "# # Vim and Tmux Configurations"
echo "# # # # # # # # # # # # # # # # # # # # # #"
cat "$dir/vim/vimrc" >>"$dir/vimrc" 2>/dev/null
cat "$dir/vim/vimrc.after" >>"$dir/vimrc.after" 2>/dev/null
cat "$dir/tmux/tmux.conf" >"$dir/tmux.conf"

OS="$(uname)"
if [ "$OS" = "Linux" ] || [ "$OS" = "FreeBSD" ]; then
  echo "Gnu/Linux detected..."
elif [ "$OS" = "Darwin" ]; then
  echo "macOS detected..."
else
  rm -rf "$dir"
  echo "Your OS isn't supported. YADRLite supports Linux, FreeBSD, and macOS."
  exit 1
fi

echo "# # Loading plugins"
echo "# # # # # # # # # # # # # # # # # # # # # #"
mkdir "$dir/tmux/plugin" 2>/dev/null
mkdir -p ~/.tmux/plugins 2>/dev/null
cd "$dir/tmux/plugin" || exit 1
for tplug in $tmuxplugins; do
  echo "git clone $tplug"
  git clone "$tplug"
done

# covers injection into most existing configurations
if ! grep -q "$HOME/.bashrc" "$dir/bash_profile" && ! grep -q "$HOME/.bash_profile" "$dir/bashrc"; then
  cat "$dir/bash/bashrc" >>"$dir/bashrc" 2>/dev/null
  echo "source $HOME/.bashrc" >>"$dir/bash_profile" 2>/dev/null
elif ! grep -q "$HOME/.bashrc" "$dir/bash_profile"; then
  cat "$dir/bash/bashrc" >>"$dir/bash_profile" 2>/dev/null
else
  cat "$dir/bash/bashrc" >>"$dir/bashrc" 2>/dev/null
fi

# fixes sourcing of bashrc within tmux
sed_i "s@.*\..*/etc/bashrc@    source /etc/bashrc@g" "$dir/bashrc"
sed_i "s@.*\..*~\.bashrc@    source ~/.bashrc@g" "$dir/bash_profile"

echo "# # Building Symbolic Links"
echo "# # # # # # # # # # # # # # # # # # # # # #"
cd "$dir" || exit 1
mkdir -p "$dotfiles_old" 2>/dev/null
for cfile in $files; do
  ln -s "$dir/$cfile" ~/."$cfile"
done

# XDG tmux config (tmux 3.5+ checks ~/.config/tmux/ before ~/.tmux.conf)
mkdir -p ~/.config/tmux
ln -sf "$dir/tmux.conf" ~/.config/tmux/tmux.conf

# SSH resilience defaults for links that jitter (congested Wi-Fi, tethering).
# ~/.ssh/config itself is deliberately NOT tracked -- it holds private hosts,
# users, and key paths -- so we only append an Include pointing at the generic
# Host * block in the repo.
#
# The Include goes at the END of the file on purpose: ssh_config uses the first
# value it obtains for each parameter, so appending keeps every existing Host
# block authoritative and supplies these only as fallbacks.
echo "# # SSH connection resilience"
echo "# # # # # # # # # # # # # # # # # # # # # #"
mkdir -p ~/.ssh/sockets                 # ControlPath target; ssh will not create it
chmod 700 ~/.ssh/sockets 2>/dev/null
touch ~/.ssh/config 2>/dev/null
chmod 600 ~/.ssh/config 2>/dev/null
# Match on the repo-relative tail, not on "$dir": the guard must still hold when
# the repo lives somewhere other than ~/.yadrlite, or the Include is duplicated
# on every re-run.
if grep -q "ssh/resilience.conf" ~/.ssh/config 2>/dev/null; then
  echo "SSH resilience defaults already included; leaving ~/.ssh/config alone."
else
  # The bare "Host *" line before the Include is required, not cosmetic. An
  # Include inherits the block it sits in, so appending it after the last
  # "Host foo" block would apply it to that host alone. "Host *" resets the
  # match to everything; because it is still last in the file, per-host
  # settings above continue to win (ssh takes the first value it obtains).
  {
    echo ""
    echo "# Added by YADRLite -- generic fallbacks. Keep this last."
    echo "Host *"
    echo "Include $dir/ssh/resilience.conf"
  } >>~/.ssh/config
  echo "Included SSH resilience defaults at the end of ~/.ssh/config."
fi

# Ensure Homebrew environment variables land in the right shell rc.
# Workstation default: ~/.zshrc. Headless: ~/.bashrc.
if [ "$HEADLESS" = "1" ]; then
  SHELL_RC="$HOME/.bashrc"
else
  SHELL_RC="$HOME/.zshrc"
fi

if command -v brew >/dev/null 2>&1; then
  if [ -f "/opt/homebrew/bin/brew" ] && ! grep -q "eval \"\$(/opt/homebrew/bin/brew shellenv)\"" "$SHELL_RC" 2>/dev/null; then
    echo "eval \"\$(/opt/homebrew/bin/brew shellenv)\"" >>"$SHELL_RC"
  elif [ -f "/usr/local/bin/brew" ] && ! grep -q "eval \"\$(/usr/local/bin/brew shellenv)\"" "$SHELL_RC" 2>/dev/null; then
    echo "eval \"\$(/usr/local/bin/brew shellenv)\"" >>"$SHELL_RC"
  fi
fi

echo ""
echo "The dotfiles are installed!"
echo ""
if [ "$HEADLESS" = "1" ]; then
  echo "Next steps (headless mode):"
  echo "  1. Install development tools:  bash ~/.yadrlite/setup.sh tools"
  echo "  2. Reload your shell:          source ~/.bashrc"
  echo ""
  echo "Note: setup.sh runs the full feature pipeline under bash with no zsh dependency."
  echo "Some features (Homebrew bundles, AeroSpace, Ghostty, Sketchybar) are workstation-only and"
  echo "will be skipped automatically when their tools aren't present."
else
  echo "Next steps:"
  echo "  1. Install development tools:  zsh ~/.yadrlite/setup.zsh tools"
  echo "  2. Restart your terminal (now using Zsh!)"
  echo ""
  echo "Optional setups:"
  echo "  macOS workstation:     zsh ~/.yadrlite/setup.zsh macos"
  echo "  Omarchy (Arch) setup:  zsh ~/.yadrlite/setup.zsh omarchy"
  echo "  Swap CapsLock/Escape:  zsh ~/.yadrlite/setup.zsh keyboard"
fi
echo ""
