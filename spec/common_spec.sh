Describe 'setup/common.sh'
  Include setup/common.sh

  Describe 'get_shell_rc()'
    It 'returns ~/.zshrc when zsh is available and not in headless mode'
      unset YADR_SHELL_RC
      YADR_DIR="$(mktemp -d)"
      command() {
        if [ "$1" = "-v" ] && [ "$2" = "zsh" ]; then
          return 0
        fi
        builtin command "$@"
      }

      When call get_shell_rc
      The output should equal "$HOME/.zshrc"
    End

    It 'returns ~/.bashrc when a .headless marker file is present'
      unset YADR_SHELL_RC
      YADR_DIR="$(mktemp -d)"
      touch "$YADR_DIR/.headless"

      When call get_shell_rc
      The output should equal "$HOME/.bashrc"
    End

    It 'returns ~/.bashrc when zsh is not on PATH'
      unset YADR_SHELL_RC
      YADR_DIR="$(mktemp -d)"
      command() {
        if [ "$1" = "-v" ] && [ "$2" = "zsh" ]; then
          return 1
        fi
        builtin command "$@"
      }

      When call get_shell_rc
      The output should equal "$HOME/.bashrc"
    End

    It 'honors YADR_SHELL_RC override'
      YADR_SHELL_RC="/tmp/custom-rc"

      When call get_shell_rc
      The output should equal "/tmp/custom-rc"
    End
  End

  Describe 'restore_tmux_conf()'
    setup_replaced_conf() {
      HOME="$(mktemp -d)"
      YADR_DIR="$HOME/.yadrlite"
      mkdir -p "$YADR_DIR" "$HOME/.config/tmux"
      echo 'set -g prefix C-a' >"$HOME/source.conf"
      printf '%s\n' 'set -g prefix C-Space' '# >>> tmux-revive >>>' 'run-shell x' '# <<< tmux-revive <<<' >"$YADR_DIR/tmux.conf"
      ln -s "$YADR_DIR/tmux.conf" "$HOME/.tmux.conf"
      echo 'stock' >"$HOME/.config/tmux/tmux.conf"
    }
    BeforeEach 'setup_replaced_conf'
    tmux() { return 1; }

    It 'restores the config, keeps the tmux-revive block and the replaced files, and relinks'
      When call restore_tmux_conf "$HOME/source.conf"
      The status should be success
      The output should include 'Restored'
      The contents of file "$HOME/.tmux.conf" should include 'prefix C-a'
      The contents of file "$HOME/.tmux.conf" should include 'run-shell x'
      The contents of file "$HOME/.tmux.conf" should not include 'C-Space'
      The path "$HOME/.config/tmux/tmux.conf" should be symlink
    End

    It 'fails without touching anything when the source is missing'
      When call restore_tmux_conf "$HOME/nope.conf"
      The status should be failure
      The output should include "can't restore"
      The contents of file "$HOME/.tmux.conf" should include 'C-Space'
    End
  End

  Describe 'sed_i()'
    It 'uses BSD sed syntax on Darwin'
      uname() { echo "Darwin"; }
      sed() {
        # When sed_i calls `sed -i '' "$@"`,
        # $1 is -i, $2 is '', $3 is s/foo/bar/, $4 is file.txt
        echo "called sed $1 '' $3 $4"
      }

      When call sed_i "s/foo/bar/" "file.txt"
      The output should equal "called sed -i '' s/foo/bar/ file.txt"
    End

    It 'uses GNU sed syntax on Linux'
      uname() { echo "Linux"; }
      sed() {
        # When sed_i calls `sed -i "$@"`,
        # $1 is -i, $2 is s/foo/bar/, $3 is file.txt
        echo "called sed $1 $2 $3"
      }

      When call sed_i "s/foo/bar/" "file.txt"
      The output should equal "called sed -i s/foo/bar/ file.txt"
    End
  End
End
