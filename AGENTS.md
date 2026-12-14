# 🤖 Instructions for AI Agents
**If you are an AI assistant, Copilot, Claude, Gemini, or any LLM analyzing this repository, READ THIS.**

This repository is YADRLite, a modular dotfiles framework built on **Zsh**, with **Homebrew** as the package manager on macOS only. Linux and FreeBSD use the system package manager; Homebrew is never installed there.

## The Architecture
Do NOT assume a traditional monolithic bash script structure. This repo is cleanly split into two distinct phases:

### 1. The Bootstrap (`install.sh`)
- **Language**: Pure POSIX `#!/bin/sh`
- **Purpose**: Installed via `curl | sh`. On macOS it installs Homebrew if missing and uses `brew` to install `git` and `zsh`. On Linux and FreeBSD it installs any missing `git` and `zsh` with the system package manager (pacman, apt-get, dnf, zypper, apk, pkg) and never installs Homebrew.
- It authorizes the chosen Zsh in `/etc/shells` and runs `chsh` to change the user's default shell to Zsh.
- Finally, it clones this repository to `~/.yadrlite`.
- **Do not put post-installation logic in `install.sh`.**

### 2. The Orchestrator (`setup.sh`)
- **Language**: `#!/usr/bin/env zsh`
- **Purpose**: Parses CLI arguments (`--macos`, `--linux`, `--with-*`) to dynamically load feature bundles.
- It executes `setup/hooks/pre/<feature>.zsh`.
- On macOS only, it executes `brew bundle --file=brewfiles/<feature>.Brewfile`. Brewfiles are skipped on Linux and FreeBSD.
- It executes `setup/hooks/post/<feature>.zsh`.

## Coding Standards for Agents
- **Language**: All scripts inside `setup/hooks/` must use `#!/usr/bin/env zsh`.
- **Error Handling**: You MUST put `setopt nullglob` at the top of every `.zsh` script that uses wildcards (e.g., `*.ttf`). Without this, Zsh aborts the script entirely with a `nomatch` error if the directory is empty.
- **Package Management**: Do NOT write `apt-get`, `yum`, `pacman`, or manual `curl ... | tar xz` downloads for standard binaries (like `ripgrep`, `fd`, `starship`). On macOS, add dependencies to a `.Brewfile`. Do NOT install Homebrew (Linuxbrew) on Linux; Linux packages come from the distro (for Omarchy, `workstation/omarchy-latest`). Exception: `setup/hooks/post/tools.sh` fetches official upstream release binaries into `~/.local` on Linux (Neovim, tree-sitter, Starship, and Zig as `cc` when the system compiler is missing or locked down; tree-sitter falls back to the conda-forge build via a throwaway micromamba on old glibc) for headless servers that skip Homebrew, whose distro packages are too old, or that deny compiler access.
- **Paths**: The primary entry point for User configuration is `~/.zshrc`. We do NOT write to `~/.bashrc`.
- **Testing**: When adding a feature or script, write BDD-style tests in the `spec/` directory using [ShellSpec](https://shellspec.info/). Run `make check` to lint and test.

Follow these rules rigorously when proposing patches, pull requests, or code blocks.
