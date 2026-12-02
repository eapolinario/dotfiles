#!/usr/bin/env bash

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

DRY_RUN=0
DOCTOR=0
REQUIRE_SECRETS=0
SELECTION=""
while [[ $# -gt 0 ]]; do
  case "$1" in
    --dry-run | -n)
      DRY_RUN=1
      shift
      ;;
    --doctor)
      DOCTOR=1
      shift
      ;;
    --require-secrets)
      REQUIRE_SECRETS=1
      shift
      ;;
    --only)
      [[ $# -ge 2 && -n "$2" && "$2" != --* ]] || {
        printf 'Missing value for --only\n' >&2
        exit 2
      }
      [[ -z "$SELECTION" ]] || {
        printf 'Specify component selection only once.\n' >&2
        exit 2
      }
      SELECTION="$2"
      shift 2
      ;;
    -h | --help)
      cat <<'USAGE'
Usage: install.sh [--dry-run] [--doctor] [--require-secrets] [--only COMPONENTS]

  --dry-run, -n       Print actions instead of executing them. This path makes
                      no directories or invokes no Stow/Brew/network/service
                      commands; it prints the exact planned commands only.
  --doctor            Report read-only macOS prerequisites and authinfo status.
  --require-secrets   Fail when authinfo is missing or locked.
  --only COMPONENTS   Optional comma-separated component selection.
  -h, --help          Show this help.
USAGE
      exit 0
      ;;
    *)
      printf 'Unknown argument: %s\n' "$1" >&2
      exit 2
      ;;
  esac
done

if [[ -n "$SELECTION" ]]; then
  selected_seen=()
  IFS=, read -r -a selected_list <<<"$SELECTION"
  for component in "${selected_list[@]}"; do
    case "$component" in
      zsh | authinfo | pi | claude | copilot | doom | nvim | aerospace | ghostty | pip | sketchybar | tmux | brew) ;;
      *)
        printf 'Unknown component: %s\n' "$component" >&2
        exit 2
        ;;
    esac
    for previous in "${selected_seen[@]}"; do
      [[ "$previous" != "$component" ]] || {
        printf 'Duplicate component: %s\n' "$component" >&2
        exit 2
      }
    done
    selected_seen+=("$component")
  done
fi

# Run a command, or print what would have run in dry-run mode.
run() {
  if [[ $DRY_RUN -eq 1 ]]; then
    printf '[dry-run] %s\n' "$*"
  else
    "$@"
  fi
}

selected() {
  local needle="$1"
  local component
  [[ -n "$SELECTION" ]] || return 0
  IFS=, read -r -a selected_components <<<"$SELECTION"
  for component in "${selected_components[@]}"; do
    [[ "$component" != "$needle" ]] || return 0
  done
  return 1
}

authinfo_available() {
  local source="$SCRIPT_DIR/../common/authinfo/.authinfo"
  [[ -f "$source" && -r "$source" ]] || {
    if [[ $REQUIRE_SECRETS -eq 1 ]]; then
      printf 'ERROR: required authinfo is missing or unreadable.\n' >&2
      return 2
    fi
    printf 'Skipping authinfo: source is missing or unreadable.\n'
    return 1
  }
  if cmp -n 10 -s -- "$source" <(printf '\0GITCRYPT\0'); then
    if [[ $REQUIRE_SECRETS -eq 1 ]]; then
      printf 'ERROR: required authinfo is locked; run git-crypt unlock first.\n' >&2
      return 2
    fi
    printf 'Skipping authinfo: repository remains locked.\n'
    return 1
  fi
  return 0
}

doctor_cmd() {
  local tool="$1" purpose="$2"
  if command -v "$tool" >/dev/null 2>&1; then
    printf '[OK] %s: %s\n' "$tool" "$purpose"
  else
    printf '[MISSING] %s: %s\n' "$tool" "$purpose"
    doctor_status=1
  fi
}

backup_macos_authinfo() {
  local target="$HOME/.authinfo" backup_dir backup
  [[ -e "$target" || -L "$target" ]] || return 0
  if [[ -L "$target" ]]; then
    return 0
  fi
  if [[ -f "$target" ]]; then
    if [[ $DRY_RUN -eq 1 ]]; then
      printf '[dry-run] would back up existing regular %s\n' "$target"
      return 0
    fi
    backup_dir="$(mktemp -d "$HOME/.authinfo.backup.XXXXXXXX")"
    chmod 700 -- "$backup_dir"
    backup="$backup_dir/.authinfo"
    mv -- "$target" "$backup"
    chmod 600 -- "$backup"
    printf '%s\t%s\n' "$target" "$backup" >"$backup_dir/RESTORE.tsv"
    chmod 600 -- "$backup_dir/RESTORE.tsv"
    printf 'Backed up existing authinfo to %s\n' "$backup_dir"
  else
    printf 'Refusing to replace non-file authinfo path: %s\n' "$target" >&2
    exit 1
  fi
}

run_mkdir() {
  if [[ $DRY_RUN -eq 1 || $DOCTOR -eq 1 ]]; then
    printf '[dry-run] mkdir -p %q\n' "$*"
  else
    mkdir -p -- "$@"
  fi
}

# In dry-run mode print the exact Stow command; never create targets or invoke Stow.
run_stow() {
  if [[ $DRY_RUN -eq 1 ]]; then
    printf '[dry-run] stow'
    printf ' %q' "$@"
    printf '\n'
  else
    stow "$@"
  fi
}

if [[ $DOCTOR -eq 1 ]]; then
  doctor_status=0
  for tool in stow git git-crypt gpg brew; do
    if command -v "$tool" >/dev/null 2>&1; then
      printf '[OK] %s: %s\n' "$tool" "$(command -v "$tool")"
    else
      printf '[MISSING] %s\n' "$tool"
      doctor_status=1
    fi
  done

  if [[ -z "$SELECTION" ]] || selected authinfo; then
    if authinfo_available; then
      printf '[OK] Unlocked authinfo is available (contents not displayed).\n'
    else
      authinfo_status=$?
      [[ $authinfo_status -ne 2 ]] || exit "$authinfo_status"
      doctor_status=1
    fi
  fi

  if [[ -n "$SELECTION" ]]; then
    IFS=, read -r -a doctor_components <<<"$SELECTION"
  else
    doctor_components=(zsh authinfo pi claude copilot doom nvim aerospace ghostty pip sketchybar tmux brew)
  fi
  for component in "${doctor_components[@]}"; do
    case "$component" in
      doom)
        doctor_cmd emacs 'Doom editor'
        doctor_cmd doom 'Doom CLI bootstrap'
        ;;
      nvim) doctor_cmd nvim 'shared Neovim configuration' ;;
      ghostty) doctor_cmd ghostty 'terminal' ;;
      claude) doctor_cmd claude 'Claude Code CLI' ;;
      copilot) doctor_cmd copilot 'GitHub Copilot CLI' ;;
      pi) doctor_cmd pi 'pi coding agent' ;;
      aerospace) doctor_cmd aerospace 'AeroSpace window manager' ;;
      sketchybar) doctor_cmd sketchybar 'status bar' ;;
      tmux) doctor_cmd tmux 'terminal multiplexer' ;;
      zsh) doctor_cmd zsh 'interactive shell' ;;
      pip) doctor_cmd python3 'Python package tooling' ;;
    esac
  done
  exit "$doctor_status"
fi

if [[ $DRY_RUN -eq 0 ]]; then
  for tool in stow git git-crypt gpg; do
    if ! command -v "$tool" >/dev/null 2>&1; then
      echo "Missing prerequisite: $tool"
      exit 1
    fi
  done
fi

CONFIG_HOME="${XDG_CONFIG_HOME:-${HOME}/.config}"
echo "$CONFIG_HOME"

################
# stow'd files #
################

# Special-case zsh, authinfo, and pi because they do not follow the XDG spec.
if selected zsh; then
  run_stow -d "$SCRIPT_DIR" -vt ~ zsh
fi
if selected authinfo; then
  if authinfo_available; then
    if [[ $DRY_RUN -eq 1 ]]; then
      backup_macos_authinfo
      printf '[dry-run] ln -s %q %q\n' "$SCRIPT_DIR/../common/authinfo/.authinfo" "$HOME/.authinfo"
    else
      backup_macos_authinfo
      source_authinfo="$SCRIPT_DIR/../common/authinfo/.authinfo"
      if [[ -e "$HOME/.authinfo" || -L "$HOME/.authinfo" ]]; then
        if [[ -L "$HOME/.authinfo" ]]; then
          rm -f -- "$HOME/.authinfo"
        else
          printf 'Refusing to replace authinfo path after backup: %s\n' "$HOME/.authinfo" >&2
          exit 1
        fi
      fi
      ln -s -- "$source_authinfo" "$HOME/.authinfo"
    fi
  else
    authinfo_status=$?
    [[ $authinfo_status -ne 2 ]] || exit "$authinfo_status"
  fi
fi

# pi keeps auth.json and sessions/ alongside settings.json under ~/.pi/agent.
# Pre-create the dir and use --no-folding so stow only symlinks settings.json
# instead of replacing the whole agent/ directory with a symlink.
if selected pi; then
  run_mkdir ~/.pi/agent
  run_stow -d "$SCRIPT_DIR/../common" -vt ~ --no-folding pi
fi

# claude: settings.json + hooks live alongside plugin cache and other state.
# --no-folding and ignoring skills keeps live state and shared skill links separate.
if selected claude; then
  run_mkdir ~/.claude/hooks
  run_mkdir ~/.claude/skills
  run_stow -d "$SCRIPT_DIR/../common" -vt ~ --no-folding --ignore='(^|/)skills(/|$)' claude
  if [[ $DRY_RUN -eq 0 ]]; then
    for skill in "$SCRIPT_DIR/../common/skills"/*; do
      [[ -d "$skill" ]] || continue
      name="$(basename "$skill")"
      target="$HOME/.claude/skills/$name"
      if [[ -e "$target" || -L "$target" ]]; then
        continue
      else
        ln -s -- "$skill" "$target"
      fi
    done
  fi
fi

# copilot: global instructions + skills live alongside session state.
if selected copilot; then
  run_mkdir ~/.copilot/skills
  run_stow -d "$SCRIPT_DIR/../common" -vt ~ --no-folding --ignore='(^|/)skills(/|$)' copilot
  if [[ $DRY_RUN -eq 0 ]]; then
    for skill in "$SCRIPT_DIR/../common/skills"/*; do
      [[ -d "$skill" ]] || continue
      name="$(basename "$skill")"
      target="$HOME/.copilot/skills/$name"
      if [[ -e "$target" || -L "$target" ]]; then
        continue
      else
        ln -s -- "$skill" "$target"
      fi
    done
  fi
fi

if selected doom; then
  run_mkdir "${CONFIG_HOME}/doom"
  run_stow -d "$SCRIPT_DIR/../common" -vt "${CONFIG_HOME}/doom" doom
fi

if selected nvim; then
  run_mkdir "${CONFIG_HOME}/nvim"
  run_stow -d "$SCRIPT_DIR/../common" -vt "${CONFIG_HOME}/nvim" nvim
fi

for component in \
  aerospace \
  ghostty \
  pip \
  sketchybar \
  tmux; do
  if selected "$component"; then
    run_mkdir "${CONFIG_HOME}/${component}"
    run_stow -d "$SCRIPT_DIR" -vt "${CONFIG_HOME}/${component}" "${component}"
  fi
done

#######################
# end of stow'd files #
#######################

################
# tmux plugins #
################

# TODO: move this to XDG
if selected tmux && [ ! -d ~/.tmux/plugins/tpm ]; then
  run git clone https://github.com/tmux-plugins/tpm ~/.tmux/plugins/tpm
  # I stole this from https://github.com/tmux-plugins/tpm/issues/6
  run env TMUX_PLUGIN_MANAGER_PATH="$HOME/.tmux/plugins/" ~/.tmux/plugins/tpm/bin/install_plugins
  # Remember that tmux plugins have different requirements, e.g. tmux-jump requires ruby to be installed!
  # TODO: figure out a way to specify (and install?) tmux-plugins requirements?
fi

#######################
# end of tmux plugins #
#######################

####################
# Install Brewfile #
####################

if [[ -z "$SELECTION" ]] || selected brew; then
  if [[ $DRY_RUN -eq 1 ]]; then
    echo "[dry-run] would run: brew bundle (file=$SCRIPT_DIR/Brewfile)"
    if command -v brew >/dev/null 2>&1; then
      echo "[dry-run] running: brew bundle list --all --file=$SCRIPT_DIR/Brewfile"
      brew bundle list --all --file="$SCRIPT_DIR/Brewfile" >/dev/null
    else
      echo "[dry-run]   (brew not available on this host; skipping list)"
    fi
  else
    pushd "$SCRIPT_DIR" >/dev/null
    brew bundle
    popd >/dev/null
  fi
fi

###################
# End of Brewfile #
###################

############################
# Window manager migration #
############################

# AeroSpace owns the global window-management shortcuts. Stop the old services
# first so skhd cannot intercept AeroSpace bindings.
if [[ -z "$SELECTION" ]] || selected aerospace; then
  for plist in \
    "$HOME"/Library/LaunchAgents/com.*.skhd.plist \
    "$HOME"/Library/LaunchAgents/com.*.yabai.plist; do
    [[ -e $plist || -L $plist ]] || continue
    run launchctl unload "$plist" || true
  done

  for legacy_config in \
    "${CONFIG_HOME}/skhd/skhdrc" \
    "${CONFIG_HOME}/yabai/yabairc"; do
    if [[ -L $legacy_config ]]; then
      run rm "$legacy_config"
    fi
  done

  for formula in skhd yabai; do
    if brew list --formula "$formula" >/dev/null 2>&1; then
      run brew uninstall --formula "$formula"
    fi
  done

  run open -a AeroSpace
fi

################################
# End window manager migration #
################################

######################
# sketchybar service #
######################

# `brew services restart` starts the agent if it is not running yet, so this is
# idempotent. sketchybar draws the focused-space indicator that macOS does not
# provide; AeroSpace's top gap reserves the room it occupies.
if selected sketchybar && command -v sketchybar >/dev/null 2>&1; then
  run brew services restart felixkratz/formulae/sketchybar
  echo "sketchybar service started."
else
  echo "Warning: sketchybar is not installed — status bar not started."
fi

#############################
# end of sketchybar service #
#############################

##############
# Doom Emacs #
##############

if selected doom && [ ! -d "${CONFIG_HOME}/emacs" ]; then
  run git clone --depth=1 https://github.com/doomemacs/doomemacs "${CONFIG_HOME}/emacs"
  run env DOOMDIR="${CONFIG_HOME}/doom" "${CONFIG_HOME}/emacs/bin/doom" install --no-config --no-env
fi

#####################
# End of Doom Emacs #
#####################

############
# zsh area #
############
if selected zsh && [ ! -d ~/.oh-my-zsh ]; then
  if [[ $DRY_RUN -eq 1 ]]; then
    echo "[dry-run] would run: oh-my-zsh installer (curl|sh)"
  else
    sh -c "$(curl -fsSL https://raw.github.com/ohmyzsh/ohmyzsh/master/tools/install.sh) --unattended --keep-zshrc"
  fi
fi

ZSH_CUSTOM=${ZSH_CUSTOM:-~/.oh-my-zsh/custom}

if selected zsh; then
  plugin_definitions=(
    "zsh-autosuggestions"
    "zsh-completions"
    "zdharma-continuum fast-syntax-highlighting"
    "chrissicool zsh-256color"
    "Aloxaf fzf-tab"
  )

  for entry in "${plugin_definitions[@]}"; do
    user="zsh-users"
    plugin=""
    read -r first second <<<"$entry"
    if [[ -n $second ]]; then
      user="$first"
      plugin="$second"
    else
      plugin="$first"
    fi
    target_dir="$ZSH_CUSTOM/plugins/$plugin"
    if [ ! -d "$target_dir" ]; then
      run git clone "https://github.com/$user/$plugin" "$target_dir"
    fi
  done

  theme_user=romkatv
  theme_name=powerlevel10k
  theme_dir="$ZSH_CUSTOM/themes/$theme_name"
  if [ ! -d "$theme_dir" ]; then
    run git clone --depth=1 "https://github.com/$theme_user/$theme_name.git" "$theme_dir"
  fi
fi

###################
# end of zsh area #
###################

############################
# Overwrite macos defaults #
############################
if [[ -z "$SELECTION" ]]; then
  run defaults write com.apple.dock appswitcher-all-displays -bool true
  run defaults write com.apple.dock autohide -bool true
  # Auto-hide the macOS menu bar so SketchyBar owns the top row.
  run defaults write NSGlobalDomain _HIHideMenuBar -bool true
  # Keep native Spaces animations disabled for the occasional macOS Space or
  # Mission Control use outside AeroSpace. reduceMotion requires a logout/login.
  run defaults write com.apple.dock expose-animation-duration -float 0
  run defaults write com.apple.dock workspaces-swoosh-animation-off -bool YES
  run defaults write com.apple.universalaccess reduceMotion -bool true
  # Disable standard window open/close/zoom animations globally.
  run defaults write NSGlobalDomain NSAutomaticWindowAnimationsEnabled -bool false
  run defaults write com.apple.screencapture location -string "$HOME/Desktop"
  run defaults write com.apple.screencapture disable-shadow -bool true
  run defaults write com.apple.screencapture type -string "png"
  run defaults write com.apple.Finder AppleShowAllFiles -bool true
  # The Dock and menu bar defaults require their respective processes to restart.
  run killall Dock
  run killall SystemUIServer
fi

###################################
# End of Overwrite macos defaults #
###################################

########
# Misc #
########

# fzf has been such an integral part of the toolset
if selected zsh && [ ! -d ~/.fzf ]; then
  run git clone --depth 1 https://github.com/junegunn/fzf.git ~/.fzf
  run ~/.fzf/install --key-bindings --completion --update-rc --no-bash --no-fish
fi

###############
# end of misc #
###############
