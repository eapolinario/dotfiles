#!/usr/bin/env bash

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
readonly SCRIPT_DIR
readonly REPO_DIR="$SCRIPT_DIR"
readonly DEFAULT_PROFILE="$SCRIPT_DIR/bootstrap/profile.json"

platform=auto
profile="$DEFAULT_PROFILE"
profile_explicit=false
components=
ssh_mode=
dry_run=false
doctor=false
credentials_only=false
dotfiles_only=false
ssh_check=false
ssh_host=
ssh_command=
gpg_smoke=false
nixos_host=
apply_nixos=false
confirm_nixos=false
vault_list=false
vault_ref_assignments=()
credential_temp=
owned_bw_session=false
temporary_agent_pid=
credential_setup_complete=false
gpg_key_rollback=false
gpg_key_secret_was_present=false
gpg_key_public_was_present=false
gpg_key_homedir=
gpg_key_fingerprint=
temp_gpg_homedir=
gitcrypt_unlocked_by_bootstrap=false
ssh_state_snapshotted=false
ssh_config_was_present=false
ssh_env_was_present=false
ssh_systemd_env_was_present=false
ssh_known_hosts_was_present=false
ssh_shell_was_present=false
ssh_shell_file=
ssh_shell_snapshot=
ssh_config_snapshot=
ssh_env_snapshot=
ssh_systemd_env_snapshot=
ssh_known_hosts_snapshot=

declare -a cleanup_paths=()

usage() {
  printf '%s\n' \
    'Usage: ./bootstrap.sh [OPTIONS]' \
    '' \
    '  -n, --dry-run             Read-only plan; never writes, downloads, packages, or changes vault/key state' \
    '      --doctor              Read-only target/prerequisite report' \
    '      --platform NAME       auto, omarchy, macos, or nixos' \
    '      --profile PATH        Non-secret credential profile (default: bootstrap/profile.json)' \
    '      --components LIST     Comma-separated dotfile component selection' \
    '      --only LIST           Alias for --components' \
    '      --credentials-only    Restore credentials and unlock authinfo; do not install dotfiles' \
    '      --dotfiles-only       Install dotfiles; do not access Bitwarden or restore keys' \
    '      --ssh-mode MODE       desktop (preferred) or local (explicit private-key restore)' \
    '      --ssh-check           Opt in to an isolated SSH authentication smoke check' \
    '      --ssh-host HOST       Override the profile host for --ssh-check' \
    '      --ssh-command TEXT    Harmless command for a non-GitHub SSH check' \
    '      --gpg-smoke           Opt in to GPG encrypt/decrypt and sign/verify smoke checks' \
    '      --list-vault-items    Read-only: list Vault item IDs/names/types; never print fields' \
    '      --set-vault-ref K=V   Set exact public item refs (gpg=NAME or ssh.ROLE=NAME)' \
    '      --nixos-host HOST     NixOS host for an explicit switch' \
    '      --apply-nixos         Switch NixOS instead of stopping after prepare/check' \
    '      --confirm-nixos       Confirm the explicit NixOS switch' \
    '  -h, --help                Show this help' \
    '' \
    'Examples:' \
    '  ./bootstrap.sh --dry-run' \
    '  ./bootstrap.sh --doctor --platform omarchy' \
    '  ./bootstrap.sh --platform omarchy --credentials-only' \
    '  ./bootstrap.sh --platform nixos --nixos-host fusion-vm --apply-nixos --confirm-nixos'
}

fail() {
  printf 'ERROR: %s\n' "$*" >&2
  exit 1
}

warn() {
  printf 'WARNING: %s\n' "$*" >&2
}

require_cmd() {
  command -v "$1" >/dev/null 2>&1 || fail "Missing dependency: $1. See docs/bootstrap.md."
}

parse_args() {
  while (($#)); do
    case "$1" in
      -n | --dry-run) dry_run=true ;;
      --doctor) doctor=true ;;
      --platform)
        (($# >= 2)) && [[ -n "$2" && "$2" != --* ]] || fail "$1 requires a value"
        platform="$2"
        shift
        ;;
      --platform=*) platform="${1#*=}" ;;
      --profile)
        (($# >= 2)) && [[ -n "$2" && "$2" != --* ]] || fail "$1 requires a value"
        profile="$2"
        profile_explicit=true
        shift
        ;;
      --profile=*)
        profile="${1#*=}"
        profile_explicit=true
        ;;
      --components | --only)
        (($# >= 2)) && [[ -n "$2" && "$2" != --* ]] || fail "$1 requires a value"
        [[ -z "$components" ]] || fail 'Specify component selection only once'
        components="$2"
        shift
        ;;
      --components=* | --only=*)
        [[ -z "$components" ]] || fail 'Specify component selection only once'
        components="${1#*=}"
        ;;
      --credentials-only) credentials_only=true ;;
      --dotfiles-only | --skip-credentials) dotfiles_only=true ;;
      --ssh-mode)
        (($# >= 2)) && [[ -n "$2" && "$2" != --* ]] || fail "$1 requires a value"
        ssh_mode="$2"
        shift
        ;;
      --ssh-mode=*) ssh_mode="${1#*=}" ;;
      --ssh-check) ssh_check=true ;;
      --ssh-host)
        (($# >= 2)) && [[ -n "$2" && "$2" != --* ]] || fail "$1 requires a value"
        ssh_host="$2"
        shift
        ;;
      --ssh-host=*) ssh_host="${1#*=}" ;;
      --ssh-command)
        (($# >= 2)) && [[ -n "$2" && "$2" != --* ]] || fail "$1 requires a value"
        ssh_command="$2"
        shift
        ;;
      --ssh-command=*) ssh_command="${1#*=}" ;;
      --gpg-smoke) gpg_smoke=true ;;
      --list-vault-items) vault_list=true ;;
      --set-vault-ref)
        (($# >= 2)) && [[ -n "$2" && "$2" != --* ]] || fail "$1 requires K=V"
        vault_ref_assignments+=("$2")
        shift
        ;;
      --set-vault-ref=*) vault_ref_assignments+=("${1#*=}") ;;
      --nixos-host | --host)
        (($# >= 2)) && [[ -n "$2" && "$2" != --* ]] || fail "$1 requires a value"
        nixos_host="$2"
        shift
        ;;
      --nixos-host=* | --host=*) nixos_host="${1#*=}" ;;
      --apply-nixos) apply_nixos=true ;;
      --confirm-nixos | --confirm) confirm_nixos=true ;;
      -h | --help)
        usage
        exit 0
        ;;
      *) fail "Unknown option: $1 (see --help)" ;;
    esac
    shift
  done

  if [[ "$vault_list" == true && "${#vault_ref_assignments[@]}" -gt 0 ]]; then
    fail '--list-vault-items and --set-vault-ref cannot be combined'
  fi
  if [[ "$credentials_only" == true && "$dotfiles_only" == true ]]; then
    fail '--credentials-only and --dotfiles-only cannot be combined'
  fi
  if [[ -n "$ssh_mode" && "$ssh_mode" != desktop && "$ssh_mode" != local ]]; then
    fail 'Invalid --ssh-mode: use desktop or local'
  fi
  if [[ "$apply_nixos" == true && -z "$nixos_host" ]]; then
    fail '--apply-nixos requires --nixos-host HOST'
  fi
  if [[ "$apply_nixos" == true && "$confirm_nixos" != true ]]; then
    fail '--apply-nixos requires --confirm-nixos'
  fi
  if [[ "$confirm_nixos" == true && "$apply_nixos" != true ]]; then
    fail '--confirm-nixos requires --apply-nixos'
  fi
}

portable_normalize_path() {
  local path="$1" component i normalized='/' last
  local -a raw_parts=() parts=()
  if [[ "$path" != /* ]]; then
    path="$PWD/$path"
  fi
  IFS='/' read -r -a raw_parts <<<"$path"
  for component in "${raw_parts[@]}"; do
    case "$component" in
      '' | '.') continue ;;
      '..')
        if [[ "${#parts[@]}" -gt 0 ]]; then
          last=$((${#parts[@]} - 1))
          unset "parts[$last]"
        fi
        ;;
      *) parts+=("$component") ;;
    esac
  done
  for i in "${!parts[@]}"; do
    [[ "$i" -eq 0 ]] || normalized+='/'
    normalized+="${parts[$i]}"
  done
  [[ "$normalized" == '/' ]] || normalized="/${normalized#/}"
  printf '%s\n' "$normalized"
}

local_profile_path() {
  local config_home="${XDG_CONFIG_HOME:-$HOME/.config}"
  if [[ "$config_home" != /* ]]; then
    config_home="$PWD/$config_home"
  fi
  printf '%s\n' "$(portable_normalize_path "$config_home/dotfiles/bootstrap-profile.json")"
}

normalize_profile_path() {
  local local_profile
  if [[ "$profile_explicit" != true ]]; then
    local_profile="$(local_profile_path)"
    if [[ -r "$local_profile" ]]; then
      profile="$local_profile"
    fi
  fi
  if [[ "$profile" != /* ]]; then
    profile="$PWD/$profile"
  fi
  profile="$(portable_normalize_path "$profile")"
}

# Detect only; never install or activate anything here.
detect_platform() {
  local os_name os_id
  os_name="$(uname -s 2>/dev/null || printf unknown)"
  case "$platform" in
    auto)
      case "$os_name" in
        Darwin) platform=macos ;;
        Linux)
          os_id=
          if [[ -r /etc/os-release ]]; then
            os_id="$(
              . /etc/os-release
              printf '%s' "${ID:-}${ID_LIKE:-}"
            )"
          fi
          if [[ "$os_id" == *nixos* ]]; then
            platform=nixos
          elif [[ "$os_id" == *arch* || "$os_id" == *omarchy* ]]; then
            platform=omarchy
          else
            fail "Could not detect a supported platform automatically (uname=$os_name, os-release=${os_id:-unknown}). Use --platform"
          fi
          ;;
        *) fail "Unsupported host: $os_name. Use --platform on a supported machine" ;;
      esac
      ;;
    omarchy | macos | nixos) : ;;
    *) fail 'Invalid --platform: use auto, omarchy, macos, or nixos' ;;
  esac
}

validate_profile_shape() {
  [[ -r "$profile" ]] || fail "Credential profile is missing or unreadable: $profile"
  require_cmd jq
  jq -e '
    (.schema == 1) and
    (.gpg | type == "object") and
    (.gpg.fingerprint | type == "string") and
    (.gpg.authorized_fingerprints | type == "array") and
    (.gpg.fields | type == "object") and
    (.ssh | type == "object") and
    (.ssh.items | type == "array")
  ' "$profile" >/dev/null 2>&1 || fail 'Invalid credential profile: expected schema 1 with gpg and ssh objects'

  if [[ "$dry_run" != true && "$doctor" != true ]]; then
    [[ -n "$(jq -r '.gpg.item_id // ""' "$profile")" || -n "$(jq -r '.gpg.item_ref // ""' "$profile")" ]] ||
      fail 'GPG profile is missing item_id and item_ref'
  fi
  jq -e '([.gpg.authorized_fingerprints[]? | type == "string"] | all)' "$profile" >/dev/null 2>&1 ||
    fail 'GPG profile authorized_fingerprints must contain strings'
  gpg_profile_fingerprint="$(normalize_fingerprint "$(jq -r '.gpg.fingerprint // ""' "$profile")")"
  if [[ "${#gpg_profile_fingerprint}" != 40 && "${#gpg_profile_fingerprint}" != 64 ]] ||
    [[ ! "$gpg_profile_fingerprint" =~ ^[A-F0-9]+$ ]]; then
    fail 'GPG profile fingerprint must be a 40- or 64-character OpenPGP fingerprint'
  fi

  if [[ "$(jq -r '.ssh.mode // "desktop"' "$profile")" != desktop &&
  "$(jq -r '.ssh.mode // "desktop"' "$profile")" != local ]]; then
    fail 'Invalid profile ssh.mode: use desktop or local'
  fi

  local count item role host fingerprint user
  count="$(jq -r '.ssh.items | length' "$profile")"
  for ((item = 0; item < count; item++)); do
    jq -e ".ssh.items[$item] | type == \"object\"" "$profile" >/dev/null ||
      fail "Invalid SSH profile item at index $item"
    role="$(jq -r ".ssh.items[$item].role // \"\"" "$profile")"
    host="$(jq -r ".ssh.items[$item].host // \"\"" "$profile")"
    fingerprint="$(jq -r ".ssh.items[$item].expected_fingerprint // \"\"" "$profile")"
    user="$(jq -r ".ssh.items[$item].user // \"git\"" "$profile")"
    [[ -n "$role" ]] || fail "SSH profile item $item is missing role"
    [[ "$role" =~ ^[A-Za-z0-9._-]+$ ]] || fail "Invalid SSH profile role: $role"
    [[ -n "$host" ]] || fail "SSH profile item $role is missing host"
    [[ "$host" =~ ^[A-Za-z0-9._-]+$ ]] || fail "Invalid SSH profile host: $host"
    [[ -n "$fingerprint" ]] || fail "SSH profile item $role is missing expected_fingerprint"
    if [[ "$(jq -r ".ssh.items[$item].host_key_fingerprints | type" "$profile")" != array ]]; then
      fail "SSH profile item $role is missing host_key_fingerprints"
    fi
    [[ -n "$user" && "$user" =~ ^[A-Za-z0-9._-]+$ ]] || fail "SSH profile item $role has an invalid user"
    [[ "$fingerprint" =~ ^SHA256:[A-Za-z0-9+/]{43}$ ||
      "$fingerprint" =~ ^MD5:([0-9A-Fa-f]{2}:){15}[0-9A-Fa-f]{2}$ ]] ||
      fail "SSH profile item $role has an invalid SHA256 or MD5 public-key fingerprint"
    if [[ "$dry_run" != true && "$doctor" != true ]]; then
      [[ -n "$(jq -r ".ssh.items[$item].item_id // \"\"" "$profile")" || -n "$(jq -r ".ssh.items[$item].item_ref // \"\"" "$profile")" ]] ||
        fail "SSH profile item $role is missing item_id and item_ref"
    fi
  done
}

profile_public_value() {
  local query="$1"
  if command -v jq >/dev/null 2>&1 && [[ -r "$profile" ]]; then
    jq -r "$query" "$profile" 2>/dev/null || printf invalid
  else
    printf unavailable
  fi
}

print_target() {
  local arch shell_name
  arch="$(uname -m 2>/dev/null || printf unknown)"
  shell_name="${SHELL:-${BASH:-unknown}}"
  printf 'Target: platform=%s arch=%s shell=%s\n' "$platform" "$arch" "$shell_name"
  printf 'Checkout: %s\n' "$REPO_DIR"
  printf 'Credential profile: %s\n' "$profile"
  if [[ -n "$components" ]]; then
    printf 'Components: %s\n' "$components"
  else
    printf 'Components: platform default\n'
  fi
}

is_authinfo_unlocked() {
  local source="$REPO_DIR/common/authinfo/.authinfo"
  local header
  [[ -f "$source" && -r "$source" && -s "$source" ]] || return 1
  header="$(od -An -tx1 -N10 -- "$source" 2>/dev/null | tr -d ' \n')"
  [[ "$header" != '00474954435259505400' ]]
}

git_crypt_filter_intact() {
  local attr clean_filter
  if ! git -C "$REPO_DIR" rev-parse --git-dir >/dev/null 2>&1; then
    return 0
  fi
  attr="$(git -C "$REPO_DIR" check-attr filter -- common/authinfo/.authinfo 2>/dev/null || true)"
  [[ "$attr" == *': filter: git-crypt' ]] || return 1
  clean_filter="$(git -C "$REPO_DIR" config --get filter.git-crypt.clean 2>/dev/null || true)"
  [[ -n "$clean_filter" ]]
}

restore_partial_ssh_state() {
  [[ "$ssh_state_snapshotted" == true ]] || return 0
  local ssh_dir config_home target snapshot
  ssh_dir="$(normalize_ssh_dir)"
  config_home="${XDG_CONFIG_HOME:-$HOME/.config}"
  [[ "$config_home" != /* ]] && config_home="$PWD/$config_home"
  config_home="$(portable_normalize_path "$config_home")"

  target="$ssh_dir/config"
  if [[ "$ssh_config_was_present" == true ]]; then
    snapshot="$ssh_config_snapshot"
    if [[ -n "$snapshot" && -f "$snapshot" ]]; then
      mkdir -p -- "$(dirname "$target")"
      cp -- "$snapshot" "$target"
      chmod 600 -- "$target"
    fi
  elif [[ -f "$target" ]]; then
    rm -f -- "$target"
  fi

  target="$config_home/dotfiles/ssh-agent.env"
  if [[ "$ssh_env_was_present" == true ]]; then
    snapshot="$ssh_env_snapshot"
    if [[ -n "$snapshot" && -f "$snapshot" ]]; then
      mkdir -p -- "$(dirname "$target")"
      cp -- "$snapshot" "$target"
      chmod 600 -- "$target"
    fi
  elif [[ -f "$target" ]]; then
    rm -f -- "$target"
  fi

  target="$config_home/environment.d/60-bitwarden-ssh-agent.conf"
  if [[ "$ssh_systemd_env_was_present" == true ]]; then
    snapshot="$ssh_systemd_env_snapshot"
    if [[ -n "$snapshot" && -f "$snapshot" ]]; then
      mkdir -p -- "$(dirname "$target")"
      cp -- "$snapshot" "$target"
      chmod 644 -- "$target"
    fi
  elif [[ -f "$target" ]]; then
    rm -f -- "$target"
  fi

  if [[ "$ssh_shell_was_present" == true ]]; then
    target="$ssh_shell_file"
    snapshot="$ssh_shell_snapshot"
    if [[ -n "$snapshot" && -f "$snapshot" ]]; then
      cp -- "$snapshot" "$target"
      chmod 600 -- "$target"
    fi
  elif [[ -n "$ssh_shell_file" && -f "$ssh_shell_file" ]]; then
    rm -f -- "$ssh_shell_file"
  fi

  target="$ssh_dir/known_hosts"
  if [[ "$ssh_known_hosts_was_present" == true ]]; then
    snapshot="$ssh_known_hosts_snapshot"
    if [[ -n "$snapshot" && -f "$snapshot" ]]; then
      cp -- "$snapshot" "$target"
      chmod 600 -- "$target"
    fi
  elif [[ -f "$target" ]]; then
    rm -f -- "$target"
  fi
}

cleanup_temp() {
  local path
  if [[ -n "$temporary_agent_pid" ]]; then
    kill "$temporary_agent_pid" >/dev/null 2>&1 || true
  fi
  if [[ -n "$temp_gpg_homedir" && -d "$temp_gpg_homedir" ]] && command -v gpgconf >/dev/null 2>&1; then
    gpgconf --homedir "$temp_gpg_homedir" --kill gpg-agent >/dev/null 2>&1 || true
  fi
  if [[ "$credential_setup_complete" != true && "$gpg_key_rollback" == true &&
    -n "$gpg_key_homedir" && -n "$gpg_key_fingerprint" && -x "$(command -v gpg 2>/dev/null || printf /bin/false)" ]]; then
    if [[ "$gpg_key_secret_was_present" != true ]]; then
      gpg --batch --homedir "$gpg_key_homedir" --yes --delete-secret-keys "$gpg_key_fingerprint" >/dev/null 2>&1 || true
    fi
    if [[ "$gpg_key_public_was_present" != true ]]; then
      gpg --batch --homedir "$gpg_key_homedir" --yes --delete-keys "$gpg_key_fingerprint" >/dev/null 2>&1 || true
    fi
  fi
  if [[ "$credential_setup_complete" != true ]]; then
    restore_partial_ssh_state
    if [[ "$gitcrypt_unlocked_by_bootstrap" == true ]]; then
      (cd "$REPO_DIR" && git-crypt lock >/dev/null 2>&1) || true
    fi
  fi
  for path in "${cleanup_paths[@]}"; do
    if [[ -d "$path" ]]; then
      rm -rf -- "$path"
    elif [[ -e "$path" || -L "$path" ]]; then
      rm -f -- "$path"
    fi
  done
  if [[ -n "$credential_temp" && -d "$credential_temp" ]]; then
    rm -rf -- "$credential_temp"
  fi
  if [[ "$owned_bw_session" == true ]]; then
    if command -v bw >/dev/null 2>&1; then
      bw lock >/dev/null 2>&1 || true
    fi
    unset BW_SESSION || true
  fi
}

trap 'cleanup_temp' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

append_unique_item() {
  local target_var="$1" value="$2" existing
  local -a items=()
  eval "items=(\"\${${target_var}[@]}\")"
  for existing in "${items[@]}"; do
    [[ "$existing" != "$value" ]] || return 0
  done
  eval "${target_var}+=(\"\$value\")"
}

bitwarden_desktop_present() {
  case "$platform" in
    macos)
      [[ -d /Applications/Bitwarden.app || -d "$HOME/Applications/Bitwarden.app" ]] ||
        command -v bitwarden >/dev/null 2>&1 ||
        command -v bitwarden-desktop >/dev/null 2>&1
      ;;
    omarchy | nixos)
      command -v bitwarden-desktop >/dev/null 2>&1 ||
        command -v bitwarden >/dev/null 2>&1 ||
        [[ -d "$HOME/.var/app/com.bitwarden.desktop" ]]
      ;;
    *) return 1 ;;
  esac
}

build_resume_command() {
  local cmd="./bootstrap.sh --platform $platform"
  [[ -z "$components" ]] || cmd+=" --components $components"
  [[ "$credentials_only" != true ]] || cmd+=" --credentials-only"
  [[ "$dotfiles_only" != true ]] || cmd+=" --dotfiles-only"
  [[ -z "$ssh_mode" ]] || cmd+=" --ssh-mode $ssh_mode"
  [[ "$profile" == "$DEFAULT_PROFILE" ]] || cmd+=" --profile $profile"
  [[ -z "$nixos_host" ]] || cmd+=" --nixos-host $nixos_host"
  if [[ "$apply_nixos" == true && "$confirm_nixos" == true ]]; then
    cmd+=' --apply-nixos --confirm-nixos'
  fi
  printf '%s\n' "$cmd"
}

run_doctor() {
  local status=0 tool count ssh_profile_index ssh_profile_role ssh_profile_item_id ssh_profile_item_ref
  local doctor_ssh_mode='' doctor_profile_socket='' doctor_detected_socket=''
  local need_vault_refs=false need_desktop_agent=false missing_brew=false missing_bw_cask=false
  local -a missing_omarchy_pkgs=() missing_omarchy_aur_pkgs=() missing_macos_formulae=() missing_nixos_pkgs=()
  local step_num=1

  print_target

  printf '\n--- Minimal Bootstrap Prerequisites (%s) ---\n' "$platform"
  if [[ -n "${DOTFILES_DIR:-}" ]]; then
    local normalized_dotfiles_dir
    normalized_dotfiles_dir="$(portable_normalize_path "$DOTFILES_DIR")"
    if [[ "$normalized_dotfiles_dir" == "$REPO_DIR" ]]; then
      printf '[OK] DOTFILES_DIR: %s\n' "$normalized_dotfiles_dir"
    else
      printf '[WARNING] DOTFILES_DIR=%s differs from this checkout (%s)\n' "$DOTFILES_DIR" "$REPO_DIR"
    fi
  else
    printf '[INFO] DOTFILES_DIR is not set in the current environment (bootstrap configures %s/dotfiles/env.sh; NixOS declares it in home.sessionVariables)\n' "${XDG_CONFIG_HOME:-$HOME/.config}"
  fi
  for tool in git bash; do
    if command -v "$tool" >/dev/null 2>&1; then
      printf '[OK] %s: %s\n' "$tool" "$(command -v "$tool")"
    else
      printf '[MISSING] %s\n' "$tool"
      status=1
      case "$platform" in
        omarchy) append_unique_item missing_omarchy_pkgs "$tool" ;;
        macos) append_unique_item missing_macos_formulae "$tool" ;;
        nixos) append_unique_item missing_nixos_pkgs "nixpkgs#$tool" ;;
      esac
    fi
  done

  if [[ "$dotfiles_only" != true ]]; then
    doctor_ssh_mode="${ssh_mode:-$(profile_public_value '.ssh.mode // "desktop"')}"
    if [[ "$doctor_ssh_mode" != desktop && "$doctor_ssh_mode" != local ]]; then
      doctor_ssh_mode=desktop
    fi
  fi

  case "$platform" in
    omarchy)
      for tool in stow jq bw gpg git-crypt ssh ssh-keygen; do
        if [[ "$dotfiles_only" == true && "$tool" != stow ]]; then
          continue
        fi
        if [[ "$credentials_only" == true && "$tool" == stow ]]; then
          continue
        fi
        if command -v "$tool" >/dev/null 2>&1; then
          printf '[OK] omarchy dependency %s: %s\n' "$tool" "$(command -v "$tool")"
        else
          printf '[MISSING] omarchy dependency %s\n' "$tool"
          status=1
          case "$tool" in
            stow) append_unique_item missing_omarchy_pkgs stow ;;
            jq) append_unique_item missing_omarchy_pkgs jq ;;
            bw) append_unique_item missing_omarchy_aur_pkgs bitwarden-cli-bin ;;
            gpg)
              append_unique_item missing_omarchy_pkgs gnupg
              append_unique_item missing_omarchy_pkgs pinentry
              ;;
            git-crypt) append_unique_item missing_omarchy_pkgs git-crypt ;;
            ssh | ssh-keygen) append_unique_item missing_omarchy_pkgs openssh ;;
          esac
        fi
      done
      if [[ "$dotfiles_only" != true && "$doctor_ssh_mode" == desktop ]]; then
        if bitwarden_desktop_present; then
          printf '[OK] omarchy dependency bitwarden-desktop\n'
        else
          printf '[MISSING] omarchy dependency bitwarden-desktop\n'
          append_unique_item missing_omarchy_pkgs bitwarden
          status=1
        fi
      fi
      ;;
    macos)
      for tool in brew stow jq bw gpg git-crypt ssh ssh-keygen; do
        if [[ "$dotfiles_only" == true && "$tool" != brew && "$tool" != stow ]]; then
          continue
        fi
        if [[ "$credentials_only" == true && "$tool" == stow ]]; then
          continue
        fi
        if command -v "$tool" >/dev/null 2>&1; then
          printf '[OK] macOS dependency %s: %s\n' "$tool" "$(command -v "$tool")"
        else
          printf '[MISSING] macOS dependency %s\n' "$tool"
          status=1
          case "$tool" in
            brew) missing_brew=true ;;
            stow) append_unique_item missing_macos_formulae stow ;;
            jq) append_unique_item missing_macos_formulae jq ;;
            bw) append_unique_item missing_macos_formulae bitwarden-cli ;;
            gpg)
              append_unique_item missing_macos_formulae gnupg
              append_unique_item missing_macos_formulae pinentry-mac
              ;;
            git-crypt) append_unique_item missing_macos_formulae git-crypt ;;
            ssh | ssh-keygen) append_unique_item missing_macos_formulae openssh ;;
          esac
        fi
      done
      if [[ "$dotfiles_only" != true && "$doctor_ssh_mode" == desktop ]]; then
        if bitwarden_desktop_present; then
          printf '[OK] macOS dependency bitwarden-desktop\n'
        else
          printf '[MISSING] macOS dependency bitwarden-desktop\n'
          missing_bw_cask=true
          status=1
        fi
      fi
      ;;
    nixos)
      for tool in nix make jq bw gpg git-crypt ssh ssh-keygen; do
        if [[ "$dotfiles_only" == true && "$tool" != nix && "$tool" != make ]]; then
          continue
        fi
        if [[ "$credentials_only" == true && ("$tool" == nix || "$tool" == make) ]]; then
          continue
        fi
        if command -v "$tool" >/dev/null 2>&1; then
          printf '[OK] NixOS dependency %s: %s\n' "$tool" "$(command -v "$tool")"
        else
          printf '[MISSING] NixOS dependency %s\n' "$tool"
          status=1
          case "$tool" in
            make) append_unique_item missing_nixos_pkgs 'nixpkgs#gnumake' ;;
            jq) append_unique_item missing_nixos_pkgs 'nixpkgs#jq' ;;
            bw) append_unique_item missing_nixos_pkgs 'nixpkgs#bitwarden-cli' ;;
            gpg) append_unique_item missing_nixos_pkgs 'nixpkgs#gnupg' ;;
            git-crypt) append_unique_item missing_nixos_pkgs 'nixpkgs#git-crypt' ;;
            ssh | ssh-keygen) append_unique_item missing_nixos_pkgs 'nixpkgs#openssh' ;;
          esac
        fi
      done
      if [[ "$dotfiles_only" != true && "$doctor_ssh_mode" == desktop ]]; then
        if bitwarden_desktop_present; then
          printf '[OK] NixOS dependency bitwarden-desktop\n'
        else
          printf '[MISSING] NixOS dependency bitwarden-desktop\n'
          append_unique_item missing_nixos_pkgs 'nixpkgs#bitwarden-desktop'
          status=1
        fi
      fi
      ;;
  esac

  if [[ "$dotfiles_only" != true ]]; then
    printf '\n--- Credential Profile, Vault & SSH Agent ---\n'
    if [[ -r "$profile" ]]; then
      printf '[OK] profile readable: %s\n' "$profile"
      if command -v jq >/dev/null 2>&1; then
        if validate_profile_shape >/dev/null 2>&1; then
          printf '[INFO] GPG fingerprint: %s\n' "$(profile_public_value '.gpg.fingerprint // ""')"
          printf '[INFO] SSH profile items: %s\n' "$(profile_public_value '.ssh.items | length')"
        else
          printf '[BLOCKED] invalid credential profile shape\n'
          status=1
        fi
      else
        printf '[MISSING] jq (required to resolve the profile)\n'
        status=1
      fi
    else
      printf '[BLOCKED] profile is missing or unreadable: %s\n' "$profile"
      status=1
    fi

    if [[ -r "$profile" ]] && command -v jq >/dev/null 2>&1; then
      if [[ -z "$(jq -r '.gpg.item_id // ""' "$profile" 2>/dev/null)" && -z "$(jq -r '.gpg.item_ref // ""' "$profile" 2>/dev/null)" ]]; then
        printf '[BLOCKED] GPG profile item_id/item_ref is not configured\n'
        need_vault_refs=true
        status=1
      fi
      count="$(jq -r '.ssh.items | length' "$profile" 2>/dev/null || printf 0)"
      for ((ssh_profile_index = 0; ssh_profile_index < count; ssh_profile_index++)); do
        ssh_profile_role="$(jq -r ".ssh.items[$ssh_profile_index].role // \"\"" "$profile")"
        ssh_profile_item_id="$(jq -r ".ssh.items[$ssh_profile_index].item_id // \"\"" "$profile")"
        ssh_profile_item_ref="$(jq -r ".ssh.items[$ssh_profile_index].item_ref // \"\"" "$profile")"
        if [[ -z "$ssh_profile_item_id" && -z "$ssh_profile_item_ref" ]]; then
          printf '[BLOCKED] SSH profile item_id/item_ref is not configured for role=%s\n' "$ssh_profile_role"
          need_vault_refs=true
          status=1
        fi
      done
    fi

    if is_authinfo_unlocked; then
      if git_crypt_filter_intact; then
        printf '[OK] authinfo working copy is unlocked and git-crypt filters are intact (contents not displayed)\n'
      else
        printf '[BLOCKED] authinfo is unlocked but git-crypt filter attributes are missing\n'
        status=1
      fi
    elif [[ -e "$REPO_DIR/common/authinfo/.authinfo" ]]; then
      printf '[BLOCKED] authinfo is missing, unreadable, or still locked\n'
      status=1
    else
      printf '[BLOCKED] authinfo file is missing\n'
      status=1
    fi

    if [[ "$doctor_ssh_mode" == desktop ]]; then
      doctor_profile_socket="$(profile_public_value '.ssh.socket // ""')"
      if [[ "$doctor_profile_socket" == unavailable || "$doctor_profile_socket" == invalid ]]; then
        doctor_profile_socket=''
      fi
      if doctor_detected_socket="$(detect_desktop_ssh_socket "$doctor_profile_socket")"; then
        printf '[OK] Bitwarden desktop SSH agent socket detected: %s\n' "$doctor_detected_socket"
      else
        printf '[MANUAL] Bitwarden desktop SSH agent socket not detected; open Bitwarden Desktop and enable Settings -> SSH Agent\n'
        need_desktop_agent=true
      fi
    fi
  fi

  if [[ "$credentials_only" != true ]]; then
    local -a doctor_args=(--doctor)
    [[ -z "$components" ]] || doctor_args+=(--only "$components")
    case "$platform" in
      omarchy)
        printf '\n--- Selected Dotfile Component Runtimes (optional unless selected; use --components to scope) ---\n'
        if ! bash "$REPO_DIR/omarchy/install.sh" "${doctor_args[@]}"; then
          status=1
        fi
        ;;
      macos)
        printf '\n--- Selected Dotfile Component Runtimes (optional unless selected; use --components to scope) ---\n'
        if ! bash "$REPO_DIR/macos/install.sh" "${doctor_args[@]}"; then
          status=1
        fi
        ;;
    esac
  fi

  printf '\n--- Next Steps & Resume ---\n'
  if [[ "$platform" == omarchy && ("${#missing_omarchy_pkgs[@]}" -gt 0 || "${#missing_omarchy_aur_pkgs[@]}" -gt 0) ]]; then
    printf '%d. Install missing minimal bootstrap packages (administrator approval):\n' "$step_num"
    if [[ "${#missing_omarchy_pkgs[@]}" -gt 0 ]]; then
      printf '     sudo pacman -S --needed'
      printf ' %s' "${missing_omarchy_pkgs[@]}"
      printf '\n'
    fi
    if [[ "${#missing_omarchy_aur_pkgs[@]}" -gt 0 ]]; then
      printf '     yay -S --needed'
      printf ' %s' "${missing_omarchy_aur_pkgs[@]}"
      printf '  # avoids extra/bitwarden-cli nodejs-lts-jod conflict on Omarchy (or use official bw binary from https://bitwarden.com/download/)\n'
    fi
    step_num=$((step_num + 1))
  elif [[ "$platform" == macos ]]; then
    if [[ "$missing_brew" == true ]]; then
      printf '%d. Install Homebrew from https://brew.sh/ (see docs/bootstrap.md)\n' "$step_num"
      step_num=$((step_num + 1))
    fi
    if [[ "${#missing_macos_formulae[@]}" -gt 0 || "$missing_bw_cask" == true ]]; then
      printf '%d. Install missing minimal bootstrap packages:\n' "$step_num"
      if [[ "${#missing_macos_formulae[@]}" -gt 0 ]]; then
        printf '     brew install'
        printf ' %s' "${missing_macos_formulae[@]}"
        printf '\n'
      fi
      if [[ "$missing_bw_cask" == true ]]; then
        printf '     brew install --cask bitwarden\n'
      fi
      step_num=$((step_num + 1))
    fi
  elif [[ "$platform" == nixos && "${#missing_nixos_pkgs[@]}" -gt 0 ]]; then
    printf '%d. Enter an ephemeral shell for missing bootstrap CLI tools (persistent packages belong in nixos/home/eduardo/default.nix):\n' "$step_num"
    printf '     nix shell'
    printf ' %s' "${missing_nixos_pkgs[@]}"
    printf '\n'
    step_num=$((step_num + 1))
  fi

  if [[ "$need_desktop_agent" == true ]]; then
    printf '%d. Open Bitwarden Desktop, sign in (with MFA), and enable Settings -> SSH Agent.\n' "$step_num"
    step_num=$((step_num + 1))
  fi

  if [[ "$need_vault_refs" == true ]]; then
    printf '%d. Populate non-secret Vault item references (UUIDs recommended):\n' "$step_num"
    printf '     ./bootstrap.sh --list-vault-items\n'
    printf '     ./bootstrap.sh --set-vault-ref gpg=<GPG-ITEM-UUID> --set-vault-ref ssh.github=<SSH-ITEM-UUID>\n'
    step_num=$((step_num + 1))
  fi

  printf '%d. Resume bootstrap:\n' "$step_num"
  printf '     %s\n' "$(build_resume_command)"
  printf '[INFO] Full per-platform matrix: %s/docs/bootstrap.md\n' "$REPO_DIR"
  printf '[INFO] Vault session is not queried or changed by --doctor\n'
  printf '[INFO] Network SSH checks are opt-in; rerun with --ssh-check only after host-key trust is established\n'
  return "$status"
}

print_readonly_plan() {
  local -a args=()
  print_target
  printf '[PLAN] No directories, files, credentials, packages, downloads, services, vault state, or keyrings will change\n'

  if [[ -r "$profile" ]] && command -v jq >/dev/null 2>&1; then
    printf '[PLAN] GPG primary fingerprint: %s\n' "$(profile_public_value '.gpg.fingerprint // ""')"
    jq -r '.ssh.items[]? | "[PLAN] SSH role=\(.role // "unset") host=\(.host // "unset") type=\(.type // "auto") expected=\(.expected_fingerprint // "")"' "$profile" 2>/dev/null || true
  fi

  if [[ "$credentials_only" == true ]]; then
    printf '[PLAN] Skipping dotfiles installer (--credentials-only)\n'
  else
    case "$platform" in
      omarchy)
        printf '[PLAN] Export DOTFILES_DIR=%s via %s/dotfiles/env.sh and %s/environment.d/50-dotfiles-dir.conf\n' \
          "$REPO_DIR" "${XDG_CONFIG_HOME:-$HOME/.config}" "${XDG_CONFIG_HOME:-$HOME/.config}"
        printf '[PLAN] Omarchy installer would receive --dry-run\n'
        args=(--dry-run)
        [[ -z "$components" ]] || args+=(--only "$components")
        bash "$REPO_DIR/omarchy/install.sh" "${args[@]}"
        ;;
      macos)
        printf '[PLAN] Export DOTFILES_DIR=%s via %s/dotfiles/env.sh\n' \
          "$REPO_DIR" "${XDG_CONFIG_HOME:-$HOME/.config}"
        printf '[PLAN] macOS installer would receive --dry-run\n'
        args=(--dry-run)
        [[ -z "$components" ]] || args+=(--only "$components")
        bash "$REPO_DIR/macos/install.sh" "${args[@]}"
        ;;
      nixos)
        if [[ "$apply_nixos" == true ]]; then
          printf '[PLAN] No NixOS switch; explicit confirmation is required in apply mode\n'
        else
          printf '[PLAN] NixOS prepare/check would run: cd %s/nixos && make check\n' "$REPO_DIR"
        fi
        ;;
    esac
  fi

  if [[ "$ssh_check" == true ]]; then
    printf '[PLAN] SSH network check is opt-in and would be skipped in read-only mode\n'
  fi
}

start_credential_temp() {
  require_cmd mktemp
  umask 077
  credential_temp="$(mktemp -d "${TMPDIR:-/tmp}/dotfiles-bootstrap.XXXXXXXX")"
  cleanup_paths+=("$credential_temp")
  chmod 700 -- "$credential_temp"
}

bw_status_state() {
  local status_json="$1"
  if command -v jq >/dev/null 2>&1; then
    jq -r '.status // "unknown"' <<<"$status_json" 2>/dev/null || printf unknown
  else
    if [[ "$status_json" == *'"status":"unlocked"'* ]]; then
      printf unlocked
    elif [[ "$status_json" == *'"status":"locked"'* ]]; then
      printf locked
    elif [[ "$status_json" == *'"status":"unauthenticated"'* ]]; then
      printf unauthenticated
    else
      printf unknown
    fi
  fi
}

list_vault_items() {
  require_cmd bw
  require_cmd jq
  setup_bitwarden_session
  local items
  if ! items="$(bw list items 2>/dev/null)"; then
    fail 'Could not list Bitwarden items; resume after vault access is available'
  fi
  jq -r '.[] | [.id // "", (.name // ""), (.type // 0)] | @tsv' <<<"$items"
}

set_vault_profile_refs() {
  local assignment key ref role temp is_uuid target_profile source_profile target_dir
  [[ -n "${vault_ref_assignments[*]}" ]] || fail 'No Vault references were supplied'
  if [[ "$profile_explicit" == true ]]; then
    target_profile="$profile"
    source_profile="$profile"
  else
    # Store local Vault refs outside the Git checkout so git-crypt unlock
    # never fails with "Working directory not clean."
    target_profile="$(local_profile_path)"
    if [[ -r "$target_profile" ]]; then
      source_profile="$target_profile"
    else
      source_profile="$DEFAULT_PROFILE"
    fi
  fi
  target_dir="$(dirname "$target_profile")"
  mkdir -p -- "$target_dir"
  [[ -r "$source_profile" ]] || fail "Credential profile is missing or unreadable: $source_profile"
  temp="$(mktemp "${target_profile}.tmp.XXXXXXXX")"
  cleanup_paths+=("$temp")
  cp -- "$source_profile" "$temp"

  for assignment in "${vault_ref_assignments[@]}"; do
    [[ "$assignment" == *=* ]] || fail "Invalid --set-vault-ref: use KEY=VALUE, got $assignment"
    key="${assignment%%=*}"
    ref="${assignment#*=}"
    [[ -n "$key" && -n "$ref" ]] || fail 'Vault reference key and value must be non-empty'
    if [[ "$ref" =~ ^[0-9a-fA-F]{40}$ ]]; then
      fail "Value for $key looks like a 40-char GPG fingerprint ($ref); pass the Bitwarden item UUID or exact item name from --list-vault-items instead"
    fi
    is_uuid=false
    if [[ "$ref" =~ ^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$ ]]; then
      is_uuid=true
    fi
    if [[ "$key" == gpg ]]; then
      if [[ "$is_uuid" == true ]]; then
        jq --arg id "$ref" '.gpg.item_id=$id | .gpg.item_ref=""' "$temp" >"$temp.next"
      else
        jq --arg ref "$ref" '.gpg.item_id="" | .gpg.item_ref=$ref' "$temp" >"$temp.next"
      fi
    elif [[ "$key" == ssh.* ]]; then
      role="${key#ssh.}"
      [[ -n "$role" ]] || fail 'SSH Vault reference role is missing'
      if [[ "$is_uuid" == true ]]; then
        jq --arg role "$role" --arg id "$ref" '
          if ([.ssh.items[]? | select(.role == $role)] | length) == 1
          then (.ssh.items[] | select(.role == $role)).item_id=$id |
               (.ssh.items[] | select(.role == $role)).item_ref=""
          else empty
          end
        ' "$temp" >"$temp.next"
      else
        jq --arg role "$role" --arg ref "$ref" '
          if ([.ssh.items[]? | select(.role == $role)] | length) == 1
          then (.ssh.items[] | select(.role == $role)).item_id="" |
               (.ssh.items[] | select(.role == $role)).item_ref=$ref
          else empty
          end
        ' "$temp" >"$temp.next"
      fi
      if ! jq -e --arg role "$role" '[.ssh.items[]? | select(.role == $role)] | length == 1' "$temp.next" >/dev/null 2>&1; then
        rm -f -- "$temp.next"
        fail "Unknown SSH profile role: $role"
      fi
    else
      rm -f -- "$temp.next"
      fail "Unknown Vault reference key: $key"
    fi
    mv -- "$temp.next" "$temp"
  done

  chmod 644 -- "$temp"
  mv -- "$temp" "$target_profile"
  printf '[OK] Updated public Vault item references in %s\n' "$target_profile"
}

setup_bitwarden_session() {
  require_cmd bw
  local status_output status_state session
  if ! status_output="$(bw status 2>/dev/null)"; then
    fail 'Bitwarden CLI status check failed; verify CLI installation and network access'
  fi
  status_state="$(bw_status_state "$status_output")"

  case "$status_state" in
    unlocked)
      [[ -n "${BW_SESSION:-}" ]] || fail 'Bitwarden reports unlocked but no BW_SESSION is available; unlock or re-authenticate interactively'
      printf '[OK] Using the caller-owned unlocked Bitwarden session\n'
      ;;
    locked)
      printf '[INFO] Bitwarden vault is locked; opening interactive unlock flow\n'
      if ! session="$(bw unlock --raw)"; then
        fail 'Bitwarden unlock failed or was cancelled'
      fi
      [[ -n "$session" ]] || fail 'Bitwarden unlock returned an empty session'
      export BW_SESSION="$session"
      owned_bw_session=true
      if ! status_output="$(bw status 2>/dev/null)"; then
        fail 'Bitwarden session could not be verified after unlock'
      fi
      [[ "$(bw_status_state "$status_output")" == unlocked ]] || fail 'Bitwarden vault is not unlocked after interactive unlock'
      printf '[OK] Bitwarden session unlocked for this bootstrap process\n'
      ;;
    unauthenticated)
      printf '[INFO] Bitwarden account is not authenticated; opening interactive login flow\n'
      if ! session="$(bw login --raw)"; then
        fail 'Bitwarden login failed or was cancelled'
      fi
      [[ -n "$session" ]] || fail 'Bitwarden login returned an empty session'
      export BW_SESSION="$session"
      owned_bw_session=true
      printf '[OK] Bitwarden account authenticated for this bootstrap process\n'
      ;;
    *) fail 'Could not determine a supported Bitwarden status (locked, unlocked, or unauthenticated)' ;;
  esac

  if ! bw sync >/dev/null 2>&1; then
    fail 'Could not synchronize the Bitwarden vault; resume after network/vault access is available'
  fi
  printf '[OK] Bitwarden vault synchronized\n'
}

resolve_vault_item() {
  local item_id="$1" item_ref="$2" output_file="$3"
  local response exact_matches matches

  if [[ -n "$item_id" ]]; then
    if ! bw get item "$item_id" >"$output_file" 2>/dev/null; then
      fail 'Could not resolve the vault item referenced by item_id'
    fi
  elif [[ -n "$item_ref" ]]; then
    if ! response="$(bw list items --search "$item_ref" 2>/dev/null)"; then
      fail 'Could not search for the vault item referenced by item_ref'
    fi
    exact_matches="$(jq -r --arg ref "$item_ref" '[.[]? | select(.name == $ref)] | length' <<<"$response")" || exact_matches=0
    if [[ "$exact_matches" != 1 ]]; then
      fail "Vault item reference is ambiguous or missing: item_ref=$item_ref (exact matches=$exact_matches)"
    fi
    matches="$(jq -r --arg ref "$item_ref" '.[]? | select(.name == $ref) | .id' <<<"$response")"
    if [[ -z "$matches" || "$matches" == *$'\n'* ]]; then
      fail "Vault item reference is ambiguous or missing: item_ref=$item_ref"
    fi
    if ! bw get item "$matches" >"$output_file" 2>/dev/null; then
      fail 'Could not retrieve the exactly matched vault item'
    fi
  else
    fail 'Credential profile entry is missing both item_id and item_ref'
  fi

  jq -e '.id and (.type | type == "number")' "$output_file" >/dev/null 2>&1 ||
    fail 'Vault item response is missing an id/type; unsupported or malformed item'
}

capture_jq_raw() {
  local item_file="$1" query="$2" output_name="$3"
  local captured sentinel=$'\034'
  captured="$(
    jq -r "$query" "$item_file"
    printf '%s' "$sentinel"
  )"
  captured="${captured%"$sentinel"}"
  printf -v "$output_name" '%s' "$captured"
}

item_field_value() {
  local item_file="$1" field_name="$2" output_name="$3"
  local value sentinel=$'\034'
  value="$(
    jq -r --arg name "$field_name" '[.fields[]? | select(.name == $name) | .value // empty] | first // ""' "$item_file"
    printf '%s' "$sentinel"
  )"
  value="${value%"$sentinel"}"
  printf -v "$output_name" '%s' "$value"
}

normalize_fingerprint() {
  printf '%s' "$1" | tr '[:lower:]' '[:upper:]' | tr -d ' :\n-' | sed 's/^SHA256//; s/^MD5//; s/^PGP//'
}

extract_gpg_primary_fingerprint() {
  local key_file="$1" output
  if ! output="$(gpg --batch --with-colons --import-options show-only --dry-run --import "$key_file" 2>/dev/null)"; then
    return 1
  fi
  awk -F: '/^(pub|sec):/ {want=1; next} want && /^fpr:/ {print $10; exit}' <<<"$output"
}

write_secret_file() {
  local target="$1" content="$2"
  umask 077
  printf '%s' "$content" >"$target"
  chmod 600 -- "$target"
}

normalize_gnupg_home() {
  local requested="${GNUPGHOME:-$HOME/.gnupg}"
  if [[ "$requested" != /* ]]; then
    requested="$PWD/$requested"
  fi
  printf '%s\n' "$(portable_normalize_path "$requested")"
}

snapshot_partial_ssh_state() {
  local ssh_dir config_file env_file systemd_env_file known_hosts_file config_home shell_name
  ssh_state_snapshotted=true
  ssh_dir="$(normalize_ssh_dir)"
  config_file="$ssh_dir/config"
  config_home="${XDG_CONFIG_HOME:-$HOME/.config}"
  [[ "$config_home" != /* ]] && config_home="$PWD/$config_home"
  config_home="$(portable_normalize_path "$config_home")"
  env_file="$config_home/dotfiles/ssh-agent.env"
  systemd_env_file="$config_home/environment.d/60-bitwarden-ssh-agent.conf"
  known_hosts_file="$ssh_dir/known_hosts"

  ssh_config_snapshot="$credential_temp/ssh-config.original"
  ssh_env_snapshot="$credential_temp/ssh-env.original"
  ssh_systemd_env_snapshot="$credential_temp/ssh-systemd-env.original"
  ssh_known_hosts_snapshot="$credential_temp/ssh-known-hosts.original"
  ssh_shell_snapshot="$credential_temp/ssh-shell.original"
  shell_name="$(basename "${SHELL:-}")"
  case "$shell_name" in
    bash) ssh_shell_file="$HOME/.bashrc" ;;
    zsh) ssh_shell_file="$HOME/.zshrc" ;;
  esac
  if [[ -n "$ssh_shell_file" && -f "$ssh_shell_file" ]]; then
    ssh_shell_was_present=true
    cp -- "$ssh_shell_file" "$ssh_shell_snapshot"
    chmod 600 -- "$ssh_shell_snapshot"
  fi
  if [[ -f "$config_file" ]]; then
    ssh_config_was_present=true
    cp -- "$config_file" "$ssh_config_snapshot"
    chmod 600 -- "$ssh_config_snapshot"
  fi
  if [[ -f "$env_file" ]]; then
    ssh_env_was_present=true
    cp -- "$env_file" "$ssh_env_snapshot"
    chmod 600 -- "$ssh_env_snapshot"
  fi
  if [[ -f "$systemd_env_file" ]]; then
    ssh_systemd_env_was_present=true
    cp -- "$systemd_env_file" "$ssh_systemd_env_snapshot"
    chmod 600 -- "$ssh_systemd_env_snapshot"
  fi
  if [[ -f "$known_hosts_file" ]]; then
    ssh_known_hosts_was_present=true
    cp -- "$known_hosts_file" "$ssh_known_hosts_snapshot"
    chmod 600 -- "$ssh_known_hosts_snapshot"
  fi
}

setup_gpg() {
  local item_id item_ref fingerprint item_file item_type
  local field_private field_public field_passphrase
  local private_key public_key passphrase
  local private_file public_file passphrase_file
  local private_primary public_primary actual_primary
  local temp_gnupg plain_file cipher_file dec_file gnupg_home

  require_cmd gpg
  require_cmd git
  require_cmd git-crypt

  item_id="$(jq -r '.gpg.item_id // ""' "$profile")"
  item_ref="$(jq -r '.gpg.item_ref // ""' "$profile")"
  fingerprint="$(jq -r '.gpg.fingerprint // ""' "$profile")"
  [[ -n "$fingerprint" ]] || fail 'Credential profile gpg.fingerprint is required'
  fingerprint="$(normalize_fingerprint "$fingerprint")"

  if [[ "$(jq -r --arg fp "$fingerprint" '[.gpg.authorized_fingerprints[]? | gsub("[ :\\n-]"; "") | ascii_upcase] | index($fp)' "$profile")" == null ]]; then
    fail 'GPG fingerprint is not in profile authorized_fingerprints'
  fi

  item_file="$credential_temp/gpg-item.json"
  resolve_vault_item "$item_id" "$item_ref" "$item_file"
  item_type="$(jq -r '.type' "$item_file")"
  [[ "$item_type" == 2 ]] || fail 'GPG credential item must be a Bitwarden Secure Note (type 2)'

  field_private="$(jq -r '.gpg.fields.private_key // "Private key"' "$profile")"
  field_public="$(jq -r '.gpg.fields.public_key // "Public key"' "$profile")"
  field_passphrase="$(jq -r '.gpg.fields.passphrase // "Passphrase"' "$profile")"
  item_field_value "$item_file" "$field_private" private_key
  item_field_value "$item_file" "$field_public" public_key
  item_field_value "$item_file" "$field_passphrase" passphrase
  [[ -n "$private_key" ]] || fail 'GPG Secure Note is missing the configured Private key field'
  [[ -n "$public_key" ]] || fail 'GPG Secure Note is missing the configured Public key field'
  [[ -n "$passphrase" ]] || fail 'GPG Secure Note is missing the configured Passphrase field'

  private_file="$credential_temp/gpg-private.asc"
  public_file="$credential_temp/gpg-public.asc"
  passphrase_file="$credential_temp/gpg-passphrase"
  write_secret_file "$private_file" "$private_key"
  write_secret_file "$public_file" "$public_key"
  write_secret_file "$passphrase_file" "$passphrase"

  private_primary="$(extract_gpg_primary_fingerprint "$private_file")" ||
    fail 'The GPG Private key field is not a parseable OpenPGP private key'
  public_primary="$(extract_gpg_primary_fingerprint "$public_file")" ||
    fail 'The GPG Public key field is not a parseable OpenPGP public key'
  private_primary="$(normalize_fingerprint "$private_primary")"
  public_primary="$(normalize_fingerprint "$public_primary")"
  [[ -n "$private_primary" && "$private_primary" == "$public_primary" ]] ||
    fail 'GPG public and private key fields do not identify the same primary key'
  [[ "$private_primary" == "$fingerprint" ]] ||
    fail "GPG primary fingerprint mismatch: restored key ($private_primary) does not match the profile ($fingerprint)"

  local gitcrypt_recipient_found=false gitcrypt_key recipient
  for gitcrypt_key in "$REPO_DIR"/.git-crypt/keys/default/*/*.gpg; do
    [[ -f "$gitcrypt_key" ]] || continue
    recipient="$(basename "$gitcrypt_key" .gpg)"
    recipient="$(normalize_fingerprint "$recipient")"
    [[ "$recipient" == "$private_primary" || "$recipient" == "${private_primary: -16}" ]] || continue
    gitcrypt_recipient_found=true
    break
  done
  [[ "$gitcrypt_recipient_found" == true ]] ||
    fail 'GPG key fingerprint is not an authorized git-crypt recipient in this checkout'

  temp_gnupg="$credential_temp/gnupg"
  temp_gpg_homedir="$temp_gnupg"
  mkdir -p -- "$temp_gnupg"
  chmod 700 -- "$temp_gnupg"
  if ! gpg --batch --homedir "$temp_gnupg" --import "$public_file" >/dev/null 2>&1; then
    fail 'Could not import the GPG public key into isolated verification keyring'
  fi
  if ! gpg --batch --homedir "$temp_gnupg" --import "$private_file" >/dev/null 2>&1; then
    fail 'Could not import the GPG private key into isolated verification keyring'
  fi

  plain_file="$credential_temp/gpg-smoke.txt"
  cipher_file="$credential_temp/gpg-smoke.asc"
  dec_file="$credential_temp/gpg-smoke.dec"
  printf 'dotfiles-bootstrap-gpg-passphrase-verification\n' >"$plain_file"
  chmod 600 -- "$plain_file"
  if ! gpg --batch --yes --homedir "$temp_gnupg" --trust-model always \
    --recipient "$private_primary" --armor --output "$cipher_file" --encrypt "$plain_file" >/dev/null 2>&1; then
    fail 'Could not encrypt verification data with the restored GPG key'
  fi
  if ! gpg --batch --yes --homedir "$temp_gnupg" --pinentry-mode loopback --passphrase-fd 3 \
    --output "$dec_file" --decrypt "$cipher_file" 3<"$passphrase_file" >/dev/null 2>&1; then
    fail 'GPG passphrase verification failed'
  fi
  cmp -s -- "$plain_file" "$dec_file" || fail 'GPG passphrase verification produced mismatched plaintext'

  gnupg_home="$(normalize_gnupg_home)"
  export GNUPGHOME="$gnupg_home"
  gpg_key_homedir="$gnupg_home"
  gpg_key_fingerprint="$private_primary"
  if gpg --batch --homedir "$gnupg_home" --with-colons --list-secret-keys "$private_primary" >/dev/null 2>&1; then
    gpg_key_secret_was_present=true
  else
    gpg_key_secret_was_present=false
  fi
  if gpg --batch --homedir "$gnupg_home" --with-colons --list-keys "$private_primary" >/dev/null 2>&1; then
    gpg_key_public_was_present=true
  else
    gpg_key_public_was_present=false
  fi
  gpg_key_rollback=true
  mkdir -p -- "$gnupg_home"
  chmod 700 -- "$gnupg_home"
  if ! gpg --batch --homedir "$gnupg_home" --import "$public_file" >/dev/null 2>&1; then
    fail 'Could not import the GPG public key into the user keyring'
  fi
  if ! gpg --batch --homedir "$gnupg_home" --pinentry-mode loopback --passphrase-fd 3 \
    --import "$private_file" 3<"$passphrase_file" >/dev/null 2>&1; then
    fail 'Could not import the protected GPG private key into the user keyring'
  fi

  actual_primary="$(gpg --batch --homedir "$gnupg_home" --with-colons --list-secret-keys "$private_primary" 2>/dev/null |
    awk -F: '/^sec:/ {want=1; next} want && /^fpr:/ {print $10; exit}')"
  actual_primary="$(normalize_fingerprint "$actual_primary")"
  [[ -n "$actual_primary" && "$actual_primary" == "$private_primary" ]] ||
    fail 'Restored GPG secret key is not usable in the user keyring'

  if [[ "$gpg_smoke" == true ]]; then
    cipher_file="$credential_temp/gpg-smoke-real.asc"
    dec_file="$credential_temp/gpg-smoke-real.dec"
    if ! gpg --batch --yes --homedir "$gnupg_home" --trust-model always \
      --recipient "$private_primary" --armor --output "$cipher_file" --encrypt "$plain_file" >/dev/null 2>&1; then
      fail 'GPG encrypt smoke check failed'
    fi
    if ! gpg --batch --yes --homedir "$gnupg_home" --pinentry-mode loopback --passphrase-fd 3 \
      --output "$dec_file" --decrypt "$cipher_file" 3<"$passphrase_file" >/dev/null 2>&1; then
      fail 'GPG decrypt smoke check failed'
    fi
    cmp -s -- "$plain_file" "$dec_file" || fail 'GPG decrypt smoke check mismatch'

    local signature_file="$credential_temp/gpg-smoke.sig"
    if ! gpg --batch --yes --homedir "$gnupg_home" --armor --detach-sign --local-user "$private_primary" \
      --pinentry-mode loopback --passphrase-fd 3 --output "$signature_file" "$plain_file" 3<"$passphrase_file" >/dev/null 2>&1; then
      fail 'GPG sign smoke check failed'
    fi
    if ! gpg --batch --homedir "$gnupg_home" --verify "$signature_file" "$plain_file" >/dev/null 2>&1; then
      fail 'GPG verify smoke check failed'
    fi
  fi

  if is_authinfo_unlocked && git_crypt_filter_intact; then
    :
  else
    local gpg_tty_path=''
    if [[ -t 0 ]]; then
      gpg_tty_path="$(tty 2>/dev/null || true)"
    fi
    if ! (
      cd "$REPO_DIR"
      if [[ -n "$gpg_tty_path" ]]; then
        GPG_TTY="$gpg_tty_path" git-crypt unlock
      else
        git-crypt unlock
      fi
    ); then
      fail 'git-crypt unlock failed; verify gpg-agent/pinentry and that the restored key authorizes this repository'
    fi
    is_authinfo_unlocked || fail 'git-crypt unlock completed but common/authinfo/.authinfo is still unreadable or locked'
    git_crypt_filter_intact || fail 'git-crypt unlock succeeded but git-crypt filter attributes are missing for common/authinfo/.authinfo'
    gitcrypt_unlocked_by_bootstrap=true
  fi
  printf '[OK] GPG key and git-crypt authinfo verified without displaying credentials\n'
}

normalize_ssh_fingerprint() {
  local value="$1"
  case "$value" in
    SHA256:*)
      printf '%s' "$value"
      ;;
    MD5:*)
      printf 'MD5:%s' "$(printf '%s' "${value#MD5:}" | tr '[:upper:]' '[:lower:]' | tr -d ' :\n-')"
      ;;
    *)
      printf '%s' "$value"
      ;;
  esac
}

ssh_public_fingerprint() {
  local public_file="$1"
  ssh-keygen -E sha256 -lf "$public_file" 2>/dev/null | awk 'NF >= 2 {print $2; exit}'
}

validate_ssh_public_key() {
  local public_file="$1" expected="$2" actual
  require_cmd ssh-keygen
  actual="$(ssh_public_fingerprint "$public_file")"
  [[ -n "$actual" ]] || fail 'SSH public key could not be parsed or fingerprinted'
  actual="$(normalize_ssh_fingerprint "$actual")"
  expected="$(normalize_ssh_fingerprint "$expected")"
  [[ -n "$expected" && "$actual" == "$expected" ]] ||
    fail "SSH public key fingerprint mismatch: restored key ($actual) does not match the profile ($expected)"
}

create_ssh_askpass() {
  local passphrase_file="$1" askpass_file="$2"
  cat >"$askpass_file" <<'SH'
#!/usr/bin/env bash
set -e
IFS= read -r passphrase <"$DOTFILES_SSH_PASSPHRASE_FILE"
printf '%s\n' "$passphrase"
SH
  chmod 700 -- "$askpass_file"
  export DOTFILES_SSH_PASSPHRASE_FILE="$passphrase_file"
}

derive_ssh_public() {
  local private_file="$1" public_file="$2" passphrase_file="$3" askpass_file="$4"
  create_ssh_askpass "$passphrase_file" "$askpass_file"
  if ! env DISPLAY=dotfiles-bootstrap SSH_ASKPASS_REQUIRE=force SSH_ASKPASS="$askpass_file" \
    ssh-keygen -y -f "$private_file" >"$public_file" 2>/dev/null; then
    rm -f -- "$public_file"
    return 1
  fi
  [[ -s "$public_file" ]] || return 1
}

shell_quote() {
  local value="$1"
  value="${value//\\/\\\\}"
  value="${value//\"/\\\"}"
  value="${value//\$/\\\$}"
  value="${value//\`/\\\`}"
  printf '"%s"' "$value"
}

normalize_ssh_dir() {
  local requested="${DOTFILES_SSH_DIR:-$HOME/.ssh}"
  if [[ "$requested" != /* ]]; then
    requested="$PWD/$requested"
  fi
  printf '%s\n' "$(portable_normalize_path "$requested")"
}

verify_trusted_host_key() {
  local host="$1" ssh_dir="$2" item_index="$3" keyscan_file known_hosts_file line actual_fingerprint
  local count index fingerprint matched=false existing_hosts_file

  require_cmd ssh-keygen
  count="$(jq -r ".ssh.items[$item_index].host_key_fingerprints | length" "$profile")"
  [[ "$count" -gt 0 ]] || fail "SSH profile item $host has no trusted host_key_fingerprints"

  known_hosts_file="$ssh_dir/known_hosts"
  if [[ -f "$known_hosts_file" && ! -L "$known_hosts_file" ]]; then
    existing_hosts_file="$credential_temp/host-$item_index.existing"
    if ssh-keygen -F "$host" -f "$known_hosts_file" >"$existing_hosts_file" 2>/dev/null && [[ -s "$existing_hosts_file" ]]; then
      while IFS= read -r line; do
        [[ -n "$line" && "$line" != '#'* ]] || continue
        printf '%s\n' "$line" >"$credential_temp/host-$item_index-one.pub"
        actual_fingerprint="$(ssh-keygen -E sha256 -lf "$credential_temp/host-$item_index-one.pub" 2>/dev/null | awk 'NF >= 2 {print $2; exit}' || true)"
        [[ -n "$actual_fingerprint" ]] || continue
        for ((index = 0; index < count; index++)); do
          fingerprint="$(jq -r ".ssh.items[$item_index].host_key_fingerprints[$index]" "$profile")"
          if [[ "$actual_fingerprint" == "$fingerprint" ]]; then
            return 0
          fi
        done
      done <"$existing_hosts_file"
    fi
  fi

  require_cmd ssh-keyscan
  keyscan_file="$credential_temp/host-$item_index.keyscan"
  mkdir -p -- "$ssh_dir"
  chmod 700 -- "$ssh_dir"
  if ! ssh-keyscan -T 10 -t rsa,ecdsa,ed25519 "$host" >"$keyscan_file" 2>/dev/null; then
    fail "Could not retrieve host keys for strict verification: $host"
  fi
  [[ -s "$keyscan_file" ]] || fail "Host-key scan returned no keys: $host"

  while IFS= read -r line; do
    [[ -n "$line" && "$line" != '#'* ]] || continue
    printf '%s\n' "$line" >"$credential_temp/host-$item_index-one.pub"
    actual_fingerprint="$(ssh-keygen -E sha256 -lf "$credential_temp/host-$item_index-one.pub" 2>/dev/null | awk 'NF >= 2 {print $2; exit}' || true)"
    [[ -n "$actual_fingerprint" ]] || continue
    for ((index = 0; index < count; index++)); do
      fingerprint="$(jq -r ".ssh.items[$item_index].host_key_fingerprints[$index]" "$profile")"
      [[ "$actual_fingerprint" == "$fingerprint" ]] || continue
      matched=true
      break
    done
  done <"$keyscan_file"

  [[ "$matched" == true ]] || fail "No SSH host key for $host matches the profile's trusted fingerprints"

  if [[ "$ssh_known_hosts_was_present" != true && -f "$known_hosts_file" ]]; then
    ssh_known_hosts_was_present=true
    cp -- "$known_hosts_file" "$ssh_known_hosts_snapshot"
    chmod 600 -- "$ssh_known_hosts_snapshot"
  elif [[ "$ssh_known_hosts_was_present" != true && ! -e "$known_hosts_file" ]]; then
    ssh_known_hosts_was_present=false
  fi

  if [[ -e "$known_hosts_file" || -L "$known_hosts_file" ]]; then
    [[ -f "$known_hosts_file" && ! -L "$known_hosts_file" ]] || fail "Refusing to replace unrelated known_hosts file: $known_hosts_file"
  fi

  # Append only keys that both the server presented and the profile trusted.
  local temp_known_hosts="$credential_temp/known_hosts-$item_index"
  if [[ -f "$known_hosts_file" ]]; then
    cat "$known_hosts_file" >"$temp_known_hosts"
  fi
  while IFS= read -r line; do
    [[ -n "$line" && "$line" != '#'* ]] || continue
    printf '%s\n' "$line" >"$credential_temp/host-$item_index-one.pub"
    actual_fingerprint="$(ssh-keygen -E sha256 -lf "$credential_temp/host-$item_index-one.pub" 2>/dev/null | awk 'NF >= 2 {print $2; exit}' || true)"
    [[ -n "$actual_fingerprint" ]] || continue
    for ((index = 0; index < count; index++)); do
      fingerprint="$(jq -r ".ssh.items[$item_index].host_key_fingerprints[$index]" "$profile")"
      if [[ "$actual_fingerprint" == "$fingerprint" ]]; then
        grep -Fqx "$line" "$temp_known_hosts" 2>/dev/null || printf '%s\n' "$line" >>"$temp_known_hosts"
        break
      fi
    done
  done <"$keyscan_file"

  chmod 600 -- "$temp_known_hosts"
  if [[ -f "$known_hosts_file" ]] && cmp -s -- "$known_hosts_file" "$temp_known_hosts"; then
    rm -f -- "$temp_known_hosts"
  else
    mv -- "$temp_known_hosts" "$known_hosts_file"
    chmod 600 -- "$known_hosts_file"
  fi
}

detect_desktop_ssh_socket() {
  local explicit="$1" candidate
  if [[ -n "$explicit" ]]; then
    if [[ "$explicit" != /* ]]; then
      explicit="$HOME/$explicit"
    fi
    explicit="$(portable_normalize_path "$explicit")"
    printf '%s\n' "$explicit"
    return 0
  fi

  for candidate in \
    "${BITWARDEN_SSH_AGENT_SOCKET:-}" \
    "${XDG_RUNTIME_DIR:+$XDG_RUNTIME_DIR/bitwarden-ssh-agent.sock}" \
    "${XDG_RUNTIME_DIR:+$XDG_RUNTIME_DIR/Bitwarden SSH Agent.socket}" \
    "$HOME/.bitwarden-ssh-agent.sock" \
    "$HOME/.var/app/com.bitwarden.desktop/data/.bitwarden-ssh-agent.sock" \
    "$HOME/snap/bitwarden/current/.bitwarden-ssh-agent.sock" \
    "$HOME/Library/Containers/com.bitwarden.desktop/Data/.bitwarden-ssh-agent.sock"; do
    [[ -n "$candidate" ]] || continue
    if [[ -S "$candidate" || -e "$candidate" ]]; then
      printf '%s\n' "$candidate"
      return 0
    fi
  done
  return 1
}

ensure_managed_systemd_env_file() {
  local env_file="$1" socket="$2" dir temp
  dir="$(dirname "$env_file")"
  mkdir -p -- "$dir"

  if [[ -e "$env_file" || -L "$env_file" ]]; then
    [[ -f "$env_file" && ! -L "$env_file" ]] || fail "Refusing to replace unrelated systemd environment.d file: $env_file"
  fi

  temp="$(mktemp "$dir/.60-bitwarden-ssh-agent.XXXXXXXX")"
  cleanup_paths+=("$temp")
  printf '# Managed by dotfiles bootstrap.sh (Bitwarden desktop SSH agent)\nSSH_AUTH_SOCK=%s\n' "$socket" >"$temp"
  chmod 644 -- "$temp"
  if [[ -f "$env_file" ]] && cmp -s -- "$env_file" "$temp"; then
    rm -f -- "$temp"
  else
    mv -- "$temp" "$env_file"
    chmod 644 -- "$env_file"
  fi
}

ensure_managed_env_file() {
  local env_file="$1" socket="$2" marker_start='# dotfiles-bootstrap:ssh-agent:start' marker_end='# dotfiles-bootstrap:ssh-agent:end'
  local dir temp quoted_socket
  dir="$(dirname "$env_file")"
  mkdir -p -- "$dir"
  chmod 700 -- "$dir"
  quoted_socket="$(shell_quote "$socket")"

  if [[ -e "$env_file" || -L "$env_file" ]]; then
    [[ -f "$env_file" && ! -L "$env_file" ]] || fail "Refusing to replace unrelated SSH env file: $env_file"
  fi

  temp="$(mktemp "$dir/.ssh-agent.env.XXXXXXXX")"
  cleanup_paths+=("$temp")
  if [[ -f "$env_file" ]] && grep -Fq "$marker_start" "$env_file"; then
    awk -v start="$marker_start" -v end="$marker_end" '
      $0 == start {skip=1; next}
      $0 == end {skip=0; next}
      !skip {print}
    ' "$env_file" >"$temp"
  elif [[ -f "$env_file" ]]; then
    cat "$env_file" >>"$temp"
  fi
  printf '%s\nexport SSH_AUTH_SOCK=%s\n%s\n' "$marker_start" "$quoted_socket" "$marker_end" >>"$temp"
  chmod 600 -- "$temp"
  if [[ -f "$env_file" ]] && cmp -s -- "$env_file" "$temp"; then
    rm -f -- "$temp"
  else
    mv -- "$temp" "$env_file"
    chmod 600 -- "$env_file"
  fi
}

ensure_managed_shell_source() {
  local env_file="$1" shell_name marker_start='# dotfiles-bootstrap:shell-source:start' marker_end='# dotfiles-bootstrap:shell-source:end'
  local shell_file temp
  shell_name="$(basename "${SHELL:-}")"
  case "$shell_name" in
    bash) shell_file="$HOME/.bashrc" ;;
    zsh) shell_file="$HOME/.zshrc" ;;
    *) return 0 ;;
  esac
  ssh_shell_file="$shell_file"

  if [[ -e "$shell_file" || -L "$shell_file" ]]; then
    [[ -f "$shell_file" && ! -L "$shell_file" ]] || fail "Refusing to replace unrelated shell startup file: $shell_file"
  else
    : >"$shell_file"
    chmod 600 -- "$shell_file"
  fi

  temp="$(mktemp "$HOME/.dotfiles-shell-source.XXXXXXXX")"
  cleanup_paths+=("$temp")
  if grep -Fq "$marker_start" "$shell_file"; then
    awk -v start="$marker_start" -v end="$marker_end" '
      $0 == start {skip=1; next}
      $0 == end {skip=0; next}
      !skip {print}
    ' "$shell_file" >"$temp"
  else
    cat "$shell_file" >"$temp"
  fi
  printf '%s\n[ -r %s ] && . %s\n%s\n' "$marker_start" "$(shell_quote "$env_file")" "$(shell_quote "$env_file")" "$marker_end" >>"$temp"
  chmod 600 -- "$temp"
  if cmp -s -- "$shell_file" "$temp"; then
    rm -f -- "$temp"
  else
    mv -- "$temp" "$shell_file"
    chmod 600 -- "$shell_file"
  fi
}

ensure_managed_ssh_block() {
  local ssh_dir="$1" host="$2" role="$3" user="$4" mode="$5" identity="$6" socket="$7"
  local config_file="$ssh_dir/config"
  local marker_start="# dotfiles-bootstrap:$role:start"
  local marker_end="# dotfiles-bootstrap:$role:end"
  local temp block identity_agent=""

  mkdir -p -- "$ssh_dir"
  chmod 700 -- "$ssh_dir"
  if [[ -e "$config_file" || -L "$config_file" ]]; then
    [[ -f "$config_file" && ! -L "$config_file" ]] || fail "Refusing to replace unrelated SSH config: $config_file"
  fi

  temp="$(mktemp "$ssh_dir/.config.XXXXXXXX")"
  cleanup_paths+=("$temp")
  if [[ -f "$config_file" ]] && grep -Fq "$marker_start" "$config_file"; then
    awk -v start="$marker_start" -v end="$marker_end" '
      $0 == start {skip=1; next}
      $0 == end {skip=0; next}
      !skip {print}
    ' "$config_file" >"$temp"
  elif [[ -f "$config_file" ]]; then
    cat "$config_file" >"$temp"
  fi

  if [[ "$mode" == desktop ]]; then
    identity_agent="  IdentityAgent $(shell_quote "$socket")\n"
  fi
  block="$(printf '%s\nHost %s\n  User %s\n  UserKnownHostsFile %s\n  GlobalKnownHostsFile /dev/null\n%s  IdentityFile %s\n  IdentitiesOnly yes\n  PasswordAuthentication no\n  KbdInteractiveAuthentication no\n  PubkeyAuthentication yes\n  StrictHostKeyChecking yes\n%s' \
    "$marker_start" "$host" "$user" "$(shell_quote "$ssh_dir/known_hosts")" "$identity_agent" "$(shell_quote "$identity")" "$marker_end")"
  printf '%b\n' "$block" >>"$temp"
  chmod 600 -- "$temp"
  if [[ -f "$config_file" ]] && cmp -s -- "$config_file" "$temp"; then
    rm -f -- "$temp"
  else
    mv -- "$temp" "$config_file"
    chmod 600 -- "$config_file"
  fi
}

ensure_restored_key_file() {
  local target="$1" content="$2" public_mode=${3:-600}
  local existing existing_public incoming_public sentinel=$'\034'
  while [[ "$content" == *$'\n' ]]; do
    content="${content%$'\n'}"
  done
  content+=$'\n'
  if [[ -e "$target" || -L "$target" ]]; then
    [[ -f "$target" && ! -L "$target" ]] || fail "Refusing to replace unrelated SSH key path: $target"
    existing="$(
      cat "$target"
      printf '%s' "$sentinel"
    )"
    existing="${existing%"$sentinel"}"
    while [[ "$existing" == *$'\n' ]]; do
      existing="${existing%$'\n'}"
    done
    existing+=$'\n'
    if [[ "$public_mode" == 644 && "$target" == *.pub ]]; then
      existing_public="$(
        printf '%s' "$existing" >"$credential_temp/existing-public.pub"
        ssh_public_fingerprint "$credential_temp/existing-public.pub"
      )"
      incoming_public="$(
        printf '%s' "$content" >"$credential_temp/incoming-public.pub"
        ssh_public_fingerprint "$credential_temp/incoming-public.pub"
      )"
      [[ -n "$existing_public" && "$existing_public" == "$incoming_public" ]] ||
        fail "Existing SSH public key conflicts with the vault key: $target"
    else
      [[ "$existing" == "$content" ]] || fail "Existing SSH key conflicts with the vault key: $target"
    fi
  else
    printf '%s' "$content" >"$target"
  fi
  chmod "$public_mode" -- "$target"
}

extract_native_or_field_value() {
  local item_file="$1" field_name="$2" kind="$3" output_name="$4"
  local value
  case "$kind" in
    private)
      capture_jq_raw "$item_file" '
        .login.sshKey.privateKey //
        .sshKey.privateKey //
        .login.privateKey //
        .data.privateKey //
        .privateKey //
        empty
      ' value
      ;;
    public)
      capture_jq_raw "$item_file" '
        .login.sshKey.publicKey //
        .sshKey.publicKey //
        .login.publicKey //
        .data.publicKey //
        .publicKey //
        empty
      ' value
      ;;
    passphrase)
      capture_jq_raw "$item_file" '
        .login.sshKey.passphrase //
        .sshKey.passphrase //
        .login.passphrase //
        .passphrase //
        empty
      ' value
      ;;
  esac
  if [[ -z "$value" && -n "$field_name" ]]; then
    local sentinel=$'\034'
    value="$(
      jq -r --arg name "$field_name" '[.fields[]? | select(.name == $name) | .value // empty] | first // ""' "$item_file"
      printf '%s' "$sentinel"
    )"
    value="${value%"$sentinel"}"
  fi
  printf -v "$output_name" '%s' "$value"
}

setup_ssh() {
  snapshot_partial_ssh_state
  local -a seen_hosts=()
  local profile_mode effective_mode item_count item index item_id item_ref item_type profile_type
  local role host user filename expected field_private field_public field_passphrase
  local item_file private_key public_key passphrase private_file public_file passphrase_file askpass_file
  local temp_private_file derived_fingerprint vault_fingerprint
  local ssh_dir socket config_home env_file desktop_socket

  require_cmd ssh
  require_cmd ssh-keygen

  profile_mode="$(jq -r '.ssh.mode // "desktop"' "$profile")"
  effective_mode="${ssh_mode:-$profile_mode}"
  [[ "$effective_mode" == desktop || "$effective_mode" == local ]] || fail 'Invalid effective SSH mode'

  item_count="$(jq -r '.ssh.items | length' "$profile")"
  [[ "$item_count" -gt 0 ]] || fail 'Credential profile has no SSH items'

  ssh_dir="$(normalize_ssh_dir)"
  desktop_socket=
  if [[ "$effective_mode" == desktop ]]; then
    desktop_socket="$(jq -r '.ssh.socket // ""' "$profile")"
    if ! desktop_socket="$(detect_desktop_ssh_socket "$desktop_socket")"; then
      fail 'Bitwarden desktop SSH agent socket was not found; enable the Bitwarden desktop SSH agent and approve the GUI authorization step'
    fi
  fi

  mkdir -p -- "$ssh_dir" || fail 'Could not prepare the SSH directory'
  chmod 700 -- "$ssh_dir"

  for ((index = 0; index < item_count; index++)); do
    role="$(jq -r ".ssh.items[$index].role // \"\"" "$profile")"
    host="$(jq -r ".ssh.items[$index].host // \"\"" "$profile")"
    user="$(jq -r ".ssh.items[$index].user // \"git\"" "$profile")"
    filename="$(jq -r ".ssh.items[$index].filename // \"id_ed25519_$role\"" "$profile")"
    expected="$(jq -r ".ssh.items[$index].expected_fingerprint // \"\"" "$profile")"
    item_id="$(jq -r ".ssh.items[$index].item_id // \"\"" "$profile")"
    item_ref="$(jq -r ".ssh.items[$index].item_ref // \"\"" "$profile")"
    profile_type="$(jq -r ".ssh.items[$index].type // \"auto\"" "$profile")"
    field_private="$(jq -r ".ssh.items[$index].fields.private_key // \"Private key\"" "$profile")"
    field_public="$(jq -r ".ssh.items[$index].fields.public_key // \"Public key\"" "$profile")"
    field_passphrase="$(jq -r ".ssh.items[$index].fields.passphrase // \"Passphrase\"" "$profile")"

    [[ -n "$role" && -n "$host" && -n "$expected" ]] || fail 'SSH profile item is missing role, host, or expected_fingerprint'
    [[ "$user" =~ ^[A-Za-z0-9._-]+$ ]] || fail "SSH profile item $role has an invalid user"
    [[ "$filename" =~ ^[A-Za-z0-9._-]+$ ]] || fail "Unsafe SSH key filename: $filename"
    for seen_host in "${seen_hosts[@]}"; do
      [[ "$seen_host" != "$host" ]] || fail "Duplicate SSH profile host: $host"
    done
    seen_hosts+=("$host")

    verify_trusted_host_key "$host" "$ssh_dir" "$index"

    item_file="$credential_temp/ssh-item-$index.json"
    resolve_vault_item "$item_id" "$item_ref" "$item_file"
    item_type="$(jq -r '.type' "$item_file")"
    case "$profile_type" in
      auto)
        [[ "$item_type" == 1 || "$item_type" == 2 || "$item_type" == 5 ]] || fail "Unsupported Bitwarden SSH item type $item_type for $role"
        ;;
      native | ssh-native | login)
        [[ "$item_type" == 1 || "$item_type" == 5 ]] || fail "SSH profile $role requires a native Login or SSH item"
        ;;
      secure-note | ssh-backup | encrypted-note)
        [[ "$item_type" == 2 ]] || fail "SSH profile $role requires an encrypted Secure Note backup"
        ;;
      *) fail "Unsupported SSH profile type $profile_type for $role" ;;
    esac

    extract_native_or_field_value "$item_file" "$field_private" private private_key
    extract_native_or_field_value "$item_file" "$field_public" public public_key
    extract_native_or_field_value "$item_file" "$field_passphrase" passphrase passphrase

    if [[ "$profile_type" == native || "$profile_type" == ssh-native || "$profile_type" == login ]] &&
      [[ -z "$private_key" && -z "$public_key" ]]; then
      fail "Native SSH item $role has neither usable private nor public key fields"
    fi

    passphrase_file="$credential_temp/ssh-passphrase-$index"
    askpass_file="$credential_temp/ssh-askpass-$index"
    write_secret_file "$passphrase_file" "${passphrase:-}"

    private_file="$ssh_dir/$filename"
    public_file="$private_file.pub"

    if [[ "$effective_mode" == desktop ]]; then
      [[ -n "$public_key" ]] || fail "Desktop SSH setup for $role requires a public key; it must not infer scope from the item name"
      printf '%s\n' "$public_key" >"$credential_temp/ssh-public-$index.pub"
      chmod 600 -- "$credential_temp/ssh-public-$index.pub"
      validate_ssh_public_key "$credential_temp/ssh-public-$index.pub" "$expected"
      ensure_restored_key_file "$public_file" "$public_key" 644
      ensure_managed_ssh_block "$ssh_dir" "$host" "$role" "$user" desktop "$public_file" "$desktop_socket"
    else
      [[ -n "$private_key" ]] || fail "Local SSH setup for $role requires a private key"
      private_file="$ssh_dir/$filename"
      public_file="$private_file.pub"

      temp_private_file="$credential_temp/ssh-private-$index"
      ensure_restored_key_file "$temp_private_file" "$private_key" 600
      if ! derive_ssh_public "$temp_private_file" "$credential_temp/ssh-public-$index.pub" "$passphrase_file" "$askpass_file"; then
        fail "Could not decrypt or derive the local SSH private key for $role; check the passphrase"
      fi

      validate_ssh_public_key "$credential_temp/ssh-public-$index.pub" "$expected"
      derived_fingerprint="$(ssh_public_fingerprint "$credential_temp/ssh-public-$index.pub")"
      if [[ -n "$public_key" ]]; then
        printf '%s\n' "$public_key" >"$credential_temp/ssh-vault-public-$index.pub"
        chmod 600 -- "$credential_temp/ssh-vault-public-$index.pub"
        vault_fingerprint="$(ssh_public_fingerprint "$credential_temp/ssh-vault-public-$index.pub")"
        [[ -n "$vault_fingerprint" && "$vault_fingerprint" == "$derived_fingerprint" ]] ||
          fail "Vault public key does not agree with the decrypted private key for $role"
      fi

      public_key="$(cat "$credential_temp/ssh-public-$index.pub")"
      ensure_restored_key_file "$private_file" "$private_key" 600
      ensure_restored_key_file "$public_file" "$public_key" 644
      ensure_managed_ssh_block "$ssh_dir" "$host" "$role" "$user" local "$private_file" ''

      # Local mode restores the protected private key only. It deliberately
      # never ssh-adds to a caller-owned agent or removes existing agent keys.
    fi
  done

  config_home="${XDG_CONFIG_HOME:-$HOME/.config}"
  if [[ "$config_home" != /* ]]; then
    config_home="$PWD/$config_home"
  fi
  config_home="$(portable_normalize_path "$config_home")"
  env_file="$config_home/dotfiles/ssh-agent.env"
  if [[ "$effective_mode" == desktop ]]; then
    ensure_managed_env_file "$env_file" "$desktop_socket"
    ensure_managed_shell_source "$env_file"
    if [[ "$platform" == omarchy ]]; then
      ensure_managed_systemd_env_file "$config_home/environment.d/60-bitwarden-ssh-agent.conf" "$desktop_socket"
    fi
  fi

  if [[ "$effective_mode" == desktop ]]; then
    printf '[OK] Bitwarden desktop SSH agent configured for %s item(s); source %s or restart the shell session\n' "$item_count" "$env_file"
  else
    printf '[OK] Local protected SSH key alternative configured for %s item(s); private files remain 0600\n' "$item_count"
  fi
}

run_isolated_ssh_check() {
  local count index role host filename expected item_id item_ref item_file item_type
  local ssh_dir config_home public_file private_file socket profile_socket isolated_config selected_host selected_role selected_user
  local derived_public passphrase_file askpass_file batch_mode identity_file smoke_private_file
  local status remote_command output_file

  require_cmd ssh
  require_cmd ssh-keygen

  count="$(jq -r '.ssh.items | length' "$profile")"
  [[ "$count" -gt 0 ]] || fail 'No SSH profile items are available for --ssh-check'
  ssh_dir="$(normalize_ssh_dir)"
  selected_host="$ssh_host"
  selected_role=
  selected_user=

  for ((index = 0; index < count; index++)); do
    role="$(jq -r ".ssh.items[$index].role // \"\"" "$profile")"
    host="$(jq -r ".ssh.items[$index].host // \"\"" "$profile")"
    if [[ -z "$selected_host" || "$selected_host" == "$host" || "$selected_host" == "$role" ]]; then
      if [[ -z "$selected_host" || "$selected_host" == "$host" || "$selected_host" == "$role" ]]; then
        selected_host="$host"
        selected_role="$role"
        selected_user="$(jq -r ".ssh.items[$index].user // \"git\"" "$profile")"
        expected="$(jq -r ".ssh.items[$index].expected_fingerprint // \"\"" "$profile")"
        filename="$(jq -r ".ssh.items[$index].filename // \"id_ed25519_$role\"" "$profile")"
        break
      fi
    fi
  done
  [[ -n "$selected_role" ]] || fail 'No SSH profile item matched --ssh-host'

  public_file="$ssh_dir/$filename.pub"
  private_file="$ssh_dir/$filename"

  profile_mode="$(jq -r '.ssh.mode // "desktop"' "$profile")"
  profile_mode="${ssh_mode:-$profile_mode}"
  if [[ "$profile_mode" == desktop ]]; then
    profile_socket="$(jq -r '.ssh.socket // ""' "$profile")"
    if ! socket="$(detect_desktop_ssh_socket "$profile_socket")"; then
      fail 'Isolated SSH check requires the configured Bitwarden desktop SSH agent socket'
    fi
  else
    socket=
  fi

  if [[ "$profile_mode" == desktop ]]; then
    [[ -f "$public_file" ]] || fail "SSH public key is missing: $public_file; rerun setup before --ssh-check"
    validate_ssh_public_key "$public_file" "$expected"
  else
    [[ -f "$private_file" ]] || fail "SSH private key is missing: $private_file; rerun setup before --ssh-check"
    derived_public="$credential_temp/ssh-smoke-public-$index.pub"
    passphrase_file="$credential_temp/ssh-passphrase-$index"
    askpass_file="$credential_temp/ssh-smoke-askpass-$index"
    if [[ -f "$passphrase_file" ]]; then
      smoke_private_file="$credential_temp/ssh-private-$index"
      [[ -f "$smoke_private_file" ]] || smoke_private_file="$private_file"
      if ! derive_ssh_public "$smoke_private_file" "$derived_public" "$passphrase_file" "$askpass_file"; then
        if [[ -f "$passphrase_file" ]]; then
          fail "Could not derive or verify the local SSH private key for $selected_role (passphrase state present)"
        else
          fail "Could not derive or verify the local SSH private key for $selected_role (passphrase state missing)"
        fi
      fi
    else
      if ! ssh-keygen -y -f "$private_file" >"$derived_public" 2>/dev/null; then
        fail "Could not derive or verify the local SSH private key for $selected_role"
      fi
    fi
    chmod 600 -- "$derived_public"
    validate_ssh_public_key "$derived_public" "$expected"
  fi

  isolated_config="$credential_temp/isolated-ssh-config"
  identity_file="$public_file"
  batch_mode=yes
  if [[ "$profile_mode" == local ]]; then
    identity_file="$ssh_dir/$filename"
    batch_mode=no
  fi
  cat >"$isolated_config" <<EOF
Host *
  IdentityFile $(shell_quote "$identity_file")
  UserKnownHostsFile $(shell_quote "$ssh_dir/known_hosts")
  GlobalKnownHostsFile /dev/null
  IdentitiesOnly yes
  PasswordAuthentication no
  KbdInteractiveAuthentication no
  PubkeyAuthentication yes
  BatchMode $batch_mode
  NumberOfPasswordPrompts 0
  StrictHostKeyChecking yes
EOF
  chmod 600 -- "$isolated_config"

  output_file="$credential_temp/ssh-check.out"
  remote_command="$ssh_command"
  if [[ "$selected_host" == github.com ]]; then
    remote_command=
  elif [[ -z "$remote_command" ]]; then
    remote_command=true
  fi

  set +e
  if [[ "$profile_mode" == desktop && -n "$socket" ]]; then
    if [[ -n "$remote_command" ]]; then
      SSH_AUTH_SOCK="$socket" ssh -F "$isolated_config" \
        -o "IdentityAgent=$socket" -o ConnectTimeout=10 -o ConnectionAttempts=1 \
        "$selected_user@$selected_host" "$remote_command" >"$output_file" 2>&1
    else
      SSH_AUTH_SOCK="$socket" ssh -F "$isolated_config" -T \
        -o "IdentityAgent=$socket" -o ConnectTimeout=10 -o ConnectionAttempts=1 \
        "$selected_user@$selected_host" >"$output_file" 2>&1
    fi
  else
    ssh -F "$isolated_config" \
      -o IdentityAgent=none -o ConnectTimeout=10 -o ConnectionAttempts=1 \
      "$selected_user@$selected_host" ${remote_command:+"$remote_command"} >"$output_file" 2>&1
  fi
  status=$?
  set -e

  if [[ "$selected_host" == github.com ]]; then
    if grep -Eqi 'Permission denied|Could not resolve|Host key verification failed|No route to host|Connection refused' "$output_file"; then
      fail 'GitHub SSH authentication check failed; host-key or network authentication was not successful'
    fi
    if [[ "$status" -eq 0 ]] || { [[ "$status" -eq 1 ]] && grep -Eqi 'successfully authenticated|you.ve successfully authenticated|^Hi ' "$output_file"; }; then
      printf '[OK] Isolated GitHub SSH authentication check succeeded\n'
    else
      fail 'GitHub SSH authentication check did not confirm a successful vault-key login'
    fi
  else
    [[ "$status" -eq 0 ]] || fail 'Isolated SSH authentication check failed; strict host-key verification or authentication was blocked'
    printf '[OK] Isolated SSH authentication check succeeded for %s\n' "$selected_host"
  fi
}

ensure_managed_dotfiles_env_file() {
  local env_file="$1" dotfiles_dir="$2" marker_start='# dotfiles-bootstrap:dotfiles-dir:start' marker_end='# dotfiles-bootstrap:dotfiles-dir:end'
  local dir temp quoted_dir
  dir="$(dirname "$env_file")"
  mkdir -p -- "$dir"
  quoted_dir="$(shell_quote "$dotfiles_dir")"

  if [[ -e "$env_file" || -L "$env_file" ]]; then
    [[ -f "$env_file" && ! -L "$env_file" ]] || fail "Refusing to replace unrelated dotfiles env file: $env_file"
  fi

  temp="$(mktemp "$dir/.env.sh.XXXXXXXX")"
  cleanup_paths+=("$temp")
  if [[ -f "$env_file" ]] && grep -Fq "$marker_start" "$env_file"; then
    awk -v start="$marker_start" -v end="$marker_end" '
      $0 == start {skip=1; next}
      $0 == end {skip=0; next}
      !skip {print}
    ' "$env_file" >"$temp"
  elif [[ -f "$env_file" ]]; then
    cat "$env_file" >>"$temp"
  fi
  printf '%s\nexport DOTFILES_DIR=%s\n%s\n' "$marker_start" "$quoted_dir" "$marker_end" >>"$temp"
  chmod 644 -- "$temp"
  if [[ -f "$env_file" ]] && cmp -s -- "$env_file" "$temp"; then
    rm -f -- "$temp"
  else
    mv -- "$temp" "$env_file"
    chmod 644 -- "$env_file"
  fi
}

ensure_managed_dotfiles_systemd_env_file() {
  local env_file="$1" dotfiles_dir="$2" dir temp
  dir="$(dirname "$env_file")"
  mkdir -p -- "$dir"

  if [[ -e "$env_file" || -L "$env_file" ]]; then
    [[ -f "$env_file" && ! -L "$env_file" ]] || fail "Refusing to replace unrelated systemd environment.d file: $env_file"
  fi

  temp="$(mktemp "$dir/.50-dotfiles-dir.XXXXXXXX")"
  cleanup_paths+=("$temp")
  printf '# Managed by dotfiles bootstrap.sh (dotfiles checkout path)\nDOTFILES_DIR=%s\n' "$dotfiles_dir" >"$temp"
  chmod 644 -- "$temp"
  if [[ -f "$env_file" ]] && cmp -s -- "$env_file" "$temp"; then
    rm -f -- "$temp"
  else
    mv -- "$temp" "$env_file"
    chmod 644 -- "$env_file"
  fi
}

ensure_managed_dotfiles_shell_source() {
  local env_file="$1" shell_name marker_start='# dotfiles-bootstrap:dotfiles-env-source:start' marker_end='# dotfiles-bootstrap:dotfiles-env-source:end'
  local shell_file temp
  shell_name="$(basename "${SHELL:-}")"
  case "$shell_name" in
    bash) shell_file="$HOME/.bashrc" ;;
    zsh) shell_file="$HOME/.zshrc" ;;
    *) return 0 ;;
  esac

  if [[ -e "$shell_file" || -L "$shell_file" ]]; then
    [[ -f "$shell_file" && ! -L "$shell_file" ]] || fail "Refusing to replace unrelated shell startup file: $shell_file"
  else
    : >"$shell_file"
    chmod 644 -- "$shell_file"
  fi

  temp="$(mktemp "$HOME/.dotfiles-env-source.XXXXXXXX")"
  cleanup_paths+=("$temp")
  if grep -Fq "$marker_start" "$shell_file"; then
    awk -v start="$marker_start" -v end="$marker_end" '
      $0 == start {skip=1; next}
      $0 == end {skip=0; next}
      !skip {print}
    ' "$shell_file" >"$temp"
  else
    cat "$shell_file" >"$temp"
  fi
  printf '%s\n[ -r %s ] && . %s\n%s\n' "$marker_start" "$(shell_quote "$env_file")" "$(shell_quote "$env_file")" "$marker_end" >>"$temp"
  chmod 644 -- "$temp"
  if cmp -s -- "$shell_file" "$temp"; then
    rm -f -- "$temp"
  else
    mv -- "$temp" "$shell_file"
    chmod 644 -- "$shell_file"
  fi
}

setup_dotfiles_dir_env() {
  local config_home env_file
  config_home="${XDG_CONFIG_HOME:-$HOME/.config}"
  if [[ "$config_home" != /* ]]; then
    config_home="$PWD/$config_home"
  fi
  config_home="$(portable_normalize_path "$config_home")"
  env_file="$config_home/dotfiles/env.sh"

  ensure_managed_dotfiles_env_file "$env_file" "$REPO_DIR"
  ensure_managed_dotfiles_shell_source "$env_file"
  if [[ "$platform" == omarchy ]]; then
    ensure_managed_dotfiles_systemd_env_file "$config_home/environment.d/50-dotfiles-dir.conf" "$REPO_DIR"
  fi
  printf '[OK] Configured DOTFILES_DIR=%s in %s\n' "$REPO_DIR" "$env_file"
}

apply_dotfiles() {
  local -a args=()
  case "$platform" in
    omarchy)
      require_cmd bash
      args=()
      if [[ "$dotfiles_only" != true ]]; then
        if [[ -z "$components" || ",$components," == *,authinfo,* ]]; then
          args+=(--require-secrets)
        fi
      fi
      [[ -z "$components" ]] || args+=(--only "$components")
      bash "$REPO_DIR/omarchy/install.sh" "${args[@]}"
      setup_dotfiles_dir_env
      ;;
    macos)
      require_cmd bash
      args=()
      if [[ "$dotfiles_only" != true ]]; then
        if [[ -z "$components" || ",$components," == *,authinfo,* ]]; then
          args+=(--require-secrets)
        fi
      fi
      [[ -z "$components" ]] || args+=(--only "$components")
      bash "$REPO_DIR/macos/install.sh" "${args[@]}"
      setup_dotfiles_dir_env
      ;;
    nixos)
      if [[ -n "$components" ]]; then
        fail 'NixOS host setup does not support --components; use --nixos-host and make host/host-manager checks instead'
      fi
      require_cmd make
      require_cmd nix
      if [[ "$apply_nixos" == true ]]; then
        (cd "$REPO_DIR/nixos" && make switch HOST="$nixos_host")
      else
        (cd "$REPO_DIR/nixos" && make check)
      fi
      ;;
  esac
}

run_credential_setup() {
  start_credential_temp
  setup_bitwarden_session
  setup_gpg
  setup_ssh
  credential_setup_complete=true
}

main() {
  parse_args "$@"
  normalize_profile_path

  if [[ "$vault_list" == true ]]; then
    list_vault_items
    return 0
  fi

  if [[ "${#vault_ref_assignments[@]}" -gt 0 ]]; then
    if [[ "$dry_run" == true || "$doctor" == true ]]; then
      printf '[PLAN] No profile references would change in read-only mode\n'
      return 0
    fi
    set_vault_profile_refs
    return 0
  fi

  detect_platform

  if [[ "$doctor" == true ]]; then
    run_doctor
  elif [[ "$dry_run" == true ]]; then
    if [[ "$dotfiles_only" != true ]]; then
      if command -v jq >/dev/null 2>&1; then
        validate_profile_shape
      else
        [[ -r "$profile" ]] || fail "Credential profile is missing or unreadable: $profile"
        warn 'Missing dependency: jq; install minimal prerequisites (see --doctor) to validate profile details.'
      fi
    fi
    print_readonly_plan
  else
    if [[ "$dotfiles_only" != true ]]; then
      validate_profile_shape
      run_credential_setup
    fi
    if [[ "$ssh_check" == true ]]; then
      [[ -n "$credential_temp" ]] || start_credential_temp
      run_isolated_ssh_check
    fi
    if [[ "$credentials_only" != true && "$dotfiles_only" != true ]]; then
      apply_dotfiles
    elif [[ "$dotfiles_only" == true ]]; then
      apply_dotfiles
    fi
  fi
}

main "$@"
