#!/usr/bin/env bash

set -euo pipefail

REPO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
TEST_DIR="$(mktemp -d "${TMPDIR:-/tmp}/dotfiles-bootstrap-test.XXXXXXXX")"
REAL_GPG="$(command -v gpg)"
REAL_SSH_KEYGEN="$(command -v ssh-keygen)"
readonly REPO_DIR TEST_DIR REAL_GPG REAL_SSH_KEYGEN
trap 'rm -rf -- "$TEST_DIR"' EXIT

fail() {
  printf 'FAIL: %s\n' "$*" >&2
  exit 1
}

snapshot() {
  if [[ ! -e "$1" ]]; then
    printf 'missing\n'
    return
  fi
  find "$1" -printf '%y %m %P %l\n' 2>/dev/null | LC_ALL=C sort
  find "$1" -type f -exec sha256sum {} + 2>/dev/null | LC_ALL=C sort
}

succeeds() {
  if ! env "$@" >"$TEST_DIR/run.log" 2>&1; then
    sed -n '1,180p' "$TEST_DIR/run.log" >&2
    fail "command unexpectedly failed: $*"
  fi
}

fails() {
  local expected="$1"
  shift
  if env "$@" >"$TEST_DIR/run.log" 2>&1; then
    sed -n '1,180p' "$TEST_DIR/run.log" >&2
    fail "command unexpectedly succeeded: $*"
  fi
  if ! grep -Fq -- "$expected" "$TEST_DIR/run.log"; then
    sed -n '1,180p' "$TEST_DIR/run.log" >&2
    fail "missing expected error '$expected': $*"
  fi
}

fixture="$TEST_DIR/repo"
mkdir -p "$fixture/bootstrap" "$fixture/common/authinfo" "$fixture/omarchy" "$fixture/macos" "$fixture/nixos" "$fixture/.git-crypt/keys/default/0"
cp "$REPO_DIR/bootstrap.sh" "$fixture/bootstrap.sh"
cp "$REPO_DIR/bootstrap/profile.json" "$fixture/bootstrap/profile.json"
cp "$REPO_DIR/macos/install.sh" "$fixture/macos/install.sh"
# Copy only public git-crypt recipient metadata; key files are encrypted to GPG public recipients.
cp "$REPO_DIR"/.git-crypt/keys/default/0/*.gpg "$fixture/.git-crypt/keys/default/0/"
cat >"$fixture/common/authinfo/.authinfo" <<'EOF'
GITCRYPTfixture ciphertext
EOF

mkdir -p "$TEST_DIR/bin" "$TEST_DIR/home"
export HOME="$TEST_DIR/home"
export XDG_CONFIG_HOME="$HOME/.config"
export DOTFILES_SSH_DIR="$HOME/.ssh-fixture"
export GNUPGHOME="$HOME/.gnupg-fixture"
export PATH="$TEST_DIR/bin:$PATH"
unset SSH_AUTH_SOCK SSH_AGENT_PID
export SSH_AUTH_SOCK=
export MOCK_REPO="$fixture"
export MOCK_BW_LOG="$TEST_DIR/bw.log"
export MOCK_GITCRYPT_LOG="$TEST_DIR/gitcrypt.log"
export MOCK_UNLOCK_AUTHINFO=1
export MOCK_BW_STATUS=unlocked
export MOCK_OMARCHY_LOG="$TEST_DIR/omarchy.log"

# Synthetic GPG key, never the real keyring or a real identity.
mkdir -p "$GNUPGHOME"
chmod 700 "$GNUPGHOME"
export GPGPASS='fixture-gpg-passphrase'
"${REAL_GPG}" --batch --homedir "$GNUPGHOME" --pinentry-mode loopback --passphrase "$GPGPASS" \
  --quick-generate-key 'Dotfiles Fixture <fixture@example.invalid>' rsa2048 sign 0 >/dev/null 2>&1
GPG_FINGERPRINT="$("${REAL_GPG}" --batch --homedir "$GNUPGHOME" --with-colons --list-secret-keys |
  awk -F: '/^sec:/ {want=1; next} want && /^fpr:/ {print $10; exit}')"
[[ -n "$GPG_FINGERPRINT" ]] || fail 'could not generate fixture GPG key'
# Add a synthetic public-recipient-name entry only; no private key material is added.
touch "$fixture/.git-crypt/keys/default/0/$GPG_FINGERPRINT.gpg"
"${REAL_GPG}" --batch --homedir "$GNUPGHOME" --passphrase "$GPGPASS" --pinentry-mode loopback \
  --quick-add-key "$GPG_FINGERPRINT" rsa2048 encr 0 >/dev/null 2>&1
"${REAL_GPG}" --batch --homedir "$GNUPGHOME" --armor --output "$TEST_DIR/gpg-public.asc" --export "$GPG_FINGERPRINT" >/dev/null 2>&1
"${REAL_GPG}" --batch --homedir "$GNUPGHOME" --armor --output "$TEST_DIR/gpg-private.asc" --passphrase "$GPGPASS" --pinentry-mode loopback --export-secret-keys "$GPG_FINGERPRINT" >/dev/null 2>&1

# Synthetic SSH key, also disposable.
sshkeyfile="$TEST_DIR/id_ed25519_fixture"
"${REAL_SSH_KEYGEN}" -q -t ed25519 -N 'fixture-ssh-passphrase' -C fixture -f "$sshkeyfile"
SSH_FINGERPRINT="$("${REAL_SSH_KEYGEN}" -E sha256 -lf "$sshkeyfile.pub" | awk 'NF >= 2 {print $2; exit}')"
[[ -n "$SSH_FINGERPRINT" ]] || fail 'could not generate fixture SSH key'
export MOCK_HOST_PUBLIC="$sshkeyfile.pub"

export MOCK_GPG_ITEM="$TEST_DIR/gpg-item.json"
export MOCK_SSH_ITEM="$TEST_DIR/ssh-item.json"
export MOCK_NATIVE_SSH_ITEM="$TEST_DIR/native-ssh-item.json"
jq -n \
  --rawfile private "$sshkeyfile" \
  --rawfile public "$sshkeyfile.pub" \
  '{id:"native-ssh-fixture",type:5,name:"Fixture Native SSH",login:{sshKey:{privateKey:$private,publicKey:$public,passphrase:"fixture-ssh-passphrase"}}}' >"$MOCK_NATIVE_SSH_ITEM"

jq -n \
  --arg fp "$GPG_FINGERPRINT" \
  --rawfile private "$TEST_DIR/gpg-private.asc" \
  --rawfile public "$TEST_DIR/gpg-public.asc" \
  --arg pass "$GPGPASS" \
  '{id:"gpg-fixture",type:2,name:"Fixture GPG",fields:[
    {name:"Private key",value:$private},
    {name:"Public key",value:$public},
    {name:"Passphrase",value:$pass}
  ], fixture_fingerprint:$fp}' >"$MOCK_GPG_ITEM"

jq -n \
  --rawfile private "$sshkeyfile" \
  --rawfile public "$sshkeyfile.pub" \
  '{id:"ssh-fixture",type:2,name:"Fixture SSH",fields:[
    {name:"Private key",value:$private},
    {name:"Public key",value:$public},
    {name:"Passphrase",value:"fixture-ssh-passphrase"}
  ]}' >"$MOCK_SSH_ITEM"

jq --arg gpg "$GPG_FINGERPRINT" --arg ssh "$SSH_FINGERPRINT" --arg socket "$TEST_DIR/agent.sock" '
  .gpg.item_id="gpg-fixture" |
  .gpg.item_ref="" |
  .gpg.fingerprint=$gpg |
  .gpg.authorized_fingerprints=[$gpg] |
  .ssh.mode="local" |
  .ssh.socket=$socket |
  .ssh.items[0].item_id="ssh-fixture" |
  .ssh.items[0].item_ref="" |
  .ssh.items[0].type="secure-note" |
  .ssh.items[0].host_key_fingerprints=[$ssh] |
  .ssh.items[0].expected_fingerprint=$ssh
' "$REPO_DIR/bootstrap/profile.json" >"$fixture/bootstrap/profile.json"

cat >"$TEST_DIR/bin/bw" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
printf '%s\n' "$*" >>"$MOCK_BW_LOG"
case "${1:-}" in
  status)
    if [[ "${BW_SESSION:-}" == "fixture-session" ]]; then
      printf '{"status":"unlocked"}\n'
      exit 0
    fi
    case "${MOCK_BW_STATUS:-unlocked}" in
      locked) printf '{"status":"locked"}\n' ;;
      unauthenticated) printf '{"status":"unauthenticated"}\n' ;;
      unlocked)
        if [[ "${BW_SESSION:-}" == "fixture-session" || "${MOCK_UNLOCK_RAW_OUTPUT:-0}" == 1 ]]; then
          printf '{"status":"unlocked"}\n'
        else
          printf '{"status":"locked"}\n'
        fi
        ;;
      *) exit 40 ;;
    esac
    ;;
  sync)
    exit 0
    ;;
  unlock)
    [[ "${MOCK_BW_UNLOCK_FAIL:-0}" != 1 ]] || exit 41
    printf 'fixture-session\n'
    ;;
  login)
    [[ "${MOCK_BW_LOGIN_FAIL:-0}" != 1 ]] || exit 42
    printf 'fixture-session\n'
    ;;
  lock)
    exit 0
    ;;
  get)
    item_id="${3:-${2:-}}"
    case "$item_id" in
      gpg-fixture) cat "$MOCK_GPG_ITEM"; exit 0 ;;
      ssh-fixture) cat "$MOCK_SSH_ITEM"; exit 0 ;;
      native-ssh-fixture) cat "$MOCK_NATIVE_SSH_ITEM"; exit 0 ;;
      *) exit 43 ;;
    esac
    ;;
  list)
    if [[ "${MOCK_BW_LIST_AMBIGUOUS:-0}" == 1 ]]; then
      printf '[{"id":"one","name":"Fixture GPG"},{"id":"two","name":"Fixture GPG"}]\n'
    else
      printf '[{"id":"gpg-fixture","name":"Fixture GPG","type":2},{"id":"ssh-fixture","name":"Fixture SSH","type":5}]\n'
    fi
    ;;
  *) exit 44 ;;
esac
SH
chmod 755 "$TEST_DIR/bin/bw"

cat >"$TEST_DIR/bin/git-crypt" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
printf '%s\n' "$*" >>"$MOCK_GITCRYPT_LOG"
if [[ "${1:-}" == unlock ]]; then
  [[ "${MOCK_GITCRYPT_FAIL:-0}" != 1 ]] || exit 45
  if [[ "${MOCK_UNLOCK_AUTHINFO:-0}" == 1 ]]; then
    printf 'machine fixture.example.invalid login fixture password fixture-only\n' >"$MOCK_REPO/common/authinfo/.authinfo"
  fi
fi
if [[ "${1:-}" == lock ]]; then
  printf '\0GITCRYPT\0fixture ciphertext\n' >"$MOCK_REPO/common/authinfo/.authinfo"
fi
exit 0
SH
chmod 755 "$TEST_DIR/bin/git-crypt"

cat >"$TEST_DIR/bin/stow" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
exit 0
SH
chmod 755 "$TEST_DIR/bin/stow"

cat >"$TEST_DIR/bin/nix" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
exit 0
SH
chmod 755 "$TEST_DIR/bin/nix"

cat >"$TEST_DIR/bin/make" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
printf 'args:%s\n' "$*" >>"${MOCK_MAKE_LOG:-/tmp/dotfiles-fixture-make.log}"
exit 0
SH
chmod 755 "$TEST_DIR/bin/make"

cat >"$TEST_DIR/bin/ssh-keyscan" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
if [[ -n "${MOCK_KEYSCAN_LOG:-}" ]]; then
  printf '%s\n' "$*" >>"$MOCK_KEYSCAN_LOG"
fi
read -r keytype keybody _ <"$MOCK_HOST_PUBLIC"
# OpenSSH 10 emits comment banners on stdout alongside host keys.
printf '# github.com:22 SSH-2.0-fixture\n'
printf 'github.com %s %s\n' "$keytype" "$keybody"
SH
chmod 755 "$TEST_DIR/bin/ssh-keyscan"

cat >"$TEST_DIR/bin/ssh" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
printf 'args:%s\n' "$*" >>"${MOCK_SSH_LOG:-/tmp/dotfiles-fixture-ssh.log}"
if [[ "${MOCK_SSH_FAIL:-0}" == 1 ]]; then
  printf 'Permission denied (publickey)\n' >&2
  exit 255
fi
if [[ "$*" == *github.com* ]]; then
  printf "Hi fixture! You've successfully authenticated to GitHub, but GitHub does not provide shell access.\n" >&2
  exit 1
fi
exit 0
SH
chmod 755 "$TEST_DIR/bin/ssh"

cat >"$fixture/omarchy/install.sh" <<'SH'
#!/usr/bin/env bash
set -euo pipefail
printf '%s\n' "$*" >>"$MOCK_OMARCHY_LOG"
if [[ " $* " == *" --dry-run "* ]]; then exit 0; fi
exit 0
SH
chmod 755 "$fixture/omarchy/install.sh"

export BW_SESSION=
unset BW_SESSION
rm -f "$MOCK_BW_LOG" "$MOCK_GITCRYPT_LOG" "$MOCK_OMARCHY_LOG"

# Read-only and argument behavior.
succeeds bash "$fixture/bootstrap.sh" --help

before="$(snapshot "$HOME")"
succeeds bash "$fixture/bootstrap.sh" --dry-run --platform nixos
[[ "$(snapshot "$HOME")" == "$before" ]] || fail 'dry-run changed the fixture home'
[[ ! -e "$MOCK_BW_LOG" ]] || fail 'dry-run queried Bitwarden'

before="$(snapshot "$HOME")"
succeeds bash "$fixture/bootstrap.sh" --doctor --platform nixos
[[ "$(snapshot "$HOME")" == "$before" ]] || fail 'doctor changed the fixture home'
[[ ! -e "$MOCK_BW_LOG" ]] || fail 'doctor queried Bitwarden'
printf '\0GITCRYPT\0fixture ciphertext\n' >"$fixture/common/authinfo/.authinfo"
fails 'still locked' bash "$fixture/bootstrap.sh" --doctor --platform nixos

if grep -Fq 'declare -A' "$fixture/bootstrap.sh" "$fixture/macos/install.sh"; then
  fail 'macOS/Bash 3-compatible entrypoints still use associative arrays'
fi
if grep -Fq 'realpath --relative-to' "$fixture/macos/install.sh" || grep -Fq 'realpath -m' "$fixture/macos/install.sh"; then
  fail 'macOS adapter still uses GNU-only realpath options'
fi

fails 'Credential profile is missing or unreadable' bash "$fixture/bootstrap.sh" --dry-run --platform nixos --profile "$TEST_DIR/no-profile.json"
fails 'Unknown option' bash "$fixture/bootstrap.sh" --no-such-option
fails '--apply-nixos requires --nixos-host' bash "$fixture/bootstrap.sh" --platform nixos --apply-nixos
fails 'requires --confirm-nixos' bash "$fixture/bootstrap.sh" --platform nixos --nixos-host fixture-host --apply-nixos

export BW_SESSION=fixture-session
export MOCK_BW_STATUS=unlocked
succeeds bash "$fixture/bootstrap.sh" --list-vault-items
profile_before="$(snapshot "$fixture/bootstrap/profile.json")"
cp -- "$fixture/bootstrap/profile.json" "$TEST_DIR/profile-before-ref.json"
succeeds bash "$fixture/bootstrap.sh" --dry-run --set-vault-ref gpg=Fixture-GPG --set-vault-ref ssh.github=Fixture-GitHub
[[ "$(snapshot "$fixture/bootstrap/profile.json")" == "$profile_before" ]] || fail 'dry-run vault-ref update changed profile'
succeeds bash "$fixture/bootstrap.sh" --set-vault-ref gpg=Fixture-GPG --set-vault-ref ssh.github=Fixture-GitHub
local_ref_profile="${XDG_CONFIG_HOME}/dotfiles/bootstrap-profile.json"
[[ -f "$local_ref_profile" ]] || fail 'default --set-vault-ref did not write untracked XDG profile'
[[ "$(snapshot "$fixture/bootstrap/profile.json")" == "$profile_before" ]] || fail 'default --set-vault-ref dirtied tracked bootstrap/profile.json'
jq -e '.gpg.item_ref=="Fixture-GPG" and .ssh.items[0].item_ref=="Fixture-GitHub"' "$local_ref_profile" >/dev/null || fail 'Vault ref update did not update local profile'
rm -f -- "$local_ref_profile"
fails '40-char GPG fingerprint' bash "$fixture/bootstrap.sh" --set-vault-ref gpg=4BC805C2B706DEFEAEC87071458AF4B292D38B35
cp -- "$TEST_DIR/profile-before-ref.json" "$fixture/bootstrap/profile.json"
export BW_SESSION=
unset BW_SESSION

# Valid locked-session flow with synthetic GPG/SSH and unlocked authinfo.
export BW_SESSION=
unset BW_SESSION
export MOCK_BW_STATUS=locked
export MOCK_UNLOCK_AUTHINFO=1
succeeds bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --profile "$fixture/bootstrap/profile.json"
[[ -x "$DOTFILES_SSH_DIR/id_ed25519_github" ]] && fail 'private key must not be executable'
[[ "$(stat -c '%a' "$DOTFILES_SSH_DIR")" == 700 ]] || fail 'fixture SSH dir mode is not 700'
[[ "$(stat -c '%a' "$DOTFILES_SSH_DIR/id_ed25519_github.pub")" == 644 ]] || fail 'SSH public key mode is wrong'
[[ "$(stat -c '%a' "$DOTFILES_SSH_DIR/id_ed25519_github")" == 600 ]] || fail 'SSH private key mode is wrong'
[[ ! -L "$DOTFILES_SSH_DIR/id_ed25519_github" ]] || fail 'restored private key is a symlink'
grep -Fq '# dotfiles-bootstrap:github:start' "$DOTFILES_SSH_DIR/config"
grep -Fq '  User git' "$DOTFILES_SSH_DIR/config"
grep -Fq '# dotfiles-bootstrap:github:end' "$DOTFILES_SSH_DIR/config"
[[ "$(grep -Fc '# dotfiles-bootstrap:github:start' "$DOTFILES_SSH_DIR/config")" == 1 ]] || fail 'SSH config block duplicated'

# Normalize a missing final newline without treating an otherwise identical key as foreign.
printf '%s' "$(cat "$DOTFILES_SSH_DIR/id_ed25519_github")" >"$DOTFILES_SSH_DIR/id_ed25519_github"
printf '%s' "$(cat "$DOTFILES_SSH_DIR/id_ed25519_github.pub")" >"$DOTFILES_SSH_DIR/id_ed25519_github.pub"
succeeds bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --profile "$fixture/bootstrap/profile.json"

# A rerun preserves the key and idempotently replaces only its marked block.
succeeds bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --profile "$fixture/bootstrap/profile.json"
[[ "$(grep -Fc '# dotfiles-bootstrap:github:start' "$DOTFILES_SSH_DIR/config")" == 1 ]] || fail 'rerun duplicated SSH config block'

# Existing conflicting private key fails without overwriting it.
printf 'foreign private key\n' >"$DOTFILES_SSH_DIR/conflict-key"
chmod 600 "$DOTFILES_SSH_DIR/conflict-key"
jq '.ssh.items[0].filename="conflict-key"' "$fixture/bootstrap/profile.json" >"$TEST_DIR/conflict-profile.json"
fails 'Existing SSH key conflicts' bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --profile "$TEST_DIR/conflict-profile.json"
grep -Fxq 'foreign private key' "$DOTFILES_SSH_DIR/conflict-key" || fail 'conflicting key was overwritten'

# Fingerprint mismatch is rejected before import.
jq '.ssh.items[0].expected_fingerprint="SHA256:AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"' "$fixture/bootstrap/profile.json" >"$TEST_DIR/mismatch-profile.json"
fails 'SSH public key fingerprint mismatch' bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --profile "$TEST_DIR/mismatch-profile.json"

ssh_fingerprint_body="${SSH_FINGERPRINT#SHA256:}"
lower_ssh_fingerprint="SHA256:$(printf '%s' "$ssh_fingerprint_body" | tr '[:upper:]' '[:lower:]')"
jq --arg ssh "$lower_ssh_fingerprint" '.ssh.items[0].expected_fingerprint=$ssh' "$fixture/bootstrap/profile.json" >"$TEST_DIR/case-mismatch-profile.json"
fails 'SSH public key fingerprint mismatch' bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --profile "$TEST_DIR/case-mismatch-profile.json"

jq --rawfile private "$TEST_DIR/gpg-private.asc" '.fields |= map(if .name=="Private key" then .value=$private else . end)' "$TEST_DIR/ssh-item.json" >"$TEST_DIR/mismatch-private-item.json"
export MOCK_SSH_ITEM="$TEST_DIR/mismatch-private-item.json"
fails 'Could not decrypt or derive' bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --profile "$fixture/bootstrap/profile.json"
export MOCK_SSH_ITEM="$TEST_DIR/ssh-item.json"

# Bad GPG passphrase and mismatched GPG profile fail through synthetic items.
jq --arg pass 'wrong-passphrase' '.fields[] |= (if .name=="Passphrase" then .value=$pass else . end)' "$MOCK_GPG_ITEM" >"$TEST_DIR/bad-gpg-item.json"
export MOCK_GPG_ITEM="$TEST_DIR/bad-gpg-item.json"
fails 'GPG passphrase verification failed' bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --profile "$fixture/bootstrap/profile.json"
export MOCK_GPG_ITEM="$TEST_DIR/gpg-item.json"
GPG_WRONG_PROFILE="$TEST_DIR/wrong-gpg-profile.json"
jq '.gpg.fingerprint="0000000000000000000000000000000000000000" | .gpg.authorized_fingerprints=["0000000000000000000000000000000000000000"]' "$fixture/bootstrap/profile.json" >"$GPG_WRONG_PROFILE"
fails 'GPG primary fingerprint mismatch' bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --profile "$GPG_WRONG_PROFILE"

# Unsupported item types and ambiguous item references are rejected.
jq '.gpg.item_id="gpg-fixture" | .gpg.item_ref=""' "$fixture/bootstrap/profile.json" >"$TEST_DIR/unsupported-gpg-profile.json"
jq '.type=1' "$MOCK_GPG_ITEM" >"$TEST_DIR/gpg-item-type1.json"
export MOCK_GPG_ITEM="$TEST_DIR/gpg-item-type1.json"
fails 'GPG credential item must be a Bitwarden Secure Note' bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --profile "$TEST_DIR/unsupported-gpg-profile.json"
export MOCK_GPG_ITEM="$TEST_DIR/gpg-item.json"

jq '.ssh.items[0].type="unsupported"' "$fixture/bootstrap/profile.json" >"$TEST_DIR/unsupported-ssh-profile.json"
fails 'Unsupported SSH profile type' bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --profile "$TEST_DIR/unsupported-ssh-profile.json"

jq '.gpg.item_id="" | .gpg.item_ref="Missing Fixture GPG"' "$fixture/bootstrap/profile.json" >"$TEST_DIR/ambiguous-profile.json"
export MOCK_BW_LIST_AMBIGUOUS=1
fails 'Vault item reference is ambiguous or missing' bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --profile "$TEST_DIR/ambiguous-profile.json"
export MOCK_BW_LIST_AMBIGUOUS=0

# Native SSH Login/SSH item types resolve and install just like secure-note backups.
export BW_SESSION=fixture-session
jq '.ssh.items[0].item_id="native-ssh-fixture" | .ssh.items[0].item_ref="" | .ssh.items[0].type="native"' "$fixture/bootstrap/profile.json" >"$TEST_DIR/native-profile.json"
succeeds bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --profile "$TEST_DIR/native-profile.json"

# An unauthenticated vault may use the interactive login mock and then continue.
export BW_SESSION=
unset BW_SESSION
export MOCK_BW_STATUS=unauthenticated
succeeds bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --profile "$fixture/bootstrap/profile.json"

# Bad SSH passphrases fail before permanent private-key restoration.
export BW_SESSION=fixture-session
export MOCK_BW_STATUS=unlocked
jq --arg pass 'wrong-ssh-passphrase' '.fields |= map(if .name=="Passphrase" then .value=$pass else . end)' "$MOCK_SSH_ITEM" >"$TEST_DIR/bad-ssh-item.json"
export MOCK_SSH_ITEM="$TEST_DIR/bad-ssh-item.json"
fails 'Could not decrypt or derive' bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --profile "$fixture/bootstrap/profile.json"
export MOCK_SSH_ITEM="$TEST_DIR/ssh-item.json"

# Optional GPG smoke exercises encrypt/decrypt/sign/verify with synthetic keys.
succeeds bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --gpg-smoke --profile "$fixture/bootstrap/profile.json"

# Interrupted setup after git-crypt unlock restores the locked authinfo header.
printf '\0GITCRYPT\0fixture ciphertext\n' >"$fixture/common/authinfo/.authinfo"
jq '.ssh.items[0].filename="conflict-partial-key"' "$fixture/bootstrap/profile.json" >"$TEST_DIR/partial-profile.json"
printf 'foreign partial key\n' >"$DOTFILES_SSH_DIR/conflict-partial-key"
chmod 600 "$DOTFILES_SSH_DIR/conflict-partial-key"
fails 'Existing SSH key conflicts' bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --profile "$TEST_DIR/partial-profile.json"
header="$(od -An -tx1 -N10 -- "$fixture/common/authinfo/.authinfo" 2>/dev/null | tr -d ' \n')"
[[ "$header" == '00474954435259505400' ]] || fail 'partial run did not relock git-crypt authinfo'

# Dotfiles-only does not touch the vault or keyring and logs only installer args.
export BW_SESSION=
unset BW_SESSION
export MOCK_BW_STATUS=unlocked
rm -f "$MOCK_BW_LOG" "$MOCK_GITCRYPT_LOG" "$MOCK_OMARCHY_LOG"
succeeds bash "$fixture/bootstrap.sh" --dotfiles-only --platform omarchy --profile "$fixture/bootstrap/profile.json" --components nvim
rm -f "$MOCK_OMARCHY_LOG"
succeeds bash "$fixture/bootstrap.sh" --dry-run --dotfiles-only --platform omarchy --profile "$fixture/bootstrap/profile.json" --components nvim
grep -Fq -- '--dry-run --only nvim' "$MOCK_OMARCHY_LOG" || fail 'dotfiles-only dry-run omitted platform installer actions'
[[ ! -e "$MOCK_BW_LOG" ]] || fail 'dotfiles-only queried Bitwarden'
[[ ! -e "$MOCK_GITCRYPT_LOG" ]] || fail 'dotfiles-only unlocked git-crypt'
grep -Fq -- '--only nvim' "$MOCK_OMARCHY_LOG" || fail 'dotfiles-only omitted component selection'

before="$(snapshot "$HOME")"
printf 'machine fixture.example.invalid login fixture password fixture-only\n' >"$fixture/common/authinfo/.authinfo"
succeeds bash "$fixture/macos/install.sh" --dry-run --only nvim
[[ "$(snapshot "$HOME")" == "$before" ]] || fail 'macOS adapter dry-run changed fixture home'
printf 'existing local authinfo\n' >"$HOME/.authinfo"
chmod 600 "$HOME/.authinfo"
succeeds bash "$fixture/macos/install.sh" --only authinfo
[[ -L "$HOME/.authinfo" ]] || fail 'macOS authinfo apply did not install an authinfo symlink'
backup_dir="$(find "$HOME" -maxdepth 1 -type d -name '.authinfo.backup.*' -print | head -n 1)"
[[ -n "$backup_dir" && -f "$backup_dir/.authinfo" ]] || fail 'macOS authinfo apply did not back up existing authinfo'
grep -Fq 'existing local authinfo' "$backup_dir/.authinfo" || fail 'macOS authinfo backup lost existing credential file'
rm -f -- "$HOME/.authinfo"
rm -rf -- "$backup_dir"
succeeds bash "$fixture/bootstrap.sh" --dry-run --platform nixos --nixos-host fixture-host
[[ "$(snapshot "$HOME")" == "$before" ]] || fail 'NixOS dry-run changed fixture home'
rm -f "${MOCK_MAKE_LOG:-/tmp/dotfiles-fixture-make.log}"
succeeds bash "$fixture/bootstrap.sh" --dotfiles-only --platform nixos --nixos-host fixture-host --profile "$fixture/bootstrap/profile.json"
grep -Fq 'check' "${MOCK_MAKE_LOG:-/tmp/dotfiles-fixture-make.log}" || fail 'NixOS prepare/check did not run make check'
export MOCK_MAKE_LOG="$TEST_DIR/make.log"
rm -f "$MOCK_MAKE_LOG"
fails 'requires --confirm-nixos' bash "$fixture/bootstrap.sh" --dotfiles-only --platform nixos --nixos-host fixture-host --apply-nixos --profile "$fixture/bootstrap/profile.json"
succeeds bash "$fixture/bootstrap.sh" --dotfiles-only --platform nixos --nixos-host fixture-host --apply-nixos --confirm-nixos --profile "$fixture/bootstrap/profile.json"
grep -Fq 'switch' "$MOCK_MAKE_LOG" || fail 'confirmed NixOS switch did not run make switch'

# Desktop agent mode writes a marked env/config block and public-only SSH key.
export BW_SESSION=
export BW_SESSION=fixture-session
export MOCK_BW_STATUS=unlocked
touch "$TEST_DIR/agent.sock"
jq '.ssh.mode="desktop"' "$fixture/bootstrap/profile.json" >"$TEST_DIR/desktop-profile.json"
succeeds bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --ssh-mode desktop --profile "$TEST_DIR/desktop-profile.json"
[[ -f "${XDG_CONFIG_HOME}/dotfiles/ssh-agent.env" ]] || fail 'desktop SSH env file missing'
grep -Fq 'IdentityAgent' "$DOTFILES_SSH_DIR/config" || fail 'desktop SSH config lacks IdentityAgent'
grep -Fq '  User git' "$DOTFILES_SSH_DIR/config" || fail 'desktop SSH config lacks profile user'

# Local network smoke uses IdentityFile, strict host checking, no password fallback.
export BW_SESSION=fixture-session
export MOCK_SSH_LOG="$TEST_DIR/ssh.log"
export MOCK_SSH_FAIL=0
export MOCK_SSH_FAIL=0
succeeds bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --ssh-check --profile "$fixture/bootstrap/profile.json" --ssh-host github.com

# A second strict check is rejected without dotfile/key setup only when setup files are removed.
rm -rf -- "$DOTFILES_SSH_DIR"
export MOCK_SSH_FAIL=0
fails 'SSH private key is missing' bash "$fixture/bootstrap.sh" --dotfiles-only --platform nixos --ssh-check --profile "$fixture/bootstrap/profile.json" --ssh-host github.com

# Pre-existing ~/.ssh/known_hosts and ~/.ssh/config survive read-only modes and
# mid-run rollback even when DOTFILES_SSH_DIR is unset.
mkdir -p "$HOME/.ssh"
chmod 700 "$HOME/.ssh"
printf 'existing-known-host ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIMockKey\n' >"$HOME/.ssh/known_hosts"
chmod 600 "$HOME/.ssh/known_hosts"
printf 'Host existing-box\n  User alice\n' >"$HOME/.ssh/config"
chmod 600 "$HOME/.ssh/config"
before_default_ssh="$(snapshot "$HOME/.ssh")"
succeeds env -u DOTFILES_SSH_DIR bash "$fixture/bootstrap.sh" --help
[[ "$(snapshot "$HOME/.ssh")" == "$before_default_ssh" ]] || fail '--help mutated ~/.ssh'
succeeds env -u DOTFILES_SSH_DIR bash "$fixture/bootstrap.sh" --dry-run --platform nixos --profile "$fixture/bootstrap/profile.json"
[[ "$(snapshot "$HOME/.ssh")" == "$before_default_ssh" ]] || fail '--dry-run mutated ~/.ssh'
succeeds env -u DOTFILES_SSH_DIR bash "$fixture/bootstrap.sh" --doctor --platform nixos --profile "$fixture/bootstrap/profile.json"
[[ "$(snapshot "$HOME/.ssh")" == "$before_default_ssh" ]] || fail '--doctor mutated ~/.ssh'

# Failed GPG step (before SSH runs) must not touch pre-existing ~/.ssh/known_hosts.
export BW_SESSION=fixture-session
export MOCK_BW_STATUS=unlocked
fails 'GPG primary fingerprint mismatch' env -u DOTFILES_SSH_DIR bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --profile "$GPG_WRONG_PROFILE"
[[ "$(snapshot "$HOME/.ssh")" == "$before_default_ssh" ]] || fail 'failed GPG step mutated ~/.ssh'

# Failed SSH step with DOTFILES_SSH_DIR unset rolls back cleanly without set -u crash.
printf 'foreign default key\n' >"$HOME/.ssh/conflict-default-key"
chmod 600 "$HOME/.ssh/conflict-default-key"
jq '.ssh.items[0].filename="conflict-default-key"' "$fixture/bootstrap/profile.json" >"$TEST_DIR/conflict-default-profile.json"
fails 'Existing SSH key conflicts' env -u DOTFILES_SSH_DIR bash "$fixture/bootstrap.sh" --credentials-only --platform nixos --profile "$TEST_DIR/conflict-default-profile.json"
grep -Fq 'Host existing-box' "$HOME/.ssh/config" || fail 'rollback lost pre-existing ~/.ssh/config'
grep -Fq 'existing-known-host' "$HOME/.ssh/known_hosts" || fail 'rollback lost pre-existing ~/.ssh/known_hosts'

# --set-vault-ref stores UUIDs in item_id and keeps public profile permissions (0644).
cp -- "$fixture/bootstrap/profile.json" "$TEST_DIR/profile-uuid-test.json"
chmod 644 "$TEST_DIR/profile-uuid-test.json"
succeeds bash "$fixture/bootstrap.sh" --profile "$TEST_DIR/profile-uuid-test.json" \
  --set-vault-ref gpg=11111111-2222-3333-4444-555555555555 \
  --set-vault-ref ssh.github=aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee
jq -e '.gpg.item_id=="11111111-2222-3333-4444-555555555555" and .gpg.item_ref=="" and .ssh.items[0].item_id=="aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee" and .ssh.items[0].item_ref==""' "$TEST_DIR/profile-uuid-test.json" >/dev/null || fail 'UUID --set-vault-ref did not set item_id'
[[ "$(stat -c '%a' "$TEST_DIR/profile-uuid-test.json")" == 644 ]] || fail 'public profile mode changed away from 644'

# Default Omarchy --doctor invokes platform installer doctor; --credentials-only skips it.
rm -f "$MOCK_OMARCHY_LOG"
succeeds bash "$fixture/bootstrap.sh" --doctor --platform omarchy --profile "$fixture/bootstrap/profile.json"
grep -Fxq -- '--doctor' "$MOCK_OMARCHY_LOG" || fail 'default Omarchy --doctor skipped platform installer doctor'
rm -f "$MOCK_OMARCHY_LOG"
succeeds bash "$fixture/bootstrap.sh" --doctor --credentials-only --platform omarchy --profile "$fixture/bootstrap/profile.json"
[[ ! -e "$MOCK_OMARCHY_LOG" ]] || fail '--doctor --credentials-only ran platform installer doctor'

# Omarchy desktop mode writes systemd environment.d drop-in and skips ssh-keyscan on verified reruns.
export MOCK_KEYSCAN_LOG="$TEST_DIR/keyscan.log"
rm -f "$MOCK_KEYSCAN_LOG"
succeeds bash "$fixture/bootstrap.sh" --credentials-only --platform omarchy --ssh-mode desktop --profile "$TEST_DIR/desktop-profile.json"
[[ -f "${XDG_CONFIG_HOME}/environment.d/60-bitwarden-ssh-agent.conf" ]] || fail 'Omarchy desktop mode missing systemd environment.d drop-in'
grep -Fq "SSH_AUTH_SOCK=$TEST_DIR/agent.sock" "${XDG_CONFIG_HOME}/environment.d/60-bitwarden-ssh-agent.conf" || fail 'systemd environment.d drop-in missing expected SSH_AUTH_SOCK'
[[ -s "$MOCK_KEYSCAN_LOG" ]] || fail 'initial desktop setup did not populate known_hosts'
rm -f "$MOCK_KEYSCAN_LOG"
succeeds bash "$fixture/bootstrap.sh" --credentials-only --platform omarchy --ssh-mode desktop --profile "$TEST_DIR/desktop-profile.json"
[[ ! -e "$MOCK_KEYSCAN_LOG" ]] || fail 'rerun invoked ssh-keyscan despite verified key already in known_hosts'

# --doctor computes exact minimal per-platform install commands for missing deps only.
mkdir -p "$TEST_DIR/minimal-bin"
for cmd in awk bash basename cat dirname git gpg jq od sed ssh ssh-keygen tr uname; do
  ln -sf "$(command -v "$cmd")" "$TEST_DIR/minimal-bin/$cmd"
done
# Stock Omarchy missing stow, bw, git-crypt, bitwarden-desktop.
fails 'sudo pacman -S --needed stow git-crypt bitwarden' \
  env PATH="$TEST_DIR/minimal-bin" bash "$fixture/bootstrap.sh" --doctor --platform omarchy --ssh-mode desktop --profile "$TEST_DIR/desktop-profile.json"
grep -Fq 'yay -S --needed bitwarden-cli-bin' "$TEST_DIR/run.log" || fail 'Omarchy doctor omitted bitwarden-cli-bin AUR command'
grep -Fq './bootstrap.sh --platform omarchy --ssh-mode desktop' "$TEST_DIR/run.log" || fail 'Omarchy doctor omitted resume command'

# macOS missing brew, stow, bw, git-crypt, bitwarden-desktop.
fails 'brew install stow bitwarden-cli git-crypt' \
  env PATH="$TEST_DIR/minimal-bin" bash "$fixture/bootstrap.sh" --doctor --platform macos --ssh-mode desktop --profile "$TEST_DIR/desktop-profile.json"
grep -Fq 'brew install --cask bitwarden' "$TEST_DIR/run.log" || fail 'macOS doctor omitted Bitwarden cask install command'

# NixOS missing nix, make, bw, git-crypt, bitwarden-desktop.
fails 'nix shell nixpkgs#gnumake nixpkgs#bitwarden-cli nixpkgs#git-crypt nixpkgs#bitwarden-desktop' \
  env PATH="$TEST_DIR/minimal-bin" bash "$fixture/bootstrap.sh" --doctor --platform nixos --ssh-mode desktop --profile "$TEST_DIR/desktop-profile.json"

# Stock NixOS without jq still completes --dry-run and includes bitwarden-desktop in --doctor.
mkdir -p "$TEST_DIR/no-jq-bin"
for cmd in awk bash basename cat dirname od sed ssh ssh-keygen tr uname; do
  ln -sf "$(command -v "$cmd")" "$TEST_DIR/no-jq-bin/$cmd"
done
ln -sf "$TEST_DIR/bin/nix" "$TEST_DIR/no-jq-bin/nix"
succeeds env PATH="$TEST_DIR/no-jq-bin" bash "$fixture/bootstrap.sh" --dry-run --platform nixos --profile "$fixture/bootstrap/profile.json"
grep -Fq 'Missing dependency: jq' "$TEST_DIR/run.log" || fail 'dry-run without jq did not warn'
grep -Fq 'NixOS prepare/check would run' "$TEST_DIR/run.log" || fail 'dry-run without jq did not print NixOS plan'
fails 'nix shell nixpkgs#git nixpkgs#gnumake nixpkgs#jq nixpkgs#bitwarden-cli nixpkgs#gnupg nixpkgs#git-crypt nixpkgs#bitwarden-desktop' \
  env PATH="$TEST_DIR/no-jq-bin" bash "$fixture/bootstrap.sh" --doctor --platform nixos --profile "$fixture/bootstrap/profile.json"
grep -Fq 'Bitwarden desktop SSH agent socket not detected' "$TEST_DIR/run.log" || fail 'doctor without jq treated unavailable as an explicit socket path'

# Omarchy dotfiles apply exports DOTFILES_DIR for shells and systemd user sessions idempotently.
[[ -f "${XDG_CONFIG_HOME}/dotfiles/env.sh" ]] || fail 'Omarchy dotfiles apply missing env.sh for DOTFILES_DIR'
grep -Fq "export DOTFILES_DIR=\"$fixture\"" "${XDG_CONFIG_HOME}/dotfiles/env.sh" || fail 'env.sh missing expected DOTFILES_DIR'
[[ -f "${XDG_CONFIG_HOME}/environment.d/50-dotfiles-dir.conf" ]] || fail 'Omarchy dotfiles apply missing environment.d/50-dotfiles-dir.conf'
grep -Fq "DOTFILES_DIR=$fixture" "${XDG_CONFIG_HOME}/environment.d/50-dotfiles-dir.conf" || fail '50-dotfiles-dir.conf missing expected DOTFILES_DIR'
succeeds bash "$fixture/bootstrap.sh" --dotfiles-only --platform omarchy --profile "$fixture/bootstrap/profile.json" --components nvim
[[ "$(grep -Fc '# dotfiles-bootstrap:dotfiles-dir:start' "${XDG_CONFIG_HOME}/dotfiles/env.sh")" == 1 ]] || fail 'rerun duplicated DOTFILES_DIR block'

# --doctor reports matching and mismatched DOTFILES_DIR cleanly.
succeeds env DOTFILES_DIR="$fixture" bash "$fixture/bootstrap.sh" --doctor --platform nixos --profile "$fixture/bootstrap/profile.json"
grep -Fq "[OK] DOTFILES_DIR: $fixture" "$TEST_DIR/run.log" || fail 'doctor did not confirm matching DOTFILES_DIR'
succeeds env DOTFILES_DIR="/tmp/elsewhere" bash "$fixture/bootstrap.sh" --doctor --platform nixos --profile "$fixture/bootstrap/profile.json"
grep -Fq '[WARNING] DOTFILES_DIR=/tmp/elsewhere differs from this checkout' "$TEST_DIR/run.log" || fail 'doctor did not warn on mismatched DOTFILES_DIR'

printf 'bootstrap fixtures: PASS\n'
