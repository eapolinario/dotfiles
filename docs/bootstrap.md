# Bootstrap a machine from a public clone

This runbook restores the repository credentials and applies one platform profile.
It assumes only Git, Bash, network access, and a supported installed OS. It never
requires Dropbox, copying private key files by hand, or GitHub SSH access for the
initial clone.

The HTTPS clone and first commands are:

```sh
git clone https://github.com/eapolinario/dotfiles.git
cd dotfiles
./bootstrap.sh --dry-run
./bootstrap.sh --doctor --platform auto
./bootstrap.sh --platform auto
./bootstrap.sh --doctor --platform auto
```

Use `--dry-run` before every first run. `--doctor` and `--dry-run` are read-only:
they do not install packages, change the vault, import keys, unlock git-crypt,
create directories, download files, activate services, or write configuration.
No secret value is stored in the profile. Fill `bootstrap/profile.json` with
unambiguous Bitwarden item IDs or exact item names and SHA-256 public-key
fingerprints. Never put private keys, passphrases, `BW_SESSION`, or tokens in Git,
command arguments, shell history, or logs.

## Confirm the target before changing it

Start with the fresh agent checklist:

1. Confirm the control and target machines, OS, architecture, shell, checkout
   path, and desired profile/components.
2. Confirm that this checkout is the one that will be changed.
3. Run `./bootstrap.sh --dry-run --platform <name>` for the proposed target.
4. Run `./bootstrap.sh --doctor --platform <name>` and install only blocked
   required dependencies using the matrix below.
5. Approve any desktop Bitwarden GUI unlock/MFA/authorization prompt.
6. Run the apply command on the target. For NixOS, prepare/check is the default;
   switching requires `--apply-nixos --confirm-nixos --nixos-host <host>`.

Do not assume that the machine described in this checkout's NixOS host metadata,
or the machine running this agent, is the target. Do not install desktop components
on a headless host. Do not run `nixos-anywhere`, `nixos/deploy.sh`, or `make deploy`
from bootstrap.

## Common entrypoints

| Command | Purpose |
| --- | --- |
| `./bootstrap.sh --help` | Print all modes and overrides. |
| `./bootstrap.sh --dry-run --platform omarchy` | Read-only Omarchy plan. |
| `./bootstrap.sh --doctor --platform omarchy` | Read-only Omarchy prerequisite report. |
| `./bootstrap.sh --platform omarchy --credentials-only` | Vault/GPG/SSH setup and git-crypt unlock only. |
| `./bootstrap.sh --platform omarchy --dotfiles-only` | Platform installer only; no vault or key access. |
| `./bootstrap.sh --components doom,nvim --platform omarchy` | Apply selected Omarchy components. |
| `./bootstrap.sh --ssh-mode desktop --platform omarchy` | Use the Bitwarden desktop SSH agent. |
| `./bootstrap.sh --ssh-mode local --platform omarchy` | Explicit protected private-key restore alternative. |
| `./bootstrap.sh --ssh-check --ssh-host github.com --platform omarchy` | Opt-in isolated GitHub SSH smoke check. |
| `./bootstrap.sh --gpg-smoke --platform omarchy` | Opt-in GPG encrypt/decrypt/sign/verify checks. |
| `./bootstrap.sh --list-vault-items` | Read-only Vault item ID/name/type listing; never prints item fields. |
| `./bootstrap.sh --set-vault-ref gpg=EXACT-NAME` | Set the exact public GPG Secure Note reference in the profile. |
| `./bootstrap.sh --set-vault-ref ssh.github=EXACT-NAME` | Set the exact public SSH item reference for the `github` role. |
| `./bootstrap.sh --platform nixos --nixos-host fusion-vm` | Prepare/check NixOS, never switch. |
| `./bootstrap.sh --platform nixos --nixos-host fusion-vm --apply-nixos --confirm-nixos` | Explicit NixOS switch; still never run first-install/deploy. |

Component lists use the platform installers' own names. Omarchy names are
`doom`, `authinfo`, `hypr`, `ghostty`, `herdr-app`, `nvim`, `copilot`, `claude`,
`pi`, `grasp`, and optional `downloads-cleanup`. macOS components use package names
from `macos/install.sh` (`aerospace`, `ghostty`, `pip`, `sketchybar`, `tmux`, plus
the shared Stow components). An explicit NixOS host is required for apply mode.

## Credential profile and item rules

`bootstrap/profile.json` is public metadata, not a secret store. It may contain:

- Bitwarden item IDs or exact item names;
- the GPG primary fingerprint and authorized full fingerprints;
- custom Secure Note field names;
- one SSH item per explicit host/role;
- the SHA-256 public-key fingerprint for each SSH key;
- trusted SSH host-key fingerprints from an operator-approved source;
- an explicit SSH desktop socket or the desktop-agent mode.

Bitwarden item resolution rejects missing and ambiguous exact-name matches. It
never guesses a key's scope from its item name. A key may serve several hosts,
but each profile entry must state the host and expected public fingerprint.

Fill real references on the target without copying any secret fields:

```sh
./bootstrap.sh --list-vault-items
./bootstrap.sh --set-vault-ref gpg=EXACT-GPG-ITEM-NAME
./bootstrap.sh --set-vault-ref ssh.github=EXACT-GITHUB-ITEM-NAME
./bootstrap.sh --dry-run --profile bootstrap/profile.json
```

`--list-vault-items` synchronizes the CLI vault and prints only item IDs, names,
and item types. `--set-vault-ref` mutates only public profile metadata and never
copies item fields: passing a Bitwarden item UUID stores it in `item_id`
(recommended to avoid exposing descriptive item names), while passing an exact
item name stores it in `item_ref`. Unless `--profile PATH` is passed explicitly,
`--set-vault-ref` writes to an untracked local override at
`${XDG_CONFIG_HOME:-$HOME/.config}/dotfiles/bootstrap-profile.json` (auto-loaded
on subsequent runs) so the repository working tree stays clean for
`git-crypt unlock`. Do not put item contents, passphrases, or `BW_SESSION` in
chat, logs, or the profile.

GPG entries must be Bitwarden Secure Notes containing `Private key`, `Public
key`, and `Passphrase` fields (field names are configurable). The private/public
primary fingerprints and the profile fingerprint must agree before import.

SSH Login items and passphrase-protected SSH Secure Notes are handled separately:

- desktop mode uses the public key only and requires a running Bitwarden desktop
  SSH agent/socket; GUI authorization is manual;
- local mode restores the private key to `$DOTFILES_SSH_DIR` or `$HOME/.ssh` at
  mode `0600`, directory `0700`, derives/validates the public fingerprint, and
  never rewrites an existing conflicting private key;
- isolated SSH smoke checks set `IdentitiesOnly`, disable password/KBI auth, use
  strict host-key checking, and never use fallback local keys or password auth.

Never use `ssh-keyscan` output as trust. Accept unknown GitHub or non-GitHub host
keys only after comparing them with a trusted operator-provided fingerprint.

## NixOS path distinction

A NixOS bootstrap run does not call `nixos-anywhere` or `nixos/deploy.sh`.
The `nixos/` checkout remains the source. The credential keyring remains at
`GNUPGHOME` (`$HOME/.gnupg` by default). SSH state remains at `DOTFILES_SSH_DIR`
(if set) or `$HOME/.ssh`. The Nix store is never used for a secret payload.
Before apply, run:

```sh
cd nixos
make check
make eval-hosts
make build-host HOST=<host>
```

Switch only after those checks, with explicit machine and confirmation:

```sh
cd ..
./bootstrap.sh --platform nixos --nixos-host <host> --apply-nixos --confirm-nixos
```

## Minimal bootstrap prerequisites by platform

Bootstrap scripts never invoke `sudo` or maintain a full desktop package manifest
on Omarchy. Install only the minimal credential + linking prerequisites using
your platform's native mechanism, then resume `./bootstrap.sh`:

- **Omarchy (Arch Linux)** — stock Omarchy 4.6 already ships `git`, `bash`, `jq`,
  `gnupg`, `pinentry`, and `openssh`; install the remaining minimal set using
  Arch `extra` plus `bitwarden-cli-bin` (avoiding `extra/bitwarden-cli`, whose
  `nodejs-lts-jod` dependency conflicts with Omarchy's `nodejs`):
  ```sh
  sudo pacman -S --needed stow git-crypt bitwarden
  yay -S --needed bitwarden-cli-bin
  ```
  *(Alternatively, download the official standalone `bw` Linux binary from
  https://bitwarden.com/download/ and place it on `PATH`.)*
- **macOS (Homebrew)** — install minimal CLI tools + Bitwarden Desktop app:
  ```sh
  brew install stow jq gnupg pinentry-mac git-crypt bitwarden-cli
  brew install --cask bitwarden
  ```
- **NixOS (already-installed system)** — persistent tools live in
  `nixos/home/eduardo/default.nix`; on a fresh host before the first switch, run
  credential recovery inside an ephemeral `nix shell`:
  ```sh
  nix shell nixpkgs#jq nixpkgs#gnupg nixpkgs#git-crypt nixpkgs#bitwarden-cli
  ```

`./bootstrap.sh --doctor --platform <name>` dynamically computes and prints the
exact command above filtered to whatever is actually missing on the target,
separating required minimal prerequisites from optional dotfile component runtimes.

## Per-platform installation matrix

The matrix reports the destination as distinct from the package source. Run
package installs on the confirmed target, with the shown working directory.
`sudo` below is an administrator action only; bootstrap scripts never invoke
`sudo` themselves. Replace an official package name if a distribution-specific
package is named differently, and verify before continuing.

| Platform/prerequisite or component | Required/optional | Supported package or official source | Target install command | Machine and working directory | Destination | Privilege | Safe verification | Resume bootstrap |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Git, Bash, core tools | Required baseline | OS packages or Xcode Command Line Tools on macOS | Omarchy: `sudo pacman -S --needed git bash coreutils findutils openssh`; macOS: `xcode-select --install && brew install git openssh bash`; NixOS: include in NixOS/home packages or use `nix shell nixpkgs#git nixpkgs#bash` | Target; repository parent on Omarchy/macOS, existing NixOS checkout on NixOS | `/usr/bin` or Nix store/profile | Administrator on Arch/macOS package install | `git --version && bash --version && ssh -V` | `./bootstrap.sh --dry-run && ./bootstrap.sh --doctor` |
| Network access | Required baseline | Platform DNS/firewall | Configure DNS/TLS access to GitHub and Bitwarden | Target; no checkout required | System network configuration | Administrator for network/firewall changes | `git ls-remote https://github.com/eapolinario/dotfiles.git HEAD` | `git clone https://github.com/eapolinario/dotfiles.git` |
| GNU Stow | Omarchy/macOS dotfiles | Omarchy: `stow`; macOS: Homebrew `stow` | Omarchy: `sudo pacman -S --needed stow`; macOS: `brew install stow` | Target; repo root for apply | `/usr/bin/stow` or Homebrew prefix | Administrator/package manager approval | `stow --version && ./bootstrap.sh --dry-run --platform <name>` | `./bootstrap.sh --platform <name> --dotfiles-only` |
| jq | Required for profile/vault JSON | Omarchy: `jq`; macOS: Homebrew `jq`; NixOS: `jq` package | Omarchy: `sudo pacman -S --needed jq`; macOS: `brew install jq`; NixOS: `nix shell nixpkgs#jq` | Target; repo root | System/Nix store and PATH | Package install approval | `jq --version && jq -e . bootstrap/profile.json >/dev/null` | `./bootstrap.sh --doctor --platform <name>` |
| Bitwarden CLI `bw` | Credentials | Omarchy: AUR `bitwarden-cli-bin` or official standalone release (avoid `extra/bitwarden-cli`, which conflicts with Omarchy's `nodejs` via `nodejs-lts-jod`); macOS: Homebrew `bitwarden-cli`; NixOS: `pkgs.bitwarden-cli` | Omarchy: `yay -S --needed bitwarden-cli-bin` (or official Linux `bw` zip from https://bitwarden.com/download/); macOS: `brew install bitwarden-cli`; NixOS: `nix shell nixpkgs#bitwarden-cli` (already in `nixos/home/eduardo/default.nix`) | Target; repo root for apply | `bw` binary on PATH | Package/desktop install approval | `bw --version && bw status` (status only; do not print session) | `./bootstrap.sh --platform <name> --credentials-only` |
| Bitwarden desktop app/SSH agent | Recommended for SSH | Omarchy: Arch `extra/bitwarden`; macOS: Homebrew cask `bitwarden`; NixOS: `pkgs.bitwarden-desktop` | Omarchy: `sudo pacman -S --needed bitwarden`; macOS: `brew install --cask bitwarden`; NixOS: `pkgs.bitwarden-desktop` in NixOS/home config; then enable SSH agent in Settings | Target graphical desktop; no Nix store or repo secret is used | Desktop app data plus selected SSH-agent socket (`~/.bitwarden-ssh-agent.sock`) | GUI owner approval plus desktop authorization | `ls -la ~/.bitwarden-ssh-agent.sock` (or `BITWARDEN_SSH_AGENT_SOCKET`) after enabling SSH Agent | `./bootstrap.sh --ssh-mode desktop --platform <name> --credentials-only` |
| GnuPG + pinentry | Required GPG | Omarchy: `gnupg`; macOS: `brew install gnupg`; NixOS: `gnupg` home package | `sudo pacman -S gnupg pinentry`; macOS: `brew install gnupg pinentry-mac`; NixOS: package plus `gnupg` home package | Target; repo root | `GNUPGHOME` (`$HOME/.gnupg` by default), gpg-agent/pinentry | Package install approval; keyring remains user-owned | `gpg --version && gpg --list-secret-keys --with-colons` (no key contents) | `./bootstrap.sh --gpg-smoke --platform <name> --credentials-only` |
| git-crypt | Required repo secrets | Omarchy: `git-crypt`; macOS: `brew install git-crypt`; NixOS: `git-crypt` home package | Omarchy: `sudo pacman -S git-crypt`; macOS: `brew install git-crypt`; NixOS: already in home packages | Target; checkout root | Fixed `.git-crypt/` key plus working-copy authinfo; GPG keyring is separate | Package install approval; no sudo for unlock | `cd <checkout> && git-crypt status` and verify the authinfo fixed header is not `GITCRYPT` | `./bootstrap.sh --platform <name> --credentials-only` |
| Desktop/agent shell integration | Recommended | Platform shell `.bashrc`, `.zshrc`, or XDG config | Bootstrap writes only marked blocks in `$DOTFILES_SSH_DIR/config`, `${XDG_CONFIG_HOME:-$HOME/.config}/dotfiles/ssh-agent.env`, `${XDG_CONFIG_HOME:-$HOME/.config}/dotfiles/env.sh` (`DOTFILES_DIR`), and (on Omarchy) `${XDG_CONFIG_HOME:-$HOME/.config}/environment.d/{50-dotfiles-dir,60-bitwarden-ssh-agent}.conf`. On NixOS, `DOTFILES_DIR` is declared in `home.sessionVariables` and Nushell (`nixos/flake.nix` `dotfilesDir`). | Target graphical shell; checkout root when rerunning | SSH user config, env files, no vault secret | User-owned config approval | `source ${XDG_CONFIG_HOME:-$HOME/.config}/dotfiles/env.sh && printf '%s\n' "$DOTFILES_DIR"` and `source ${XDG_CONFIG_HOME:-$HOME/.config}/dotfiles/ssh-agent.env && ssh -G github.com | grep -i identity` | Rerun `./bootstrap.sh --ssh-mode desktop --platform <name> --credentials-only` |
| Local SSH private-key alternative | Optional explicit | OpenSSH `ssh-keygen`, `ssh-add`; desktop agent not required | Omarchy: system OpenSSH; macOS: `brew install openssh`; NixOS: system package or home package | Target; repo root | `$DOTFILES_SSH_DIR` or `$HOME/.ssh`; private mode `0600`, dir `0700` | User-owned keyring/config approval | `ssh-keygen -E sha256 -lf ~/.ssh/<filename>.pub` and `ssh-keygen -y -f ~/.ssh/<filename>` only on the target | Rerun with `--ssh-mode local --credentials-only` |
| Omarchy/Hyprland/Ghostty/Herdr runtimes | Selected components | Official Omarchy packages plus upstream app packages | Use `./omarchy/install.sh --doctor` first; `--dry-run` second; package installs are explicitly approved outside bootstrap | Target Omarchy; repo root | XDG config under `$XDG_CONFIG_HOME` or `~/.config` | Package/admin approval per component | `./omarchy/install.sh --doctor --only <components>` | `./bootstrap.sh --platform omarchy --components <components>` |
| Doom Emacs | Optional component | Official Doom Emacs bootstrap | Use `./omarchy/install.sh --only doom --dry-run` then package/app install per `--doctor`; macOS: Emacs Plus or equivalent from `macos/Brewfile` | Target; repo root | `$XDG_CONFIG_HOME/doom` or `~/.config/doom` | User/config approval | `emacs --version && doom --version` | `./bootstrap.sh --platform <name> --components doom` |
| Neovim/LazyVim | Optional component | Official Neovim package plus LazyVim bootstrap | Omarchy/macOS/Nix: install Neovim through `pacman`/Brew/Nix/home package, then rerun the selected installer | Target; repo root | `$XDG_CONFIG_HOME/nvim` | User config approval | `nvim --headless -u NONE +'quit'` | `./bootstrap.sh --platform <name> --components nvim` |
| Agent CLIs | Optional | Official agent releases/package managers (Copilot CLI, Claude, pi) | `./bootstrap.sh --platform <name> --components copilot,claude,pi` after the binaries are installed | Target; repo root | `~/.copilot`, `~/.claude`, `~/.pi/agent` or platform equivalent | User config approval | `copilot --version && claude --version && pi --version`, only if selected | Rerun with same `--components` |
| macOS `brew bundle` | macOS dotfiles runtime set | Official Homebrew: https://brew.sh/ | `/bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"` then `brew bundle --file macos/Brewfile` | Target macOS; repo root | Homebrew prefix; app data and user config as listed in Brewfile/installer | Administrator approval for Homebrew and casks | `cd macos && brew bundle check` | `./bootstrap.sh --platform macos --dotfiles-only` |
| Nix + flakes | Required NixOS | Official NixOS/Nix package set and repository flake.lock | Use an already-installed NixOS system; no first-install/bootstrap disk provisioning | Target NixOS; `<checkout>/nixos` | Nix store and home-manager links | Switch/build may require administrator; make check does not switch | `cd nixos && make eval-hosts && make build-host HOST=<host>` | `./bootstrap.sh --platform nixos --nixos-host <host>` |
| NixOS host apply | Optional explicit | `nixos-rebuild` or `nh` as in `nixos/Makefile` | `cd nixos && make switch HOST=<host>` only after explicit confirmation | Target NixOS; `<checkout>/nixos` | `/nix/store`, `/run/current-system`, selected host configuration | Administrator/sudo through make target | `cd nixos && make print-default-host && make build-host HOST=<host>` | `./bootstrap.sh --platform nixos --nixos-host <host> --apply-nixos --confirm-nixos` |

## SSH setup and verification

Desktop mode:

1. Install and sign into the official Bitwarden desktop app.
2. Enable and start the desktop SSH agent.
3. Approve the GUI authorization prompt when SSH asks for a key.
4. Set `BITWARDEN_SSH_AGENT_SOCKET` only if the profile socket is not auto-detected.
5. Run `./bootstrap.sh --platform <name> --credentials-only --ssh-mode desktop`.
6. Source `${XDG_CONFIG_HOME:-$HOME/.config}/dotfiles/ssh-agent.env` or restart
   the shell; confirm `ssh-add -l` only by using the agent on the target.

Local mode:

1. Set `DOTFILES_SSH_DIR` if the restore must not use `$HOME/.ssh`.
2. Keep private mode `0600` and directory mode `0700`.
3. Put the exact public-key fingerprint in the profile.
4. Run `./bootstrap.sh --platform <name> --credentials-only --ssh-mode local`.
5. Use `ssh-keygen -E sha256 -lf <public-file>` to verify the public fingerprint.
6. For an encrypted backup, provide the passphrase via the Bitwarden field. The
   script uses an askpass fd/file and never accepts it on a command argument.

Network checks are opt-ins:

```sh
./bootstrap.sh --platform <name> --ssh-check --ssh-host github.com
./bootstrap.sh --platform <name> --ssh-check --ssh-host host.example.invalid --ssh-command true
```

GitHub `ssh -T` normally exits status `1` on success. A non-GitHub check should
use a host you control and a harmless command. Unknown host keys require a
trusted fingerprint, never blind `ssh-keyscan`.

## GPG, git-crypt, and authinfo

The profile GPG item must contain protected private-key armor, public-key armor,
and the passphrase. Bootstrap verifies public/private fingerprints, tests the
passphrase with an isolated keyring, imports only into `GNUPGHOME`, and runs
`git-crypt unlock` from the checkout root.

Verify without showing credential contents:

```sh
gpg --homedir "${GNUPGHOME:-$HOME/.gnupg}" --list-secret-keys --with-colons
git -C . rev-parse --git-dir >/dev/null
( cd . && git-crypt status | grep -v '^.*/.*    ' >/dev/null )
head -c 10 common/authinfo/.authinfo | od -An -tx1
```

The third line must not show `00474954435259505400` (the fixed `GITCRYPT` header).
Do not print authinfo itself. Rerun the platform installer with `--require-secrets`
for a credentials-required dotfiles run.

## Rerun, conflicts, and recovery

- Re-run `--dry-run` after profile or component changes.
- Existing SSH/GPG configuration and keys are preserved; conflicts fail instead
  of overwriting them. On macOS, an existing regular `~/.authinfo` is moved to a
  private `~/.authinfo.backup.*` directory before Stow runs, so the previous
  credential file can be restored from `RESTORE.tsv`.
- Managed SSH config/env blocks are marked and replaced idempotently.
- Temporary GPG/SSH files are mode `0600`/`0700` and removed on success, failure,
  and interruption; pre-existing credentials are not removed.
- `git-crypt unlock` can be rerun safely; a fixed-header authinfo means locked.
- Existing authinfo is not overwritten by a missing or locked secret source.
- NixOS reruns prepare/check unless `--apply-nixos --confirm-nixos` is supplied.

If a dependency or vault item is blocked, rerun `--doctor`, install/fix only the
reported row, and resume with the exact command printed for that row. Manual
Bitwarden or desktop authorization may require the GUI to remain open; no secret
prompt should be pasted into chat or the terminal command line.

### Troubleshooting IPv4-only networks and VMs (`bw` `FetchError`)

On IPv4-only NAT networks (such as a local libvirt `virbr0` VM) where DNS still
returns IPv6 (`AAAA`) records for `bitwarden.com`, `bw` can fail with
`FetchError: ... ETIMEDOUT`. Verify with `curl -4` vs `curl -6` against
`https://identity.bitwarden.com/`. If IPv4 succeeds while IPv6 fails:

- On **NixOS** (where `nixpkgs#bitwarden-cli` wraps native Node), set
  `export NODE_OPTIONS=--dns-result-order=ipv4first` (no `sudo` required).
- On **Omarchy** (where `bitwarden-cli-bin` is a standalone `pkg` binary that
  ignores `NODE_OPTIONS`), prefer IPv4 in `/etc/gai.conf`
  (`precedence ::ffff:0:0/96  100`) or disable IPv6 on the IPv4-only guest
  interface before rerunning `./bootstrap.sh`.
