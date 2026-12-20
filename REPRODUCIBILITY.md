# Reproducibility checklist

Goal: be sure a lost machine *could* be rebuilt from this repository,
backups and a password manager, and that no machine holds files nobody
knows about.  A rehearsed, fully automatic reinstall is not a goal for now.

The flake already builds a reproducible OS.  This lists what it does not yet
restore.  Machine-specific inventory lives in a private, untracked file.

## 1. Secrets

Rule: back up only what cannot be recreated.  A credential that a browser
login recreates needs a documented re-login, not a backup.

- [ ] Git hosting over HTTPS with `gh` as the credential helper, so SSH keys
      are not needed to clone and push
- [ ] Retire SSH keys that are no longer needed
- [x] Document re-login after install (README, installation step 6)
- [x] GPG key: unused (signing is off), kept only in backups; the stale
      `signingkey` and the unused `keys/jake.asc` removed
- [x] `GNUPGHOME` is created private (`modules/shell/gnupg.nix`)
- [x] Root of trust: 1Password.  It holds the backup credentials; nothing
      else needs a secret in this repository, so no sops-nix for now
- [x] SSH host keys: not backed up (kept out of the cloud on purpose); a
      reinstalled host gets new ones and clients update `known_hosts` once
- [x] Tailscale: log in again after install (README step 6), no auth key

## 2. Data backups

- [x] Nightly restic backup of the home directory to Cloudflare R2
      (`modules/services/backup.nix`); credentials in 1Password.  SSH
      private keys (no passphrase) are excluded and kept offline, encrypted
- [ ] Confirm project directories are pushed git repositories
- [x] Claude Code and Codex history: in the backup; Claude Code also
      mirrors sessions to claude.ai (`autoUploadSessions`)
- [ ] Manage Claude Code's `cleanupPeriodDays` (default 30 days) in Nix
- [x] Database data: development only, rebuilt from dumps in the backup
- [x] Test a restore (README step 6 documents it)

## 3. Dotfiles

- [x] Neovim config: its own repository, cloned when missing (`vim.nix`)
- [x] Doom Emacs config: cloned when missing (`emacs.nix`, unpinned)
- [x] SSH client config in `programs.ssh.extraConfig`
- [x] Global Claude instructions tracked in `config/claude/CLAUDE.md`
- [x] `p` built from the `pm` flake input, not `cargo install`
- [x] Stale configuration from uninstalled apps removed
- [x] Chrome's on-device AI model disabled by policy (`chromium-help.nix`)
- [ ] Decide on the seeded-mutable files (`gh/config.yml`, GIMP `menurc`)
- [ ] Remaining unmanaged app state: manage, back up, or accept losing it

## 4. Installation

- [x] README installation steps match the current flake
- [x] Declarative partitioning with disko (`hosts/work/disko.nix`, install
      time only; same labels as `hardware-configuration.nix`)
- [ ] disko layout for `xps`
- [ ] One-command install (nixos-anywhere or a custom installer ISO)
- [ ] Generate hardware config for new machines (nixos-facter)
- [ ] Rehearse a full install in a VM (not now), off the server: GitHub
      Actions has KVM.  disko's `installTest` cannot do it for `work` (fixed 4 GB test
      disks, 10-minute limit)

## 5. Pinning

- [x] No `builtins.getEnv`; the flake evaluates purely
- [x] No `--impure` or `pure-eval` overrides in `hey`, `flake-update` or
      `darwin-bootstrap`
- [x] wrangler pinned to an exact release
- [x] Tarball inputs are hash-locked in `flake.lock` (accepted)

## 6. Build cache

- [x] Accepted: a fresh machine may recompile what public caches lack

## 7. Stray state

- [x] Inventory state left by services no longer configured
- [x] Archive and remove it (moved to a quarantine folder first; delete it
      after a grace period)
- [x] Audit unmanaged files in `/etc` and `/root`
- [ ] [Impermanent root, then selective home persistence](IMPERMANENCE.md)
