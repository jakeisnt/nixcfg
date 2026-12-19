# Reproducibility checklist

Goal: lose a machine, buy a new one, and get the same setup back from this
repository plus one root of trust, without hand-restoring anything.

The flake already builds a reproducible OS.  This lists what it does not yet
restore.  Machine-specific inventory lives in a private, untracked file.

## 1. Secrets

Rule: back up only what cannot be recreated.  A credential that a browser
login recreates needs a documented re-login, not a backup.

- [ ] Git hosting over HTTPS with `gh` as the credential helper, so SSH keys
      are not needed to clone and push
- [ ] Retire SSH keys that are no longer needed
- [x] Document re-login after install (README, installation step 6)
- [ ] Decide what happens to the GPG key: keep it in 1Password, or retire it
      and fix `signingkey` in `config/git/config`
- [x] `GNUPGHOME` is created private (`modules/shell/gnupg.nix`)
- [ ] Root of trust: one age key, kept in 1Password
- [ ] sops-nix for machine secrets
- [ ] SSH host keys, so a reinstalled host keeps its identity
- [ ] Tailscale: an auth key instead of the saved login

## 2. Data backups

- [ ] Restic (or similar) to off-site storage, keyed from the secrets above
- [ ] Confirm project directories are pushed git repositories
- [ ] Claude Code and Codex history (neither syncs local sessions to the
      cloud): Claude Code's `autoUploadSessions`, or include them in backups
- [ ] Manage Claude Code's `cleanupPeriodDays` (default 30 days) in Nix
- [ ] Database data, if any is worth keeping
- [ ] Test a restore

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
- [ ] Rehearse a full install in a VM, off the server: GitHub Actions has
      KVM.  disko's `installTest` cannot do it for `work` (fixed 4 GB test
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
- [ ] Archive and remove it
- [ ] Consider impermanence (wipe `/` at boot) so new drift is impossible
