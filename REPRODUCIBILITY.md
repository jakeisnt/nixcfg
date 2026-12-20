# Reproducibility checklist

Goal: lose this machine, buy a new one, and get exactly the same setup back
from this repository plus one root of trust, without hand-restoring anything.

The flake builds a reproducible OS already.  What it does not yet restore is
listed below, roughly in the order it should be fixed.

## 1. Secrets

Only `keys/jake.asc` (public) and `keys/password.hash` are in the repository.
Everything else lives on one disk.

Rule: back up only what cannot be recreated.  A credential you can get again
by logging in through a browser needs no backup, just a documented re-login.

### Re-login instead of backup

- [ ] GitHub over HTTPS through `gh` (`gh auth setup-git`), instead of SSH
      with `id_github`.  The checked-in `config/gh/config.yml` already says
      `https`; this machine's `hosts.yml` says `ssh`.  Recovery: `gh auth login`
- [ ] GitLab over HTTPS too (a credential helper or token), instead of
      `id_gitlab_2`
- [ ] Then retire the SSH keys: `id_rsa`, `id_github`, `id_gitlab`,
      `id_gitlab_2`.  Check what each still authenticates first (`id_rsa` is
      the key `xps` authorizes in `modules/services/ssh.nix`)
- [ ] Document the re-login steps in the README: `gh`, gcloud, 1Password,
      Claude, Codex, Tailscale

### GPG

- [ ] Find out whether the key still exists.  `gpg` lists no secret keys on
      `work`, and commit signing is off (`gpgsign = false`), though
      `config/git/config` names `signingkey = 1EB278CFEE0A2F49`
- [ ] If it exists and anything is encrypted to it, store it in 1Password;
      otherwise drop `signingkey` and `keys/jake.asc`

### Machine secrets (cannot be recreated by logging in)

- [ ] Choose the root of trust: one age key, kept in 1Password.  The
      1Password Emergency Kit is the only thing kept offline
- [ ] Add sops-nix
- [ ] SSH host keys, so a reinstalled host keeps its identity
- [ ] Tailscale: an auth key instead of the saved login in `/var/lib/tailscale`

## 2. Data backups

No backup module exists.

- [ ] Restic (or borg) to off-site storage, keyed from the secrets above
- [x] Home projects: `~/improvin`, `~/wiki`, `~/kitchen`, `~/pm`, `~/uln` are
      all git repositories with nothing uncommitted or unpushed (2026-12-19).
      Recheck before relying on it; anything new in `~` needs the same
- [ ] PostgreSQL data in `/var/lib/postgresql`
- [ ] `~/.claude`
- [ ] Test a restore

## 3. Unmanaged dotfiles

Most of `~/.config` is not deployed by Home Manager.

- [x] Neovim config: its own repository (`jakeisnt/vimrc`); `vim.nix` clones
      it over HTTPS when missing and sets the push URL to SSH
- [x] `~/.ssh/config`: its GitLab block is now `programs.ssh.extraConfig` in
      `hosts/personal.nix`.  Delete `~/.ssh/config` once rebuilt
- [x] `~/.claude/CLAUDE.md`: tracked as `config/claude/CLAUDE.md`, linked
      by `modules/dev/ai.nix` (writable, so `/memory` edits land in the repo)
- [x] `~/.cargo/bin/p`: built from the `pm` flake input in `nushell.nix`;
      `~/.cargo/bin` dropped from `PATH`.  Delete `~/.cargo/bin/p` once rebuilt
- [x] `~/.local/bin/launch`: a broken 2022 binary; deleted (2026-12-19)
- [x] Flatpak: no apps installed
- [x] Doom Emacs: `emacs.nix` clones `doom.d` over HTTPS (module disabled;
      the clones are still unpinned)
- [ ] Decide on the seeded-mutable files (`gh/config.yml`, GIMP `menurc`)
- [ ] Audit the rest of `~/.config`: manage, sync, or accept losing each

## 4. Installation

- [x] README installation steps match the current flake (2026-12-19)
- [ ] Declarative partitioning with disko
- [ ] One-command install (nixos-anywhere or a custom installer ISO)
- [ ] Generate hardware config for new machines (nixos-facter)
- [ ] Rehearse a full install in a VM

## 5. Pinning

- [x] Remove `builtins.getEnv "THEME"` from `modules/themes/default.nix`
- [x] Remove `builtins.getEnv "DARWIN_USER"` from `lib.nix`; the Mac user is
      now `user.name` in `hosts/darwin/mac/default.nix`
- [x] Drop `--impure` and `pure-eval no` from `hey`, `flake-update` and
      `darwin-bootstrap`
- [x] Pin wrangler to an exact release (`wrangler@4.176.0`)
- [x] `rex` and `determinate` tarball inputs are hash-locked in `flake.lock`
      (accepted: a rebuild fails, rather than changes, if they disappear)

## 6. Build cache

- [x] Accepted: a fresh machine may recompile anything not in public caches

## 7. Stray state

State left behind by services no longer in the configuration.

- [x] Inventory leftovers in `/var/lib` (table below, 2026-12-19)
- [ ] Archive them before deleting anything (needs sudo; keeps owners and
      modes, so `tar -xpf` into `/var/lib` restores exactly):

      sudo tar --zstd -cpf /home/jake/var-lib-leftovers-2026-12-19.tar.zst \
        -C /var/lib docker containerd cni kubernetes kubelet etcd cfssl \
        rancher hass matter-server private housing-agent dhclient dhcpcd iwd
      sudo chown jake /home/jake/var-lib-leftovers-2026-12-19.tar.zst

- [ ] Inspect the archive (`tar -tvf`).  Check `private` closely: it holds
      DynamicUser state for any service, live ones included, not only
      `matter-server`
- [ ] Copy the archive off this machine if anything in it matters
- [ ] Delete only the directories confirmed dead
- [ ] Consider impermanence (wipe `/` at boot) so new drift is impossible

Leftovers found on `work` (2026-12-19):

| Path | Last changed | Origin |
| --- | --- | --- |
| `docker`, `containerd`, `cni` | 2023 | Docker, replaced by Podman |
| `kubernetes`, `kubelet`, `etcd`, `cfssl`, `rancher` | Feb 2023 | Old Kubernetes/k3s experiment (`rancher` is 265 MB) |
| `hass`, `matter-server`, `private` | Oct–Dec 2026 | Home Assistant, removed 2026-12-10 (90e40554); never configured, so no state worth keeping |
| `housing-agent` | Sep 2026 | Empty; no module references it |
| `dhclient`, `dhcpcd`, `iwd` | 2021–2022 | Old networking; NetworkManager owns it now |
| `machines`, `portables`, `misc` | 2021–2022 | Empty systemd defaults; harmless |

`containers` is Podman's live storage and must stay.
