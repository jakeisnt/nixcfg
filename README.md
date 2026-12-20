[![Made with Doom Emacs](https://img.shields.io/badge/Made_with-Doom_Emacs-blueviolet.svg?style=flat-square&logo=GNU%20Emacs&logoColor=white)](https://github.com/hlissner/doom-emacs)
[![NixOS 26.05](https://img.shields.io/badge/NixOS-v26.05-blue.svg?style=flat-square&logo=NixOS&logoColor=white)](https://nixos.org)

Started as a fork of [hlissner's dotfiles](https://github.com/hlissner/dotfiles), but different design decisions have been made to differentiate the two since.

## System goal

**Every reboot should bring me back to the environment I chose, with my
work intact and the day's temporary changes gone.** A fresh install should
look and behave the same after restoring my data and signing back in, with
as little manual setup as possible.

Nix defines the environment. Every file that needs to survive a reboot
has an explicit place to live. Everything I can't recreate has an
independent backup.

On NixOS, the plan is to make the root filesystem disposable first, then
apply the same rule to the home directory, one application at a time.
See the [impermanence plan](IMPERMANENCE.md) and the
[reproducibility checklist](REPRODUCIBILITY.md) for what remains.

## Supported systems

This flake actively supports these machines and build targets:

- `work` — Framework laptop running NixOS
- `xps` — Dell XPS 9370 running NixOS
- `mac` — Apple Silicon Mac running nix-darwin

The shared modules in `modules/` are maintained for these hosts. Hosts opt into
the desktop, shell, development, media, hardware, and service modules they need;
the active combinations are documented in [`hosts/README.md`](hosts/README.md).

The supported configurations can be audited with:

``` sh
hey check
```

This evaluates every host and builds the targets supported by the current OS.

### macOS

The Darwin target currently supports Apple Silicon and uses `mac` regardless of
the Mac's computer name. On a fresh checkout, install Nix, then run:

``` sh
curl -fsSL https://raw.githubusercontent.com/jakeisnt/nixcfg/main/bin/darwin-bootstrap | python3
```

That command installs Nix if necessary, downloads the configuration into
`~/.config/nixcfg`, and activates it. Run the same command again to re-activate
from that checkout. If an existing Nix installation has a mismatched `nixbld`
group ID, repair it deterministically with:

``` sh
./bin/darwin-bootstrap --repair-nix
```

The repair asks for confirmation before uninstalling Nix. Automation must use
`--repair-nix --yes` explicitly.

The Darwin user is declared by `user.name` in `hosts/darwin/mac/default.nix`.
The bootstrap stops if it differs from the account running the command; set it
to your short username, commit, and rerun.

Set `DOTFILES` when the checkout is not the script's parent directory, or set
`DARWIN_TARGET` when adding another Darwin host. After activation, use
`hey build`, `hey rebuild`, and `hey check`. Existing Homebrew packages and
services are intentionally left untouched until their Nix replacements have
been verified.

## AirPlay discovery

On hosts with AirPlay mirroring enabled, choose **AirPlay Receiver** in the
application launcher (`drun`), or run `airplay-receiver`. Both start the same
receiver service, so launching it repeatedly does not create extra receivers.
It also starts automatically with Sway. Each incoming video window is focused
and fullscreened; disconnecting closes the window and leaves the receiver
listening for the next device. Stop listening with `systemctl --user stop uxplay`.

Hosts with the AirPlay sender or receiver module enabled install `airplay-scan`.
After rebuilding, run `airplay-scan` to discover AirPlay and RAOP audio services,
or `airplay-scan --interface wlp170s0 --seconds 20 --json` for structured output.
The interface is optional; the default scan lasts 12 seconds.

The command requires a running Avahi daemon and reports names, addresses, ports,
and advertised TXT metadata. Discovery does not guarantee playback compatibility.
An empty scan can mean receivers are asleep or mDNS is blocked by the network.
From the checkout, use `bun bin/airplay-scan.ts` with `avahi-browse` and GNU
`timeout` on PATH. Run its tests with `bun test ./bin/airplay-scan.ts`.

## Installation

For a configuration-only audit, use `nix flake check --all-systems --no-build`.
What a fresh install does not yet restore (secrets, data, unmanaged dotfiles)
is tracked in [`REPRODUCIBILITY.md`](REPRODUCIBILITY.md).

### NixOS

1. Write the [NixOS minimal ISO](https://nixos.org/download/#nixos-iso) to a
   USB drive, boot it, and connect to the network (`nmtui` for Wi-Fi).
   Then become root and enable flakes for this shell:

   ``` sh
   sudo -i
   export NIX_CONFIG="experimental-features = nix-command flakes"
   ```

2. Clone this repository.  Use HTTPS: the SSH keys are not on the machine
   yet.

   ``` sh
   nix-shell -p git --run 'git clone https://github.com/jakeisnt/nixcfg /tmp/nixcfg'
   cd /tmp/nixcfg
   host=work   # the host to install
   ```

3. **New hardware only:** add a host.  Its directory name is its hostname.

   ``` sh
   mkdir hosts/$host
   cp hosts/work/{default,disko}.nix hosts/$host/
   echo '{ }' > hosts/$host/hardware-configuration.nix   # generated in step 4
   git add hosts/$host   # flakes ignore untracked files
   ```

   Edit `default.nix`: the hostname and modules, and drop or copy the
   `server.nix` and `desktop.nix` imports, which are `work`'s roles.  Set the
   disk's `device` in `disko.nix` (from `lsblk`).  Reinstalling an existing
   host skips this step.

4. Partition, format and mount the disk with the host's `disko.nix`.  This
   **erases the disk** it names.  The script comes from the flake's locked
   disko, and it mounts everything under `/mnt`:

   ``` sh
   nix build .#nixosConfigurations.$host.config.system.build.diskoScript
   ./result
   ```

   On a new host, generate its hardware configuration now:

   ``` sh
   nixos-generate-config --root /mnt --show-hardware-config \
     > hosts/$host/hardware-configuration.nix
   git add hosts/$host
   ```

   Replace its `by-uuid` paths with the labels in `disko.nix` (`nixos`,
   `boot`, `swap`), so a reformat needs no config change.  Then move the
   checkout into the new system:

   ``` sh
   mkdir -p /mnt/etc && cp -a /tmp/nixcfg /mnt/etc/nixos
   ```

5. Install.  User and root passwords come from `keys/password.hash`, so skip
   the root password prompt.  The extra cache supplies Determinate Nix, which
   the installer's Nix is not yet configured to fetch.

   ``` sh
   nixos-install --no-root-passwd --flake /mnt/etc/nixos#$host \
     --option extra-substituters https://install.determinate.systems \
     --option extra-trusted-public-keys \
       cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM=
   chown -R 1000:root /mnt/etc/nixos
   reboot
   ```

6. After logging in, restore what the flake does not hold yet.  Keys come
   first, because the rest is fetched with them:

   1. **1Password:** sign in to the desktop app with the Emergency Kit.
   2. **Home directory, including GPG keys:** on hosts with
      `modules.services.backup`, put the lines of the 1Password item
      "restic backup" (with this hostname at the end of
      `RESTIC_REPOSITORY`) in `/etc/restic/home.env`, mode 0600, then
      restore the latest snapshot in place:

      ``` sh
      sudo restic-home restore latest --target /
      ```

      Login tokens and SSH private keys are not in the backup.  The steps
      below recreate the tokens; the SSH keys come from their offline,
      age-encrypted archive (passphrase in 1Password):

      ``` sh
      age -d keys-*.tar.age | tar -C ~ -xf - .ssh
      ```
   3. **Tailscale:** `sudo tailscale up --ssh`, then approve the machine in the
      admin console.  A reinstalled `work` gets a new tailnet identity, so
      remove the old entry.
   4. **GitHub:** `gh auth login` (browser, SSH protocol).
   5. **Google Cloud:** `gcloud auth login` and
      `gcloud auth application-default login`.
   6. **Claude Code and Codex:** run `claude` and `codex` once each and log in.
   7. **Chrome:** sign in to sync bookmarks, passwords and extensions.

   Then point the checkout at SSH, commit any new host, and push:

   ``` sh
   cd /etc/nixos
   git remote set-url origin git@github.com:jakeisnt/nixcfg.git
   hey rebuild
   ```
