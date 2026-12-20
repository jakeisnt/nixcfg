# How far is work from impermanence?

Assessment as of 2026-12-20. This is a proposed design for `work`. The
running machine still keeps its entire root filesystem across boots.

The evaluated system output matched the running generation at the audit.
That answers “can Git describe the OS we run?” The open question is
“what breaks if every undeclared write since the last boot disappears?”

## The distance

| Layer | Today | Remaining work |
| --- | --- | --- |
| System definition | Locked flake, declarative accounts, Home Manager, tracked install instructions | Keep the checkout available during activation. Pin external editor checkouts where exact versions matter. |
| Storage | One ext4 root contains home, Nix and service data. Only the EFI partition mounts separately among these system paths. | Choose and implement a disposable root and durable mounts. This is the largest migration risk. |
| Boot | Normal persistent root. No reset hook or persistence module. | Mount durable storage early, expose selected paths before their first readers, and stop boot safely if storage is missing. |
| System state | Previous cleanup identified stale files. All new writes still survive by default. | Declare what survives, migrate existing contents and verify ownership, permissions and startup order. |
| User state | Home persists in full and has nightly restic backups with exclusions. | Keep home intact for the first milestone. Later select durable user data per application. |
| Recovery | Selected files were restored successfully. Home backups do not cover the whole machine. | Give each durable path a recovery method or explicitly accept its loss. |

There are two finish lines. **Impermanent root** means an ordinary reboot
starts with a clean system while retaining the whole home directory.
**Impermanent root and home** means only explicitly chosen user state also
survives. Both keep the Nix store and boot files. Neither guarantees that
a replacement disk can recover the data.

## First milestone — disposable root

[Installation layout](hosts/work/disko.nix) and [runtime mounts](hosts/work/hardware-configuration.nix)
both specify ext4. Disko has `enableConfig = false`. Changing its recipe
alone leaves runtime mounts unchanged. Running the installer partitioning
step on the live disk would erase data.

Compare two options before choosing a migration.

- **Existing ext4 with a tmpfs root.** Mount the ext4 filesystem early and
  expose its durable directories at their usual paths. This can avoid
  reformatting. Budget RAM and swap for transient writes, especially builds
  and temporary files. Old root contents remain on disk until retired.
- **Btrfs with a fresh root subvolume each boot.** Keep home, Nix and
  persistent state in separate subvolumes outside the reset boundary.
  This suits a planned disk replacement or reinstall. It entails a
  filesystem migration on this machine and explicit early boot reset logic.

Evaluate ext4 first if minimizing disruption is the priority. A persistence
module can describe file and directory mappings. The boot design still
has to provide the clean root.

### Candidate persistence inventory

These are candidates for review, not a completed list of safe mounts.
Check effective service paths, including rootless services, before migration.

| State | Across reboots | After disk loss |
| --- | --- | --- |
| `/boot`, `/nix`, `/home` | Keep separate from reset. Include the Nix database and profiles. | Reinstall boot files, rebuild Nix, restore home and offline keys. |
| `/etc/nixos` | Keep the writable checkout. The updater and a writable dotfile link depend on this path. | Clone Git. Protect ignored notes and unpushed edits separately. |
| `/var/lib/nixos` | Preserve account and subordinate ID maps before activation. | Verify numeric ownership against restored data. |
| `/etc/machine-id`, SSH host keys, Tailscale state | Keep stable so routine reboots preserve local and remote identity. | Generate fresh host identity and reauthenticate per the install guide. |
| NetworkManager profiles and state, Bluetooth pairings, fingerprint enrollment | Keep active connections and wanted device state. Check which are actually used. | Reconnect, pair or enroll again. |
| `/etc/restic/home.env` | Provide with root-only permissions before the backup job. | Recover from the password manager. |
| PostgreSQL data and container volumes | Keep the live database. Locate volumes and bind mounts before discarding image caches. | Confirm dumps cover required data. Back up unique volume contents separately. |
| `/var/lib/systemd/timers`, updater state, journals | Keep missed-run timestamps and useful service state. Decide how much log history to retain. | Recreate schedules and accept loss of local history if agreed. |

Avoid carrying all of `/etc` or `/var` forward. For each exception record
the writer, first reader, owner, mode and recovery method. Inspect `/root`,
`/var/lib/private`, service overrides and recently written paths again after
normal usage. A directory existing alone does not justify persistence.

### Safe sequence and acceptance checks

1. Inventory writes during normal use and a rebuild. Classify them as
   generated, disposable or durable. Resolve unknowns before enabling reset.
2. Verify independent copies of irreplaceable data, including anything
   outside home. Keep a working local console and a bootable fallback with
   its original data intact. A previous Nix generation cannot undo a disk wipe.
3. Stage durable storage and mappings with reset disabled. Check early
   mounts and service dependencies. Ensure missing storage cannot silently
   produce empty databases or replacement identities.
4. Enable clean root on a controlled local boot. Place harmless markers in
   disposable and durable paths and reboot again. Only durable markers
   should remain. Check login, file ownership, network, SSH fingerprints,
   Tailscale identity, database contents, containers and the desktop.
5. Verify a rebuild from `/etc/nixos`, scheduled updates and a new readable
   backup. Inspect failed units and unexpected writes. Keep the fallback
   until normal use across reboots confirms the design.

## Second milestone — selective home persistence

Start with projects (including uncommitted work), documents, keys, password
manager and browser profiles, keyrings, application databases, histories,
fonts and user container storage. Move stable preferences into Home Manager.
Review mutable preferences and independently cloned editor configurations.
Preserve whole application profiles until their data dependencies are known.

A backup exclusion only describes what to skip during backup. It does not
grant permission to erase that path on reboot. In particular, SSH private
keys excluded from cloud backup still need local persistence. Check that
the [home backup](modules/services/backup.nix) actually traverses the final
layout. Its `--one-file-system` option can skip separately mounted data,
and symlinks alone do not back up their targets. Verify representative
files in a **new** snapshot before relying on the changed layout.

The everyday test is a reboot with no manual repairs, surprise logins,
lost edits or desktop drift. A full reinstall rehearsal remains optional.
