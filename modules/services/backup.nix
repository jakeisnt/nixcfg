# Nightly encrypted backup of the home directory to Cloudflare R2 with restic.
#
# Every machine shares one bucket and keeps its own restic repository in a
# folder named after its hostname.  The repository location, R2 key and restic
# password live in one root-only file, `environmentFile`, which is not in this
# repository.  Keep a copy of its contents in the password manager: with it,
# any machine can restore.
#
#   RESTIC_REPOSITORY=s3:https://<account id>.r2.cloudflarestorage.com/<bucket>/<hostname>
#   RESTIC_PASSWORD=<random passphrase>
#   AWS_ACCESS_KEY_ID=<R2 access key ID>
#   AWS_SECRET_ACCESS_KEY=<R2 secret access key>
#   AWS_DEFAULT_REGION=auto
#
# `restic-<name>` on the PATH wraps restic with the same settings as root
# (for example `sudo restic-home snapshots`).
{ config, lib, ... }:

with lib;
let
  cfg = config.modules.services.backup;
  home = config.users.users.${config.user.name}.home;
in {
  options.modules.services.backup = {
    enable = mkEnableOption "nightly restic backup of the home directory";
    environmentFile = mkOption {
      type = types.str;
      default = "/etc/restic/home.env";
      description = "Root-only file with the repository, password and B2 key.";
    };
  };

  config = mkIf cfg.enable {
    services.restic.backups.home = {
      inherit (cfg) environmentFile;
      initialize = true;
      inhibitsSleep = true;
      paths = [ home ];
      # Directories with a CACHEDIR.TAG (Cargo `target`, many tool caches).
      extraBackupArgs = [ "--exclude-caches" "--one-file-system" ];
      exclude = [
        # Rebuilt or downloaded again on demand.
        "${home}/.cache"
        "${home}/.npm"
        "${home}/.cargo/registry"
        "${home}/.cargo/git"
        "node_modules"
        ".direnv"
        "${home}/.local/share/Trash"
        "${home}/.local/share/x86sim*"
        "${home}/.local/share/omarchy-apple-dev"
        "${home}/.config/swiftpm/swift-sdks"
        "${home}/pymobile3-venv"
        "${home}/.config/chromium/*/Cache"
        "${home}/.config/chromium/*/Code Cache"
        "${home}/.config/chromium/*/GPUCache"
        "${home}/.config/chromium/*/Service Worker/CacheStorage"
        # Login tokens: recovered by logging in again, not by restoring.
        "${home}/.claude/.credentials.json"
        "${home}/.codex/auth.json"
        # Unprotected SSH private keys stay out of the cloud; an offline,
        # encrypted copy is kept instead.
        "${home}/.ssh/id_*"
      ];
      timerConfig = {
        OnCalendar = "03:00";
        RandomizedDelaySec = "1h";
        Persistent = true;
      };
      pruneOpts = [
        "--keep-daily 7"
        "--keep-weekly 5"
        "--keep-monthly 12"
        "--keep-yearly 100"
      ];
    };
    # Exit status 3: the snapshot was saved, but some files vanished or could
    # not be read mid-run (routine in a live home directory).  The journal
    # still lists them; count the run as done so pruning goes ahead.
    systemd.services.restic-backups-home.serviceConfig.SuccessExitStatus = [ 3 ];
  };
}
