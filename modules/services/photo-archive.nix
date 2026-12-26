# Runs photo-archive's CLI, `arc`, on a server for long imports and backups.
#
#   arc import /path --detach     # preview only, prints a job ID
#   arc jobs watch
#
# The archive's drive moves between this machine and the Mac.  Plugging it in
# mounts it where the Mac does, so backups see the archive at the same path;
# run `sudo umount /Volumes/Archive` before unplugging it.
#
# photo-archive is a private repository, so it isn't built in the Nix store.
# Each commit is packed into one program in ~/.local/share/photo-archive, and
# the checkout is only where new commits are fetched to:
#
#   arc-install   # the first time: the commit the checkout is at
#   arc update    # from then on: the newest commit, and restarts the server
{ config, lib, pkgs, utils, ... }:

with lib;
with lib.my;
let
  cfg = config.modules.services.photo-archive;
  user = config.users.users.${config.user.name};
  device = "/dev/disk/by-uuid/${cfg.driveUuid}";
  state = "${user.home}/.local/state/photo-archive";
  program = "${user.home}/.local/share/photo-archive/current/arc";

  # The stable channel's Bun can't read the checkout's bun.lock.
  bun = pkgs.unstable.bun;
  arc-install = pkgs.writeShellScriptBin "arc-install" ''
    export PATH=${makeBinPath [ bun pkgs.git ]}:"$PATH"
    exec ${pkgs.bash}/bin/bash ${cfg.checkout}/scripts/install-linux.sh install
  '';

  # The server refuses jobs from an `arc` with other settings, so both use this.
  arc = pkgs.writeShellScriptBin "arc" ''
    export PATH=${makeBinPath ((with pkgs; [ restic ffmpeg-headless util-linux git bash gnutar ]) ++ [ bun ])}:"$PATH"
    export PHOTO_ARCHIVE_STATE=${state}
    export PHOTO_ARCHIVE_SECRETS_FILE=${state}/secrets.json
    export PHOTO_ARCHIVE_NO_GUI=1
    exec ${program} "$@"
  '';

  # Where the complete archive is, as `move-archive` saves it on the Mac.  With
  # the volume ID, no other disk and no empty mount point is taken for it.
  mainArchive = pkgs.writeText "main-archive.json" (builtins.toJSON {
    path = "${cfg.mountPoint}/Archive";
    uuid = cfg.volumeId;
  });
in {
  options.modules.services.photo-archive = {
    enable = mkBoolOpt false;
    checkout = mkOpt types.str "${user.home}/photo-archive";
    mountPoint = mkOpt types.str "/Volumes/Archive";
    # The exFAT serial, as `lsblk -o UUID` shows it.
    driveUuid = mkOpt types.str "013F-129F";
    # The same drive's volume UUID, as macOS and photo-archive know it.
    volumeId = mkOpt types.str "39166CAA-CEA0-3165-9DCE-83B34A283D7D";
  };

  config = mkIf cfg.enable {
    # exfatprogs has `fsck.exfat`, to check the drive after an unclean unplug.
    user.packages = [ arc arc-install pkgs.exfatprogs ];
    # Jobs outlive the SSH session that started them.
    user.linger = true;

    # Mounted whenever the drive appears, not only at boot, which never waits
    # for it.  systemd unmounts it if it is pulled out.
    systemd.mounts = [{
      description = "Photo archive drive";
      what = device;
      where = cfg.mountPoint;
      type = "exfat";
      options = "noatime,uid=${toString user.uid},gid=${toString config.users.groups.${user.group}.gid},umask=0077";
      wantedBy = [ "${utils.escapeSystemdPath device}.device" ];
    }];

    systemd.user.services.photo-archive = {
      description = "photo-archive job server";
      wantedBy = [ "default.target" ];
      unitConfig.ConditionPathExists = program;
      serviceConfig = {
        # First settings only; `arc` owns these files from then on.  Automatic
        # backups start off: `arc server automatic-backups on` turns them on.
        ExecStartPre = pkgs.writeShellScript "photo-archive-defaults" ''
          ${pkgs.coreutils}/bin/mkdir -p -m 700 ${state}
          [ -e ${state}/main-archive.json ] || ${pkgs.coreutils}/bin/install -m 600 ${mainArchive} ${state}/main-archive.json
          [ -e ${state}/schedule.json ] || ${getExe arc} server automatic-backups off
        '';
        ExecStart = "${getExe arc} server run";
        Restart = "on-failure";
        # Each job is a process of its own that goes on when the server restarts.
        KillMode = "process";
      };
    };

    # Sign-ins and the backup password stay out of the home directory's backup.
    services.restic.backups = mkIf config.modules.services.backup.enable {
      home.exclude = [ "${state}/secrets.json" ];
    };
  };
}
