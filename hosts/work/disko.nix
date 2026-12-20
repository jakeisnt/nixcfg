# Disk layout for work, used only to partition a disk at install time:
#
#   nix run github:nix-community/disko -- --mode destroy,format,mount \
#     --flake /mnt/etc/nixos#work          # or: nixos-anywhere --flake .#work
#
# disko.enableConfig is off, so hardware-configuration.nix still owns the
# mounts.  Both refer to the same filesystem labels (nixos, boot, swap); keep
# them in step.  Sizes match the current install, with a larger ESP.
{ inputs, ... }:

{
  imports = [ inputs.disko.nixosModules.disko ];

  disko.enableConfig = false;

  disko.devices.disk.main = {
    type = "disk";
    device = "/dev/nvme0n1";
    content = {
      type = "gpt";
      partitions = {
        ESP = {
          size = "1G";
          type = "EF00";
          content = {
            type = "filesystem";
            format = "vfat";
            extraArgs = [ "-n" "boot" ];
            mountpoint = "/boot";
            mountOptions = [ "fmask=0077" "dmask=0077" ];
          };
        };
        swap = {
          size = "32G";
          content = {
            type = "swap";
            extraArgs = [ "-L" "swap" ];
          };
        };
        root = {
          size = "100%";
          content = {
            type = "filesystem";
            format = "ext4";
            extraArgs = [ "-L" "nixos" ];
            mountpoint = "/";
          };
        };
      };
    };
  };
}
