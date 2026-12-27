# modules/dev/ios.nix --- iOS development and testing without a Mac
#
#   x86sim   runs Apple's iOS simulator on x86-64 Linux, and builds apps for it
#   usbmuxd  talks to a physical iPhone over USB
#
# Everything x86sim downloads (the iOS runtime, the Swift toolchain, devices)
# is state in ~/.local/share/x86sim*, not in the Nix store.  `x86sim dev setup`
# also makes ~/.local/share/omarchy-apple-dev (Swift Build, for Xcode projects),
# ~/.config/swiftpm/swift-sdks (the iOS SDK) and ~/pymobile3-venv (its tool for
# physical iPhones).
#
# Apple's agreement allows its simulators and SDKs only on Apple-branded
# computers, so this is for development and testing; ship from a Mac.
{ config, lib, pkgs, ... }:

with lib;
with lib.my;
let
  cfg = config.modules.dev.ios;

  version = "0.22.0";
  appImage = pkgs.fetchurl {
    url = "https://github.com/x86sim/x86sim/releases/download/v${version}/x86sim-${version}-x86_64.AppImage";
    hash = "sha256-tnePv2Os+cmnIp0SOP3rXnpbK3Dm996wkxivRvq8sgE=";
  };

  # x86sim's app builds run inside this environment, so their compilers and
  # headers must be here; installing them on the system has no effect.  The
  # list is from "NixOS and containers" in x86sim's docs/USAGE.md.
  appimage-run = pkgs.appimage-run.override {
    extraPkgs = p: with p; [
      gcc gcc.cc glibc.dev linuxHeaders stdenv.cc.cc.lib
      git zip unzip pkg-config curl curl.dev openssl openssl.dev iproute2
      libimobiledevice libimobiledevice.dev
      libimobiledevice-glue libimobiledevice-glue.dev
      libplist libplist.dev libusbmuxd usbmuxd libusb1.dev
      xz.dev zlib zlib.dev bzip2.dev libxml2 libxml2.dev sqlite sqlite.dev
      ncurses libedit libuuid
      (python3.withPackages (ps: [ ps.pip ps.virtualenv ]))
      libx11 libxrandr libxext
      # Screen recordings, icons in app builds, OCR, the clipboard.
      ffmpeg librsvg libheif tesseract wl-clipboard
    ];
  };

  # Run it from a directory under $HOME: the environment has its own /etc.
  x86sim = pkgs.writeShellScriptBin "x86sim" ''
    # Swift builds must use Swift's own clang, not a Nix dev shell's compiler.
    unset CC CXX LD AR NIX_CFLAGS_COMPILE NIX_LDFLAGS LD_LIBRARY_PATH
    exec ${appimage-run}/bin/appimage-run ${appImage} x86sim "$@"
  '';
in {
  options.modules.dev.ios = { enable = mkBoolOpt false; };

  config = mkIf cfg.enable {
    user.packages = [
      x86sim
      pkgs.libimobiledevice
    ];

    services.usbmuxd.enable = true;

    # Vulkan drivers: without them simulators draw on the CPU.
    hardware.graphics.enable = true;

    # x86sim's rootless mode mounts over /opt, which must exist.
    systemd.tmpfiles.rules = [ "d /opt 0755 root root -" ];
  };
}
