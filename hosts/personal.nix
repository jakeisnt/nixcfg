{ config, lib, pkgs, inputs, ... }:

with lib;
with lib.my;
{
  time.timeZone = mkDefault "America/New_York";
  i18n.defaultLocale = mkDefault "en_US.UTF-8";

  console = {
    earlySetup = true;
    keyMap = "us";
  };

  # Only allow user creation through Nix
  users.mutableUsers = false;

  # One password hash, shared by root and the user.  This repository is public,
  # so the hash is offline-crackable: the password behind it must be strong
  # and used nowhere else.  Generate with `mkpasswd -m yescrypt`.
  users.users = let
    hashedPassword = removeSuffix "\n" (readFile ../keys/password.hash);
  in {
    root = { inherit hashedPassword; };
    ${username} = { inherit hashedPassword; };
  };

  # Formerly a hand-written ~/.ssh/config.
  programs.ssh.extraConfig = ''
    Host gitlab.com
      PreferredAuthentications publickey
      IdentityFile ~/.ssh/id_gitlab_2
  '';

  user.extraGroups = [
    "networkmanager"
  ];

  location = (if config.time.timeZone == "America/Los_Angeles" then {
    latitude = 43.70011;
    longitude = -79.4163;
  } else if config.time.timeZone == "Europe/Stockholm" then {
    latitude = 55.88;
    longitude = 12.5;
  } else
    { });
}
