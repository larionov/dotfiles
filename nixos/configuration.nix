# Top level. Mirrors the Arch box: hostname thinkpad, Asia/Bangkok, en_US.UTF-8.
{ config, pkgs, lib, ... }:

{
  imports = [
    ./hardware-configuration.nix
    ./modules/networking.nix
    ./modules/desktop.nix
    ./modules/media-stack.nix
    ./modules/packages.nix
    ./modules/virtualisation.nix
  ];

  networking.hostName = "thinkpad";
  time.timeZone = "Asia/Bangkok";
  i18n.defaultLocale = "en_US.UTF-8";

  users.users.larionov = {
    isNormalUser = true;
    description = "Sergey Larionov";
    uid = 1000;
    shell = pkgs.bash; # fish is installed but bash is the login shell on Arch
    extraGroups = [
      "wheel"
      "media"       # shared group for the sonarr/sabnzbd/jellyfin tree
      "networkmanager"
      "libvirtd"
      "kvm"
      "video"
      "audio"
      "input"
      "dialout"     # picocom, sigrok, betafpv flashing
      "plugdev"
      "wireshark"
    ];
  };

  # Arch has no equivalent; on NixOS this is what lets `sudo` work for wheel.
  security.sudo.wheelNeedsPassword = true;

  # Nix itself is already installed on the Arch box at 2.35.1.
  nix.settings.experimental-features = [ "nix-command" "flakes" ];
  nixpkgs.config.allowUnfree = true; # steam, discord, slack, cuda, nvidia, anydesk

  # Pin this to the release you actually install against. Do not bump casually.
  system.stateVersion = "26.05";
}
