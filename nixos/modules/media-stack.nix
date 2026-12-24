# Faithful port of the `arr` stow package (../arr).
#
# Three services, three users, one shared group, umask 002, and the setgid bit
# on every directory under /mnt/arr so anything created there inherits group
# `media` no matter which service wrote it.
#
# This is the one module that is a genuine improvement over the Arch side: on
# Arch the same result needs a sysusers file, a tmpfiles file and three systemd
# drop-ins stowed into /etc. Here it is one file the system rebuild owns.
{ config, pkgs, lib, ... }:

let
  mediaGroup = "media";
  root = "/mnt/arr";
in
{
  users.groups.${mediaGroup} = { };

  services.sonarr = {
    enable = true;
    user = "sonarr";
    group = mediaGroup;          # Arch's unit already does this
  };

  services.sabnzbd = {
    enable = true;
    user = "sabnzbd";
    group = "sabnzbd";           # primary group stays its own, as on Arch
  };

  services.jellyfin = {
    enable = true;
    user = "jellyfin";
    group = "jellyfin";
  };

  # umask 002 everywhere, and media membership for the two services whose
  # packages do not grant it themselves.
  systemd.services.sonarr.serviceConfig.UMask = "0002";

  systemd.services.sabnzbd.serviceConfig = {
    UMask = "0002";
    SupplementaryGroups = [ mediaGroup ];
  };

  # Jellyfin writes NFO files, artwork and trickplay data into the library, so
  # it needs write access, not just read. Without this Sonarr cannot rename or
  # delete a folder that contains Jellyfin's files.
  systemd.services.jellyfin.serviceConfig = {
    UMask = "0002";
    SupplementaryGroups = [ mediaGroup ];
  };

  # One parent, one filesystem, so imports stay atomic renames.
  # The 2 in 2775 is the setgid bit and is the whole trick.
  systemd.tmpfiles.rules = [
    "d ${root}                    2775 larionov ${mediaGroup} -"
    "d ${root}/media              2775 larionov ${mediaGroup} -"
    "d ${root}/media/tv           2775 larionov ${mediaGroup} -"
    "d ${root}/usenet             2775 sabnzbd  ${mediaGroup} -"
    "d ${root}/usenet/incomplete  2775 sabnzbd  ${mediaGroup} -"
    "d ${root}/usenet/complete    2775 sabnzbd  ${mediaGroup} -"
    "d ${root}/usenet/complete/tv 2775 sabnzbd  ${mediaGroup} -"
  ];

  networking.firewall.allowedTCPPorts = [
    8096  # jellyfin, already open in firewalld's public zone
    8989  # sonarr
    8080  # sabnzbd
  ];

  # NOT EXPRESSIBLE HERE, and the reason a rebuild alone will not reproduce a
  # working stack:
  #
  #   * SABnzbd's `permissions = 775` lives in sabnzbd.ini. SABnzbd overrides
  #     the systemd umask and stamps its own modes, so that field is what
  #     actually decides whether Sonarr can read a completed download. Left
  #     empty it produces world-writable 0777. NixOS can hand SABnzbd a
  #     read-only configFile, but SABnzbd rewrites its ini at runtime, so a
  #     fully declarative config fights the application.
  #   * Sonarr's root folder and series paths live in its SQLite database.
  #   * Jellyfin's library paths live in its database plus a .mblink file.
  #
  # All three are mutable application state. They have to be set once through
  # each web UI after the first boot.
}
