# NetworkManager, the firewall, Tailscale and mDNS.
#
# The biggest conceptual change: Arch runs firewalld with zones. NixOS has no
# maintained firewalld module, so this uses networking.firewall (nftables
# backend), which is interface- and port-based rather than zone-based.
{ config, pkgs, lib, ... }:

{
  networking.networkmanager.enable = true;
  networking.useDHCP = false;          # NetworkManager owns the interfaces

  networking.firewall = {
    enable = true;

    # Translated from firewalld's `public` zone as it stands today:
    #   services: dhcpv6-client mdns ssh
    #   ports:    9300/tcp 8096/tcp
    #   protocols: udp          <- see the warning below
    allowedTCPPorts = [
      22    # ssh
      9300  # carried over from the Arch zone; purpose not identified
      # 8096 is declared in media-stack.nix
    ];

    allowedUDPPorts = [
      5353  # mdns
      546   # dhcpv6-client
    ];

    # WARNING, deliberate divergence from the Arch box.
    #
    # firewalld's public zone currently carries a blanket `protocols: udp`
    # entry, which accepts every UDP port from the LAN. That is almost
    # certainly not intended, and it is why DNS and NTP reached the Unlocker
    # hotspot while TCP 80 and 443 were dropped. It is not reproduced here.
    # If something breaks that used to work, an unlisted UDP port is the first
    # place to look.

    # Tailscale needs its interface trusted for subnet routing to work.
    trustedInterfaces = [ "tailscale0" ];
  };

  services.tailscale = {
    enable = true;
    useRoutingFeatures = "both";   # this box advertises LAN routes
  };

  # Port of /usr/local/bin/tailscale-advertise-lan.sh plus its .timer, which
  # re-advertises whatever LAN the laptop is currently on, once a minute.
  systemd.services.tailscale-advertise-lan = {
    description = "Advertise current LAN as a Tailscale subnet route";
    after = [ "network-online.target" "tailscaled.service" ];
    wants = [ "network-online.target" ];
    serviceConfig = {
      Type = "oneshot";
      StateDirectory = "tailscale-advertise-lan";
    };
    path = with pkgs; [ iproute2 tailscale python3 util-linux ];
    script = ''
      set -euo pipefail
      STATE_FILE="$STATE_DIRECTORY/current"

      IFACE=$(ip -4 route show default | awk '{print $5; exit}')
      if [ -z "$IFACE" ]; then
        logger -t tailscale-advertise-lan "no default route, skipping"; exit 0
      fi

      CIDR_RAW=$(ip -4 -o addr show dev "$IFACE" scope global | awk '{print $4}' | head -1)
      if [ -z "$CIDR_RAW" ]; then
        logger -t tailscale-advertise-lan "no global IPv4 on $IFACE, skipping"; exit 0
      fi

      NETWORK=$(python3 -c "import ipaddress,sys; print(ipaddress.ip_interface(sys.argv[1]).network)" "$CIDR_RAW")

      PREV=""
      [ -f "$STATE_FILE" ] && PREV=$(cat "$STATE_FILE")

      if [ "$NETWORK" != "$PREV" ]; then
        tailscale set --advertise-routes="$NETWORK"
        echo "$NETWORK" > "$STATE_FILE"
        logger -t tailscale-advertise-lan "advertising $NETWORK (iface $IFACE, was: ''${PREV:-none})"
      fi
    '';
  };

  systemd.timers.tailscale-advertise-lan = {
    wantedBy = [ "timers.target" ];
    timerConfig = {
      OnBootSec = "30s";
      OnUnitActiveSec = "1min";
      AccuracySec = "10s";
    };
  };

  # Arch: avahi-daemon + nss-mdns
  services.avahi = {
    enable = true;
    nssmdns4 = true;
    openFirewall = true;
  };

  services.openssh.enable = true;
  services.udisks2.enable = true;
  services.gvfs.enable = true;

  # Arch also has these enabled or installed. Left off deliberately:
  #   expressvpn-service   - not in nixpkgs, unfree, see README
  #   clamav-daemon        - services.clamav.daemon.enable, heavy; enable if wanted
  #   chrome-remote-desktop - not in nixpkgs, see README
  services.syncthing = {
    enable = true;
    user = "larionov";
    dataDir = "/home/larionov";
    configDir = "/home/larionov/.config/syncthing";
    overrideDevices = false;   # keep the pairings already in the config
    overrideFolders = false;
  };
}
