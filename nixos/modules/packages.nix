# Translation of `pacman -Qqe` (294 explicit packages on the Arch box).
#
# EVERY NAME HERE IS UNVERIFIED against nixpkgs. Nothing in this repo has been
# built or evaluated. Attribute names drift between releases, so before a first
# rebuild run `nix search nixpkgs <name>` over this list and fix what fails.
# Expect a handful of renames; the rebuild will name each one it cannot find.
#
# Dropped on purpose, because NixOS provides the same thing another way:
#   base base-devel linux linux-headers linux-firmware intel-ucode
#   zram-generator reflector paru yay-bin archlinux-xdg-menu
#   xorg-server xorg-xinit (XWayland comes from the compositor)
{ config, pkgs, lib, ... }:

{
  environment.systemPackages = with pkgs; [
    # --- shell and core CLI ---
    git stow rsync wget curl tree less entr strace jc xmlstarlet
    htop btop powertop smartmontools dmidecode usbutils
    silver-searcher            # Arch: the_silver_searcher
    ripgrep fd fzf jq bat eza
    zellij micro vim nano
    unzip wimlib dosfstools efibootmgr gparted
    man-pages man-pages-posix

    # --- editors ---
    emacs-pgtk                 # Arch: emacs-wayland
    kitty

    # --- languages and dev tooling ---
    go nodejs bun deno
    clojure babashka clojure-lsp
    zig zls
    llvmPackages_18.clang      # Arch: clang18
    python3 pipx poetry uv
    typst direnv
    gh                         # Arch: github-cli
    radare2

    # --- wayland desktop tooling ---
    brightnessctl grim slurp wl-clipboard wlr-randr cliphist wofi waybar
    hyprlock hyprpicker matugen cava zenity
    qt5.qtwayland qt6.qtwayland
    udiskie uwsm
    libnotify

    # --- audio and bluetooth ---
    pavucontrol bluez bluez-tools overskride

    # --- network ---
    nmap arp-scan dnsutils nettools iw wirelesstools
    networkmanagerapplet networkmanager-vpnc
    trayscale tigervnc rustdesk

    # --- browsers and chat ---
    firefox floorp google-chrome
    discord slack telegram-desktop

    # --- secrets ---
    keepassxc bitwarden pass

    # --- media ---
    mpv haruna mplayer kdenlive
    jellyfin-mpv-shim
    normcap skanlite tesseract

    # --- torrent and usenet clients (installed on Arch, mostly unused) ---
    deluge transmission_4-gtk nzbget

    # --- files and XFCE odds and ends the module does not pull in ---
    xfce.thunar-archive-plugin xfce.thunar-media-tags-plugin
    xfce.xfce4-whiskermenu-plugin xfce.xfce4-panel-profiles
    ark kdePackages.dolphin kdePackages.kruler kdePackages.kimageformats
    qdirstat

    # --- CAD, 3D printing, electronics, hobby ---
    freecad openscad
    bambu-studio
    sigrok-cli pulseview libsigrok libsigrokdecode sigrok-firmware-fx2lafw
    picocom android-tools rpi-imager
    furnace

    # --- calendar and contacts ---
    khal vdirsyncer gnome-calendar

    # --- virtualisation extras not covered by the module ---
    qemu_full swtpm

    # --- security scanning ---
    clamav

    # --- CUDA (unfree; allowUnfree is set in configuration.nix) ---
    cudatoolkit
  ];

  # ------------------------------------------------------------------
  # NOT IN NIXPKGS. Each needs a derivation written, or a flake input, or
  # dropping. This is the real work in a conversion, see README.md.
  # ------------------------------------------------------------------
  #
  # Handled by flake inputs already (../flake.nix):
  #   mangowc-git            -> github:mangowm/mango
  #   dms-shell-git          -> github:AvengeMedia/DankMaterialShell
  #   quickshell-git         -> built by the dms flake
  #
  # Needs a derivation, or use appimage-run / steam-run / distrobox:
  #   expressvpn                  unfree, DKIM-signed .deb, no nixpkgs package
  #   chrome-remote-desktop       unfree, Google .deb
  #   anydesk-bin                 nixpkgs has `anydesk`, verify it is current
  #   jellium-desktop-bin
  #   chameleonultragui-bin-latest
  #   betafpv-configurator
  #   obsbot-camera-control
  #   zmx-bin
  #   packet
  #   mpv-shim-default-shaders    plain data files, trivial derivation
  #   maple-mono variants         nixpkgs has maple-mono, check the CN/NF split
  #   r2ghidra                    radare2 plugin, may need building
  #   famistudio
  #
  # Arch-specific patch with no NixOS equivalent:
  #   pam-fprint-grosshack-unlimited-timeout
  #     A patched PAM stack that lets fingerprint and password be offered at
  #     the same prompt. On NixOS this means overriding the PAM configuration
  #     for sddm and sudo, or patching pam_fprintd. Not attempted here.
  #
  # Deliberately omitted, see hardware-configuration.nix:
  #   nvidia-open-dkms nvidia-prime libva-nvidia-driver envycontrol
  #     No nvidia GPU is present in lspci. These look like leftovers.
  #
  # Elementary OS bits, present on Arch but unclear whether wanted:
  #   switchboard switchboard-plug-* wingpanel-indicator-network
  #     nixpkgs has these under `pantheon.*`.
}
