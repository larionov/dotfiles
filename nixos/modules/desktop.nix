# SDDM, Mango, audio, portals, fonts, input methods.
{ config, pkgs, lib, ... }:

{
  services.displayManager.sddm = {
    enable = true;
    wayland.enable = true;
  };

  # Mango, the compositor actually in use on the Arch box (mangowc-git).
  # Not in nixpkgs. The flake input in ../flake.nix provides this module.
  # UNVERIFIED option name: check `nix flake show github:mangowm/mango`.
  programs.mango.enable = true;

  # DankMaterialShell, the bar and shell (Arch: dms-shell-git, quickshell-git).
  # UNVERIFIED option name, and upstream's own docs note the NixOS module is
  # newer than the home-manager one.
  programs.dank-material-shell.enable = true;

  security.polkit.enable = true;
  security.pam.services.sddm.enableGnomeKeyring = true;
  services.gnome.gnome-keyring.enable = true;

  services.pipewire = {
    enable = true;
    alsa.enable = true;
    alsa.support32Bit = true;
    pulse.enable = true;
    jack.enable = true;
  };

  xdg.portal = {
    enable = true;
    extraPortals = with pkgs; [ xdg-desktop-portal-gtk xdg-desktop-portal-wlr ];
    config.common.default = "*";
  };

  # Arch keeps a full XFCE alongside Mango, with an xfce-wayland session in
  # SDDM. Reproduced, because the session list on the Arch box has both.
  services.xserver.desktopManager.xfce.enable = true;

  i18n.inputMethod = {
    enable = true;
    type = "fcitx5";
    fcitx5.addons = with pkgs; [ fcitx5-chinese-addons fcitx5-gtk ];
  };

  fonts.packages = with pkgs; [
    noto-fonts noto-fonts-cjk-sans noto-fonts-emoji noto-fonts-extra
    dejavu_fonts liberation_ttf
    fira-code fira-sans fira-code-symbols
    jetbrains-mono hack-font roboto
    source-code-pro
    font-awesome
    maple-mono.NF-CN        # Arch: maple-mono-nf-cn-unhinted, maplemono-nf-cn
    nerd-fonts.fira-code    # Arch: ttf-firacode-nerd
  ];

  programs.fish.enable = true;   # installed on Arch, not the login shell
  programs.steam.enable = true;
  programs.direnv.enable = true;
}
