# libvirt/QEMU, matching the enabled libvirtd + virtlogd + swtpm on Arch.
{ config, pkgs, lib, ... }:

{
  virtualisation.libvirtd = {
    enable = true;
    qemu = {
      package = pkgs.qemu_full;
      swtpm.enable = true;                       # Arch: swtpm
      ovmf.packages = [ pkgs.OVMFFull.fd ];
    };
  };
  programs.virt-manager.enable = true;

  # Arch has flatpak installed and its own remotes configured. The remotes are
  # user state, so only the daemon is declared here.
  services.flatpak.enable = true;
  xdg.portal.enable = true;
}
