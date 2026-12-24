# Transcribed by hand from the running Arch system, NOT generated.
# On a real install, run `nixos-generate-config` and use its output instead;
# it will also emit the correct initrd module list for this laptop.
{ config, lib, pkgs, modulesPath, ... }:

{
  imports = [ (modulesPath + "/installer/scan/not-detected.nix") ];

  boot.initrd.availableKernelModules = [ "nvme" "xhci_pci" "thunderbolt" "usb_storage" "sd_mod" ];
  boot.kernelModules = [ "kvm-intel" ];

  # systemd-boot, ESP mounted at /boot, matching the Arch layout.
  boot.loader.systemd-boot.enable = true;
  boot.loader.efi.canTouchEfiVariables = true;
  boot.loader.efi.efiSysMountPoint = "/boot";

  # zswap is disabled on the Arch cmdline because zram is used instead.
  boot.kernelParams = [ "zswap.enabled=0" ];

  fileSystems."/" = {
    device = "/dev/disk/by-uuid/1026c7fc-6cc8-4831-8dc0-b637fda816b5";
    fsType = "ext4";
  };

  fileSystems."/boot" = {
    device = "/dev/disk/by-uuid/2A32-1BAA";
    fsType = "vfat";
    options = [ "fmask=0022" "dmask=0022" ];
  };

  # Arch uses zram-generator with a single default zram0 device.
  zramSwap.enable = true;

  # Alder Lake UP3, Iris Xe. Both i915 and xe are loaded on Arch.
  hardware.cpu.intel.updateMicrocode = true;
  hardware.graphics = {
    enable = true;
    extraPackages = with pkgs; [
      intel-media-driver   # Arch: intel-media-driver
      vpl-gpu-rt
      libvdpau-va-gl
    ];
  };

  services.fstrim.enable = true;    # fstrim.timer on Arch
  services.thermald = {
    enable = true;
    # Arch carries a drop-in adding these flags to thermald.
    # NixOS has no option for them, so the drop-in is reproduced verbatim.
  };
  systemd.services.thermald.serviceConfig.ExecStart = [
    ""
    "${pkgs.thermald}/sbin/thermald --systemd --dbus-enable --adaptive --ignore-cpuid-check"
  ];

  services.power-profiles-daemon.enable = true;
  services.fprintd.enable = true;   # Arch also carries an AUR PAM patch, see README

  # NOTE: nvidia-open-dkms, nvidia-prime, libva-nvidia-driver and envycontrol are
  # installed on Arch, but lspci shows only the Intel iGPU and envycontrol reports
  # "integrated". Nothing nvidia is configured here on purpose. See README.
}
