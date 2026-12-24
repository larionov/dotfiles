# nixos — experimental translation of this machine

An answer to "what would it take". Nothing here has been built, evaluated, or
booted. There is no NixOS on this laptop. Treat every attribute name as a
guess that the first `nixos-rebuild` will correct for you.

    nixos/
    ├── flake.nix                    inputs: nixpkgs, mango, DankMaterialShell
    ├── configuration.nix            hostname, locale, user, nix settings
    ├── hardware-configuration.nix   hand-transcribed, NOT generated
    └── modules/
        ├── media-stack.nix          sonarr + sabnzbd + jellyfin, the arr port
        ├── networking.nix           NetworkManager, firewall, tailscale, avahi
        ├── desktop.nix              sddm, mango, pipewire, portals, fonts
        ├── virtualisation.nix       libvirt, qemu, flatpak
        └── packages.nix             the 294 explicit pacman packages, triaged

## The short answer

A weekend to something that boots and runs the media stack. Two or three more
evenings to get the desktop back to where it is now. The long tail is the
fifteen-odd AUR packages, and one of them is your compositor.

Three buckets, roughly:

| Bucket | Share of the system | Effort |
|---|---|---|
| Mechanical, NixOS does it better | boot, filesystems, users, groups, services, the whole media stack | hours |
| Mechanical but tedious | 294 packages to map and verify, fonts, portals, XFCE | a day |
| Genuinely hard | AUR packages, the PAM fingerprint patch, mutable app state | open-ended |

## What converts cleanly, and improves

The `arr` media stack is the best case. On Arch it needs a sysusers file, a
tmpfiles file and three systemd drop-ins, stowed into `/etc` with `sudo stow
-t /`, plus the `install.sh` special-casing that makes it survive pacman.
In `modules/media-stack.nix` it is one file that the system rebuild owns, and
the pacman-survival problem disappears because there is no package manager
racing you for `/etc`.

Same for the thermald flags, the Tailscale LAN-advertise timer, and the
firewall. All three are currently hand-placed files under `/etc` or
`/usr/local/bin`. They become ordinary options.

## What does not convert

**Your compositor is not in nixpkgs.** Mango ships its own flake with a NixOS
module, so this is an input rather than a derivation you write, but it does
mean your desktop depends on a third-party flake tracking upstream. Same for
DankMaterialShell. Both are wired up in `flake.nix` with unverified attribute
paths; `nix flake show` on each input will tell you the real names.

**Mutable application state stays mutable.** This is the part that surprises
people coming from a declarative mindset. Sonarr's root folder lives in its
SQLite database. Jellyfin's library paths live in its database plus a
`.mblink` file. SABnzbd's `permissions = 775`, the setting that actually
decides whether Sonarr can read a completed download, lives in an ini file
that SABnzbd rewrites at runtime. NixOS can hand SABnzbd a read-only config
file, but then you are fighting the application every time you change a
setting in its own UI. You will set all three through the web UIs after the
first boot, exactly as you did on Arch.

**The fingerprint PAM patch.** `pam-fprint-grosshack-unlimited-timeout` is an
AUR patch to the PAM stack so fingerprint and password are offered at the same
prompt. There is no NixOS equivalent; it means overriding PAM for sddm and
sudo yourself.

**ExpressVPN and Chrome Remote Desktop** are unfree vendor `.deb` files with
no nixpkgs packages. Options are writing derivations, `steam-run`, or a
container.

## Deliberate divergences, flagged in the files

1. **The firewall's blanket UDP rule is not reproduced.** firewalld's `public`
   zone currently carries `protocols: udp`, which accepts every UDP port from
   the LAN. That is why DNS and NTP reached the Unlocker hotspot while TCP 80
   and 443 were dropped. `modules/networking.nix` lists only the UDP ports
   that appear to be needed. If something breaks that used to work, an
   unlisted UDP port is the first place to look.

2. **Nothing nvidia is configured.** `nvidia-open-dkms`, `nvidia-prime`,
   `libva-nvidia-driver` and `envycontrol` are all installed on Arch, but
   `lspci` shows only the Intel Iris Xe and envycontrol reports "integrated".
   They look like leftovers. If there is an eGPU, this needs adding back.

3. **Port 9300/tcp is carried over blind.** It is open in the Arch firewall
   and I could not identify what listens on it.

## What this does not cover

Your dotfiles. This is the system layer only. The `~/.config` side is still
GNU Stow, and it would keep working on NixOS unchanged, which is the sensible
first step. Moving it to home-manager is a separate project and you would lose
the ability to edit a config and see the change immediately.

## If you actually try it

1. Install NixOS on a spare disk or a VM. Do not convert in place.
2. Run `nixos-generate-config` and replace `hardware-configuration.nix` with
   what it emits. The hand-written one has the right UUIDs but a guessed
   initrd module list.
3. Comment out `modules/packages.nix` and `modules/desktop.nix`, then get a
   bootable system with just the media stack. That validates the interesting
   part in isolation.
4. Add the desktop, then bisect the package list until it evaluates.
5. Pin `system.stateVersion` to the release you installed and leave it alone.

Sources for the two flake inputs:
- https://wiki.nixos.org/wiki/Mango
- https://github.com/mangowm/mango
- https://github.com/AvengeMedia/DankMaterialShell
- https://danklinux.com/docs/dankmaterialshell/nixos-flake
