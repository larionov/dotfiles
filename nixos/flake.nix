# Experimental. Never built, never booted. See README.md.
{
  description = "thinkpad - experimental NixOS translation of the Arch setup";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

    # Mango is not in nixpkgs. Upstream ships a NixOS module.
    mango = {
      url = "github:mangowm/mango";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # DankMaterialShell, the Arch dms-shell-git + quickshell-git pair.
    # Its flake builds quickshell from source because it needs unreleased features.
    dms = {
      url = "github:AvengeMedia/DankMaterialShell";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs = { self, nixpkgs, mango, dms, ... }: {
    nixosConfigurations.thinkpad = nixpkgs.lib.nixosSystem {
      system = "x86_64-linux";
      specialArgs = { inherit mango dms; };
      modules = [
        ./configuration.nix

        # UNVERIFIED attribute paths. Run `nix flake show github:mangowm/mango`
        # and the same for the dms input, then correct these two lines.
        mango.nixosModules.mango
        dms.nixosModules.dank-material-shell
      ];
    };
  };
}
