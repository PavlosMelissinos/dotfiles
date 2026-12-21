{
  description = "NixOS system configuration for pavlos@localhost";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-26.11";
    nixpkgs-unstable.url = "github:nixos/nixpkgs/nixpkgs-unstable";
    home-manager = {
      url = "github:nix-community/home-manager/release-26.11";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nix-software-center = {
      url = "github:PavlosMelissinos/nix-software-center";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs = { self, nixpkgs, nixpkgs-unstable, home-manager
            , nix-software-center }:
    let
      lib = nixpkgs.lib;

      # Packages pulled from unstable via the overlay below: either they
      # move fast enough that the stable channel lags behind
      # compatibility requirements (e.g. Beeper's server-side
      # account-schema migrations: beeper, claude-code, opencode), or
      # they aren't in the stable channel yet (photocraft), or the stable
      # version is broken (teams-for-linux 2.23 never opens the call
      # window; fixed upstream in 2.26).
      unstable-pkgs = import nixpkgs-unstable {
        system = "x86_64-linux";
        config.allowUnfreePredicate = pkg:
          builtins.elem (lib.getName pkg) [ "beeper" "claude-code" ];
      };

      # Both pavlos and pmelissinos exist as plain system accounts on
      # every machine (see users.users in configuration.nix), but each
      # host only gets a home-manager profile for the account that
      # actually logs into it. Keyed by networking.hostName
      # (configuration.nix defaults it to "legion", the work machine;
      # the home machine overrides it with a plain assignment in its
      # own host-specific hardware-configuration.nix).
      hostPrimaryUser = {
        legion = "pmelissinos";
        # home-machine-hostname = "pavlos"; # add once that host exists
      };

      # home/ is shaped for pavlos (home.username/homeDirectory are
      # hardcoded at its top); any other account needs an mkForce
      # override of both.
      homeModulesFor = user:
        [ ./home ]
        ++ lib.optional (user != "pavlos") {
          home.username = lib.mkForce user;
          home.homeDirectory = lib.mkForce "/home/${user}";
        };
    in {
      nixosConfigurations.legion = nixpkgs.lib.nixosSystem {
        system = "x86_64-linux";
        modules = [
          ./nixos/configuration.nix
          ({ ... }: {
            nixpkgs.overlays = [
              (final: prev: {
                beeper = unstable-pkgs.beeper;
                claude-code = unstable-pkgs.claude-code;
                opencode = unstable-pkgs.opencode;
                photocraft = unstable-pkgs.photocraft;
                teams-for-linux = unstable-pkgs.teams-for-linux;
              })
            ];
          })
          home-manager.nixosModules.home-manager
          ({ config, lib, ... }:
            let
              primaryUser = hostPrimaryUser.${config.networking.hostName}
                or (throw "Unknown host '${config.networking.hostName}': add it to hostPrimaryUser in flake.nix");
            in {
              home-manager.useGlobalPkgs = true;
              home-manager.useUserPackages = true;
              home-manager.users.${primaryUser}.imports =
                homeModulesFor primaryUser;
              home-manager.extraSpecialArgs = {
                inherit nix-software-center;
              };
            })
        ];
      };
    };
}
