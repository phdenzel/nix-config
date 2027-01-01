{
  description = ''
    The NixOS configuration for all my machines
      #phinix:    workstation
      #sol:       AMD AI NUC
      #asahi:     macOS laptop
      #fenrix:    HP ZBook Ultra laptop
      #ygdrasil:  NAS server
      #durathror: kubernetes cluster node
      #dvalar:    kubernetes cluster node
      #duneyr:    kubernetes cluster node
      #kvasir:    ThinkStation PGX AI workstation
      #heimdall:  raspberry pi
      #munin:     raspberry pi
      #hugin:     raspberry pi
      #loki:      raspberry pi
  '';

  nixConfig = {
    experimental-features = [
      "flakes"
      "nix-command"
    ];
  };

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    # in case unstable nixpkgs won't build
    nixpkgs-stable.url = "github:nixos/nixpkgs/nixos-26.05";
    hardware.url = "github:nixos/nixos-hardware";
    systems.url = "github:phdenzel/nix-systems/modern";

    nix-darwin = {
      url = "github:nix-darwin/nix-darwin/master";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    fenix = {
      url = "github:nix-community/fenix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    stylix = {
      url = "github:danth/stylix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    firefox-addons = {
      url = "gitlab:rycee/nur-expressions?dir=pkgs/firefox-addons";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    openconnect-sso = {
      # needed for zhaw-vpn
      url = "git+https://github.com/phdenzel/openconnect-sso";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    phd-wallpapers = {
      url = "git+ssh://git@github.com/phdenzel/wallpapers";
      flake = false;
    };
    phd-ark-modeline = {
      url = "git+https://git@github.com/phdenzel/phd-ark-modeline";
      flake = false;
    };
    phd-ark-tabline = {
      url = "git+https://git@github.com/phdenzel/phd-ark-tabline";
      flake = false;
    };

    oskar = {
      url = "gitlab:phdenzel/oskar";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    ska-ost-array-config = {
      url = "gitlab:phdenzel/ska-ost-array-config";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    cscs-key = {
      url = "github:phdenzel/cscs-key/feature/nix-pkg";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    hermes-agent = {
      url = "github:NousResearch/hermes-agent";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.home-manager.follows = "home-manager";
    };

  };

  outputs = {
    self,
    nixpkgs,
    nix-darwin,
    home-manager,
    systems,
    hardware,
    disko,
    sops-nix,
    stylix,
    ...
  } @ inputs: let
    inherit (self) outputs;
    lib = nixpkgs.lib // home-manager.lib;
    forEachSystem = f: lib.genAttrs (import systems) (system: f pkgsFor.${system});
    pkgsFor = lib.genAttrs (import systems) (
      system:
        import nixpkgs {
          inherit system;
          config.allowUnfree = true;
        }
    );
    nixosMachine = {
      name,
      system ? "x86_64-linux",
      extraArgs ? {},
    }: {
      "${name}" = lib.nixosSystem {
        specialArgs = {inherit self inputs outputs system;} // extraArgs;
        inherit system;
        modules = [
          (./. + "/hosts/${name}")
          {nixpkgs.hostPlatform = lib.mkDefault system;}
        ];
      };
    };
    nixosMachineWithHM = {
      name,
      system ? "x86_64-linux",
      extraArgs ? {},
    }: {
      "${name}" = lib.nixosSystem {
        specialArgs = {inherit self inputs outputs system;} // extraArgs;
        inherit system;
        modules = [
          (./. + "/hosts/${name}")
          home-manager.nixosModules.home-manager
          {
            home-manager.extraSpecialArgs = {inherit inputs system;};
            home-manager.useGlobalPkgs = true;
            home-manager.useUserPackages = true;
            home-manager.backupFileExtension = "old";
            home-manager.users.phdenzel = import ./home/phdenzel;
          }
        ];
      };
    };
    hmMachineConf = {
      name,
      system ? "x86_64-linux",
    }: {
      "phdenzel@${name}" = lib.homeManagerConfiguration {
        extraSpecialArgs = {inherit inputs outputs system;};
        pkgs = import nixpkgs {
          inherit system;
          config.allowUnfree = true;
          overlays = builtins.attrValues outputs.overlays;
        };
        modules = [
          ./home/phdenzel/standalone.nix
          (./. + "/home/phdenzel/${name}.nix")
          ./home/phdenzel
        ];
      };
    };
    darwinMachineConf = {
      name,
      system ? "aarch64-darwin",
      extraArgs ? {},
    }: {
      "${name}" = nix-darwin.lib.darwinSystem {
        specialArgs = {inherit self inputs outputs system;} // extraArgs;
        inherit system;
        modules = [
          (./. + "/hosts/${name}")
        ];
      };
    };
  in {
    inherit lib;

    packages = forEachSystem (pkgs: import ./pkgs {inherit pkgs;});
    overlays = import ./overlays {inherit inputs outputs;};

    images = {
      iso = self.nixosConfigurations.iso.config.system.build.isoImage;
      iso-gb10 = self.nixosConfigurations.iso-gb10.config.system.build.isoImage;
      rpi = self.nixosConfigurations.rpi.config.system.build.sdImage;
    };

    nixosConfigurations =
      (nixosMachineWithHM {name = "phinix";})
      // (nixosMachineWithHM {name = "sol";})
      // (nixosMachineWithHM {name = "fenrix";})
      // (nixosMachineWithHM {name = "ygdrasil";})
      // (nixosMachineWithHM {
        name = "kvasir";
        system = "aarch64-linux";
      })
      // (nixosMachine {
        name = "heimdall";
        system = "aarch64-linux";
      })
      // (nixosMachine {
        name = "rpi";
        system = "aarch64-linux";
      })
      // (nixosMachine {name = "iso";})
      // (nixosMachine {
        name = "iso-gb10";
        system = "aarch64-linux";
      });

    darwinConfigurations =
      darwinMachineConf {name = "asahi";};

    homeConfigurations =
      (hmMachineConf {name = "phinix";})
      // (hmMachineConf {name = "sol";})
      // (hmMachineConf {name = "fenrix";})
      // (hmMachineConf {name = "ygdrasil";})
      // (hmMachineConf {
        name = "kvasir";
        system = "aarch64-linux";
      });
  };
}
