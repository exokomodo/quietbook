{
  description = "QuietBook, a calm, offline, keyboard-first computer environment for kids";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    # summa is a git submodule, and flakes leave submodules out unless asked (needs Nix 2.27 or later).
    self.submodules = true;
  };

  outputs =
    { self, nixpkgs }:
    let
      # nixos-unstable no longer supports x86_64-darwin. That system fails with nixpkgs' own message unless
      # nixpkgs is overridden with a branch that still has it; the others are unaffected.
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
    in
    {
      # Builds from source, or from a Bazel-built tarball:
      #   mkQuietbookPackage { inherit pkgs; distTarball = ./quietbook-dist.tar.gz; }
      lib.mkQuietbookPackage =
        { pkgs, ... }@args: pkgs.callPackage ./nix/quietbook-pkg.nix (removeAttrs args [ "pkgs" ]);

      # A NixOS system with QuietBook built the same two ways:
      #   mkQuietbookSystem {
      #     system = "x86_64-linux";
      #     modules = [ ./nixos/images/iso.nix ];
      #     distTarball = ./quietbook-dist.tar.gz;
      #   }
      lib.mkQuietbookSystem =
        {
          system,
          modules,
          distTarball ? null,
        }:
        nixpkgs.lib.nixosSystem {
          modules = modules ++ [
            (
              { pkgs, ... }:
              {
                nixpkgs.hostPlatform = system;
                services.quietbook.package = self.lib.mkQuietbookPackage { inherit pkgs distTarball; };
              }
            )
          ];
        };

      nixosConfigurations = {
        quietbook-iso = self.lib.mkQuietbookSystem {
          system = "x86_64-linux";
          modules = [ ./nixos/images/iso.nix ];
        };
        quietbook-vm = self.lib.mkQuietbookSystem {
          system = "x86_64-linux";
          modules = [ ./nixos/images/vm.nix ];
        };
        quietbook-rpi = self.lib.mkQuietbookSystem {
          system = "aarch64-linux";
          modules = [ ./nixos/images/rpi.nix ];
        };
      };

      packages =
        nixpkgs.lib.recursiveUpdate
          (forAllSystems (pkgs: rec {
            quietbook = self.lib.mkQuietbookPackage { inherit pkgs; };
            default = quietbook;
          }))
          {
            x86_64-linux = {
              iso = self.nixosConfigurations.quietbook-iso.config.system.build.isoImage;
              macbook-air-iso = self.nixosConfigurations.quietbook-iso.config.system.build.isoImage;
              vm = self.nixosConfigurations.quietbook-vm.config.system.build.vm;
            };
            aarch64-linux.rpi-sd = self.nixosConfigurations.quietbook-rpi.config.system.build.sdImage;
          };

      apps =
        nixpkgs.lib.recursiveUpdate
          (forAllSystems (pkgs: {
            default = {
              type = "app";
              program = nixpkgs.lib.getExe self.packages.${pkgs.stdenv.hostPlatform.system}.quietbook;
              meta.description = "Run QuietBook";
            };
          }))
          {
            x86_64-linux.vm = {
              type = "app";
              program = nixpkgs.lib.getExe self.packages.x86_64-linux.vm;
              meta.description = "Run the QuietBook appliance in QEMU";
            };
          };

      # Import `default` for the whole appliance, then set services.quietbook.enable = true.
      nixosModules = {
        airgap = import ./nixos/modules/airgap.nix;
        macbook-intel = import ./nixos/modules/hardware-macbook-intel.nix;
        quietbook = import ./nixos/modules/quietbook.nix;
        default.imports = [
          self.nixosModules.airgap
          self.nixosModules.quietbook
        ];
      };

      checks = nixpkgs.lib.genAttrs [ "x86_64-linux" "aarch64-linux" ] (system: {
        modules = import ./nixos/tests/modules.nix {
          pkgs = nixpkgs.legacyPackages.${system};
          modules = [ self.nixosModules.default ];
        };
        images = import ./nixos/tests/images.nix {
          pkgs = nixpkgs.legacyPackages.${system};
          configurations = self.nixosConfigurations;
        };
        install = import ./nixos/tests/install.nix { pkgs = nixpkgs.legacyPackages.${system}; };
      });

      devShells = forAllSystems (
        pkgs:
        let
          inherit (self.packages.${pkgs.stdenv.hostPlatform.system}.quietbook) runtimeLibs;
        in
        {
          default = pkgs.mkShell {
            packages = [
              pkgs.bazel_9
              pkgs.clang-tools
              pkgs.pkg-config
              pkgs.qemu
            ];
            buildInputs = runtimeLibs;
            env = {
              # Use this Bazel even when .bazelversion names another 9.x release.
              USE_BAZEL_VERSION = pkgs.bazel_9.version;
            }
            // pkgs.lib.optionalAttrs pkgs.stdenv.hostPlatform.isLinux {
              LD_LIBRARY_PATH = pkgs.lib.makeLibraryPath runtimeLibs;
            };
          };
        }
      );
    };
}
