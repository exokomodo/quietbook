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

      packages = forAllSystems (pkgs: rec {
        quietbook = self.lib.mkQuietbookPackage { inherit pkgs; };
        default = quietbook;
      });

      apps = forAllSystems (pkgs: {
        default = {
          type = "app";
          program = nixpkgs.lib.getExe self.packages.${pkgs.stdenv.hostPlatform.system}.quietbook;
          meta.description = "Run QuietBook";
        };
      });

      # Import `default` for the whole appliance, then set services.quietbook.enable = true.
      nixosModules = {
        airgap = import ./nixos/modules/airgap.nix;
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
