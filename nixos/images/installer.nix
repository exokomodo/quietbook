# quietbook-install: puts QuietBook on a computer's own disk. A parent has to run it; nothing else does.
# The finished system is built in advance and carried along, because installing happens offline.
{
  lib,
  pkgs,
  # The QuietBook package to install
  package,
  # More NixOS modules for the installed system
  modules ? [ ],
}:

let
  installed = import (pkgs.path + "/nixos/lib/eval-config.nix") {
    system = null;
    modules = modules ++ [
      ../modules/airgap.nix
      ../modules/hardware-macbook-intel.nix
      ../modules/quietbook.nix
      {
        nixpkgs.pkgs = pkgs;
        system.stateVersion = lib.trivial.release;
        services.quietbook = {
          enable = true;
          inherit package;
        };

        # The computer is not known in advance.
        hardware.enableAllHardware = true;
        hardware.enableRedistributableFirmware = true;
        documentation.enable = false;

        # Start from the disk's standard location, and leave the firmware's own settings alone.
        boot.loader.systemd-boot.enable = true;
        boot.loader.systemd-boot.editor = false;
        boot.loader.efi.canTouchEfiVariables = false;
        boot.loader.timeout = 0;

        # quietbook-install.sh makes these.
        fileSystems."/" = {
          device = "/dev/disk/by-label/QB_ROOT";
          fsType = "ext4";
        };
        fileSystems."/boot" = {
          device = "/dev/disk/by-label/QB_BOOT";
          fsType = "vfat";
          options = [ "umask=0077" ];
        };
        fileSystems."/var/lib/quietbook" = {
          device = "/dev/disk/by-label/QB_DATA";
          fsType = "ext4";
        };
      }
    ];
  };
in
pkgs.writeShellApplication {
  name = "quietbook-install";
  runtimeInputs = [
    pkgs.dosfstools
    pkgs.e2fsprogs
    pkgs.gawk
    pkgs.gnugrep
    pkgs.nixos-install
    pkgs.systemd # udevadm
    pkgs.util-linux
  ];
  runtimeEnv.QUIETBOOK_SYSTEM = installed.config.system.build.toplevel;
  passthru = {
    inherit installed;
  };
  text = builtins.readFile ./quietbook-install.sh;
}
