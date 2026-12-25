# Evaluates the appliance modules, without building or booting anything, and checks what they promise.
{ pkgs, modules }:

let
  inherit (pkgs) lib;

  eval =
    config:
    (import (pkgs.path + "/nixos/lib/eval-config.nix") {
      system = null;
      modules = modules ++ [
        {
          nixpkgs.pkgs = pkgs;
          system.stateVersion = lib.trivial.release;
          boot.loader.grub.enable = false;
          fileSystems."/" = {
            device = "/dev/disk/by-label/nixos";
            fsType = "ext4";
          };
          services.quietbook = {
            enable = true;
            package = pkgs.writeShellScriptBin "quietbook" "";
          };
        }
        config
      ];
    }).config;

  default = eval { };
  # A base system that turns networking on, and every QuietBook option changed.
  other = eval {
    networking.networkmanager.enable = true;
    networking.useDHCP = true;
    networking.firewall.enable = false;
    networking.firewall.allowedTCPPorts = [ 80 ];
    networking.firewall.allowedUDPPorts = [ 53 ];
    hardware.bluetooth.enable = true;
    services.avahi.enable = true;
    services.openssh.enable = true;
    services.quietbook = {
      littlesMode = true;
      littlesRoom = "art";
      enableWriteRoom = true;
      enablePrinting = true;
      enableDebugConsole = true;
      defaultVolumePercent = 40;
      profiles = [
        "ada"
        "Mary Ann"
      ];
    };
  };

  command = config: config.services.greetd.settings.default_session.command;
  # The settings file copied at the first start. It is compared in the build below, because reading it here
  # would need a builder for the system being checked.
  seed =
    config:
    lib.last (
      lib.splitString " " (
        lib.findFirst (lib.hasPrefix "C /var/lib/quietbook/shared/profiles.dron ")
          (throw "no settings are copied")
          config.systemd.tmpfiles.rules
      )
    );
  offline =
    config:
    !config.networking.networkmanager.enable
    && !config.networking.wireless.enable
    && !config.networking.dhcpcd.enable
    && !config.networking.useDHCP
    && !config.hardware.bluetooth.enable
    && !config.services.avahi.enable
    && !config.services.openssh.enable
    && !config.services.timesyncd.enable
    && config.networking.firewall.enable
    && config.networking.firewall.allowedTCPPorts == [ ]
    && config.networking.firewall.allowedUDPPorts == [ ]
    && lib.all (name: lib.elem name config.boot.blacklistedKernelModules) [
      "iwlwifi"
      "e1000e"
      "btusb"
    ];
  # Whether the options are accepted, including the modules' assertions.
  accepts =
    quietbook:
    let
      config = eval { services.quietbook = quietbook; };
      result = builtins.tryEval (
        builtins.deepSeq (removeAttrs config.services.quietbook [ "package" ]) (
          lib.all (a: a.assertion) config.assertions
        )
      );
    in
    result.success && result.value;

  tests = {
    "offline by default" = offline default;
    "offline even if the base system turns networking on" = offline other;
    "valid by default" = accepts { };
    "kiosk command" =
      lib.hasSuffix "/bin/quietbook --kiosk --data-dir /var/lib/quietbook --usb-pack-dir /run/quietbook-usb" (
        command default
      );
    "kiosk command in Littles Mode" = lib.hasSuffix " --littles --room art" (command other);
    "kiosk user" = default.services.greetd.settings.default_session.user == "quietbook";
    "printing off by default" =
      !default.services.printing.enable
      && !(default.environment.sessionVariables ? QUIETBOOK_ENABLE_PRINT);
    "printing is local only" =
      other.services.printing.enable
      && !other.services.printing.browsing
      && !other.services.printing.browsed.enable
      && other.services.printing.listenAddresses == [ "localhost:631" ]
      && other.services.printing.allowFrom == "Allow localhost"
      && other.environment.sessionVariables.QUIETBOOK_ENABLE_PRINT == "1";
    "no login prompts" = default.services.logind.settings.Login.NAutoVTs == 0;
    "login prompts for debugging" = !(other.services.logind.settings.Login ? NAutoVTs);
    "rejects an unsafe profile name" = !accepts { profiles = [ "../ada" ]; };
    "rejects a reserved profile name" = !accepts { profiles = [ "Shared" ]; };
    "rejects profiles that would share a folder" =
      !accepts {
        profiles = [
          "Ada"
          "ada"
        ];
      };
    "rejects no profiles" = !accepts { profiles = [ ]; };
    "rejects a volume over 100" = !accepts { defaultVolumePercent = 101; };
  };
  failed = lib.attrNames (lib.filterAttrs (_: passed: !passed) tests);
in
if failed == [ ] then
  pkgs.runCommand "quietbook-modules-test" { } ''
    diff ${seed default} - <<'EOF'
    ((profiles ("explorer" "Explorer")) (write-enabled? #f))
    EOF
    diff ${seed other} - <<'EOF'
    ((profiles ("ada" "Ada") ("mary-ann" "Mary Ann")) (write-enabled? #t))
    EOF
    touch $out
  ''
else
  throw "nixos/tests/modules.nix failed: ${lib.concatStringsSep "; " failed}"
