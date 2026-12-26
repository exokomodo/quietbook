# Evaluates the bootable images, without building them, and checks what they promise.
{ pkgs, configurations }:

let
  inherit (pkgs) lib;

  offline = import ./offline.nix { inherit lib; };
  iso = configurations.quietbook-iso.config;
  tools = iso.specialisation.parent-tools.configuration;
  rpi = configurations.quietbook-rpi.config;
  vm = configurations.quietbook-vm.config.virtualisation.vmVariant;

  packageNames = config: map lib.getName config.environment.systemPackages;
  valid = config: lib.all (a: a.assertion) config.assertions;
  # Every system that a family or a developer can start.
  every =
    check:
    lib.all check [
      iso
      tools
      rpi
      vm
    ];

  tests = {
    "images are valid" = every valid;
    "images are offline" = every offline;
    "images have no web browser" = every (config: !lib.elem "w3m" (packageNames config));
    "kiosks start QuietBook" =
      lib.all (config: config.services.quietbook.enable && config.services.greetd.enable)
        [
          iso
          rpi
          vm
        ];

    "iso volume" = iso.isoImage.volumeID == "QUIETBOOK" && tools.isoImage.volumeID == "QUIETBOOK";
    "iso has the install helper" = lib.elem "quietbook-install" (packageNames iso);
    "nothing runs the install helper" =
      !lib.any (
        service:
        lib.hasInfix "quietbook-install" "${service.script} ${
          toString (service.serviceConfig.ExecStart or "")
        }"
      ) (lib.attrValues iso.systemd.services ++ lib.attrValues tools.systemd.services);
    "no login prompts in the iso kiosk" = iso.services.logind.settings.Login.NAutoVTs == 0;
    "parent tools are a console" = !tools.services.greetd.enable;

    "sd card is compressed" = rpi.sdImage.compressImage;
    # A label of QUIETBOOK would be mistaken for a USB pack, or the pack for the system.
    "sd card labels differ from USB packs" =
      !lib.elem "QUIETBOOK" [
        rpi.sdImage.rootVolumeLabel
        rpi.sdImage.firmwarePartitionName
      ];

    "vm has a console for developers" =
      vm.services.quietbook.enableDebugConsole && vm.users.users.root.initialHashedPassword == "";
    "vm memory" = vm.virtualisation.memorySize >= 2048 && vm.virtualisation.memorySize <= 4096;
  };
  failed = lib.attrNames (lib.filterAttrs (_: passed: !passed) tests);
in
if failed == [ ] then
  pkgs.runCommand "quietbook-images-test" { } "touch $out"
else
  throw "nixos/tests/images.nix failed: ${lib.concatStringsSep "; " failed}"
