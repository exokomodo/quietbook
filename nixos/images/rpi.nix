# The SD card for the Raspberry Pi 4, 5, 400, and 500. Everything is kept on the card.
{
  config,
  lib,
  modulesPath,
  pkgs,
  ...
}:

{
  imports = [
    "${modulesPath}/installer/sd-card/sd-image-aarch64.nix"
    ../modules/airgap.nix
    ../modules/quietbook.nix
  ];
  # Repair and network tools, and a web browser
  disabledModules = [ "profiles/base.nix" ];

  services.quietbook.enable = true;
  networking.hostName = "quietbook";
  system.stateVersion = lib.trivial.release;
  documentation.enable = false;

  image.baseName = "quietbook-raspberry-pi";
  sdImage.compressImage = true;
  # Not QUIETBOOK, which is the name of a USB pack: the two would be mixed up.
  sdImage.rootVolumeLabel = "QUIETBOOK_SD";

  # Picture and sound both go through HDMI, driven by vc4. Load it early, for the startup screen.
  boot.initrd.kernelModules = [ "vc4" ];
  # The base image also writes startup messages to a serial port, which would replace the startup screen.
  boot.kernelParams = [ "plymouth.ignore-serial-consoles" ];

  # The Pi 500 is a Pi 5 (revision D0) in a keyboard. Its boot loader asks for a hardware description of
  # its own, which Linux does not have yet, so give it that of the Pi 5.
  hardware.deviceTree.dtbSource = pkgs.runCommand "quietbook-dtbs" { } ''
    cp -r --no-preserve=mode ${config.hardware.deviceTree.kernelPackage}/dtbs $out
    cd $out/broadcom
    [ -e bcm2712-rpi-500.dtb ] || cp bcm2712-d-rpi-5-b.dtb bcm2712-rpi-500.dtb
  '';
}
