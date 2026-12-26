# The live USB stick for x86_64 computers. It runs from memory: it changes nothing on the computer, and
# forgets everything when the computer is turned off.
{
  config,
  lib,
  modulesPath,
  pkgs,
  ...
}:

{
  imports = [
    "${modulesPath}/installer/cd-dvd/installation-cd-minimal.nix"
    ../modules/airgap.nix
    ../modules/hardware-macbook-intel.nix
    ../modules/quietbook.nix
  ];
  disabledModules = [
    "profiles/base.nix" # repair and network tools, and a web browser
    "installer/cd-dvd/channel.nix" # the source code of all of nixpkgs
  ];

  services.quietbook.enable = true;

  # airgap.nix forces these off too. The installation CD would otherwise turn on remote login.
  services.openssh.enable = false;
  networking.wireless.enable = false;

  isoImage.volumeID = "QUIETBOOK";
  isoImage.squashfsCompression = "zstd";
  image.baseName = lib.mkForce "quietbook-${pkgs.stdenv.hostPlatform.system}";
  # A USB pack is also named QUIETBOOK. If one is plugged in during startup, prefer this stick.
  boot.initrd.services.udev.rules = ''
    SUBSYSTEM=="block", ENV{ID_FS_TYPE}=="iso9660", OPTIONS+="link_priority=100"
  '';

  # Leave out what the installation CD has for building and learning NixOS.
  documentation.enable = lib.mkForce false;
  documentation.nixos.enable = lib.mkForce false;
  documentation.man.enable = false;
  documentation.doc.enable = false;
  environment.defaultPackages = lib.mkForce [ ];
  programs.git.enable = false;
  system.extraDependencies = lib.mkForce [ ];

  # For parents. Nothing runs it automatically, and it asks before it erases a disk.
  environment.systemPackages = [
    (pkgs.callPackage ./installer.nix { inherit (config.services.quietbook) package; })
  ];

  # The startup menu has two entries: QuietBook, and a console for quietbook-install.
  isoImage.prependToMenuLabel = lib.mkDefault "QuietBook on ";
  isoImage.appendToMenuLabel = "";
  specialisation.parent-tools.configuration = {
    isoImage.prependToMenuLabel = "Parent tools (console) on ";
    services.greetd.enable = lib.mkForce false;
    services.quietbook.enableDebugConsole = true;
    services.getty.helpLine = lib.mkForce ''
      QuietBook parent tools. This computer has not been changed.

        sudo quietbook-install --help   how to put QuietBook on this computer's own disk
        sudo poweroff                   turn the computer off
    '';
  };
}
