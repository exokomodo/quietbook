# QuietBook in a QEMU window, for trying it out and for development: nix run .#vm
# It keeps its files in quietbook.qcow2, in the folder it is started from.
{ lib, ... }:

{
  imports = [
    ../modules/airgap.nix
    ../modules/quietbook.nix
  ];

  services.quietbook = {
    enable = true;
    # Ctrl+Alt+F2 in the VM, then log in as root. There is no password.
    enableDebugConsole = true;
  };
  users.users.root.initialHashedPassword = "";

  networking.hostName = "quietbook";
  system.stateVersion = lib.trivial.release;
  documentation.enable = false;

  # Only the VM is ever started, but NixOS wants every system to have a disk.
  boot.loader.grub.enable = false;
  fileSystems."/" = {
    device = "/dev/disk/by-label/nixos";
    fsType = "ext4";
  };

  virtualisation.vmVariant.virtualisation = {
    memorySize = 3072;
    cores = 2;
    qemu.networkingOptions = lib.mkForce [ "-nic none" ];
    # virtio-gpu has no Vulkan here, so Mesa draws on the CPU with lavapipe. Without a named -audiodev, QEMU
    # picks a sound system that the host has.
    qemu.options = [
      "-vga none"
      "-device virtio-gpu-pci"
      "-device intel-hda"
      "-device hda-output"
    ];
  };
}
