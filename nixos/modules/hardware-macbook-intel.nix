# Hardware support for Intel MacBook Air (x86_64) laptops, using pure-FOSS drivers and daemons
# (no unfree microcode, so pure flakes with allowUnfree = false evaluate cleanly).
{
  lib,
  pkgs,
  ...
}:

{
  config = lib.mkIf pkgs.stdenv.hostPlatform.isx86_64 {
    # Make F2/F5/F10 work directly without holding Fn, and keep Option/Command in standard positions.
    boot.kernelParams = [
      "hid_apple.fnmode=2"
      "hid_apple.swap_opt_cmd=0"
    ];

    # Apple SMC fan/thermal sensors and Intel CPU temperature sensors.
    boot.kernelModules = [
      "applesmc"
      "coretemp"
    ];

    # Apple PCIe/NVMe/SATA SSDs, USB live sticks, and MacBook Air built-in keyboard/multitouch trackpad.
    boot.initrd.availableKernelModules = [
      "xhci_pci"
      "ehci_pci"
      "ahci"
      "nvme"
      "usbhid"
      "hid_apple"
      "bcm5974"
      "applespi"
      "spi_pxa2xx_platform"
      "usb_storage"
      "sd_mod"
      "sdhci_pci"
    ];

    # FOSS thermal and fan management for Intel MacBooks.
    services.mbpfan.enable = true;
    services.thermald.enable = true;

    # FOSS Intel iGPU support alongside Mesa/lavapipe already enabled by quietbook.nix.
    hardware.graphics.extraPackages = [
      pkgs.intel-media-driver
      pkgs.intel-vaapi-driver
    ];
  };
}
