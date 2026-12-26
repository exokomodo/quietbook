# Whether an evaluated system keeps the promises in ../modules/airgap.nix.
{ lib }:
config:
!config.networking.networkmanager.enable
&& !config.networking.wireless.enable
&& !config.networking.wireless.iwd.enable
&& !config.networking.dhcpcd.enable
&& !config.networking.useDHCP
&& !config.hardware.bluetooth.enable
&& !config.services.avahi.enable
&& !config.services.openssh.enable
&& !config.services.timesyncd.enable
&& config.networking.firewall.enable
&& config.networking.firewall.allowedTCPPorts == [ ]
&& config.networking.firewall.allowedUDPPorts == [ ]
&& config.networking.nftables.tables ? airgap
&& lib.all (name: lib.elem name config.boot.blacklistedKernelModules) [
  "iwlwifi"
  "brcmfmac"
  "brcmsmac"
  "b43"
  "bcma"
  "wl"
  "ssb"
  "e1000e"
  "btusb"
]
