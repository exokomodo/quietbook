# The air gap: what keeps a QuietBook computer offline. It is short so that a parent can check it.
# mkForce means that no other part of the system can turn these back on by accident.
{ lib, ... }:

{
  # 1. Nothing that joins a network, and nothing that listens on one.
  networking.networkmanager.enable = lib.mkForce false;
  networking.modemmanager.enable = lib.mkForce false;
  networking.wireless.enable = lib.mkForce false; # Wi-Fi
  networking.wireless.iwd.enable = lib.mkForce false; # Wi-Fi
  networking.dhcpcd.enable = lib.mkForce false;
  networking.useDHCP = lib.mkForce false;
  hardware.bluetooth.enable = lib.mkForce false;
  services.avahi.enable = lib.mkForce false; # finds devices on the network
  services.openssh.enable = lib.mkForce false; # remote login
  services.timesyncd.enable = lib.mkForce false; # sets the clock from the internet

  # 2. Drivers for common network hardware never load by themselves.
  boot.blacklistedKernelModules = [
    # Wi-Fi
    "cfg80211"
    "mac80211"
    "iwlwifi"
    "ath9k"
    "ath10k_pci"
    "rtw88_core"
    "rtw89_core"
    "brcmfmac"
    "brcmsmac"
    "b43"
    "bcma"
    "wl"
    "ssb"
    "mt76"
    "rtl8xxxu"
    # Ethernet
    "e1000e"
    "r8169"
    "igb"
    "igc"
    "atl1c"
    "tg3"
    "ax88179_178a"
    "r8152"
    # Bluetooth
    "btusb"
    "bluetooth"
    "btrtl"
    "btintel"
    "btbcm"
  ];

  # 3. If some other network device works anyway, such as a phone plugged in by USB, the firewall drops
  # everything in both directions. Only "lo", the computer talking to itself, is allowed.
  networking.firewall.enable = lib.mkForce true;
  networking.firewall.allowedTCPPorts = lib.mkForce [ ];
  networking.firewall.allowedUDPPorts = lib.mkForce [ ];
  networking.nftables.enable = lib.mkForce true;
  networking.nftables.tables.airgap = {
    family = "inet";
    content = ''
      chain input { type filter hook input priority 0; policy drop; iifname "lo" accept; }
      chain output { type filter hook output priority 0; policy drop; oifname "lo" accept; }
      chain forward { type filter hook forward priority 0; policy drop; }
    '';
  };
}
