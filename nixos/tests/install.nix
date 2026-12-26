# Runs quietbook-install in a virtual machine, then starts a second one from the disk it wrote.
{ pkgs }:

let
  # Stands in for QuietBook. It proves that the kiosk starts and can save.
  package = pkgs.writeShellScriptBin "quietbook" ''
    touch /var/lib/quietbook/started
    exec sleep infinity
  '';
  installer = pkgs.callPackage ../images/installer.nix {
    inherit package;
    # Lets the test control the installed system.
    modules = [
      (pkgs.path + "/nixos/modules/testing/test-instrumentation.nix")
      { boot.consoleLogLevel = pkgs.lib.mkForce 7; }
    ];
  };
  qemu = import (pkgs.path + "/nixos/lib/qemu-common.nix") {
    inherit (pkgs) lib stdenv;
  };
in
pkgs.testers.runNixOSTest {
  name = "quietbook-install";

  nodes.installer = {
    environment.systemPackages = [
      installer
      pkgs.util-linux
    ];
    networking.useDHCP = false;
    virtualisation = {
      useEFIBoot = true;
      memorySize = 2048;
      emptyDiskImages = [
        1024 # vdb: too small
        24576 # vdc: the target
      ];
    };
  };

  testScript =
    { nodes, ... }:
    let
      inherit (nodes.installer.virtualisation) efi;
      # The x86 firmware does not start at all without this.
      smm = pkgs.lib.optionalString (
        pkgs.stdenv.hostPlatform.isx86 && efi.OVMF.systemManagementModeRequired
      ) " -machine q35,smm=on -global driver=cfi.pflash01,property=secure,value=on";
    in
    ''
      installer.start()
      installer.wait_for_unit("multi-user.target")

      def install(disk, answer):
          return f"printf '{answer}\\n' | script -qec 'quietbook-install {disk}' /dev/null >&2"

      with subtest("explains itself"):
          installer.succeed("quietbook-install --help | grep -q ERASE")

      with subtest("refuses what it should not erase"):
          installer.succeed("echo keep | dd of=/dev/vdc conv=notrunc")
          installer.fail("quietbook-install /dev/vdc </dev/null")  # nobody to ask
          installer.fail(install("/dev/vda", "ERASE"))  # in use
          installer.fail(install("/dev/vdb", "ERASE"))  # too small
          installer.fail(install("/dev/null", "ERASE"))  # not a disk
          installer.fail(install("/dev/vdc", "yes"))  # not confirmed
          installer.succeed("head -c 4 /dev/vdc | grep -qx keep")

      with subtest("installs"):
          installer.succeed(install("/dev/vdc", "ERASE"), timeout=1800)
          installer.fail("findmnt /mnt/quietbook")
          installer.shutdown()

      with subtest("the installed disk starts QuietBook and keeps its files"):
          target = create_machine(
              "${qemu.qemuBinary nodes.installer.virtualisation.qemu.package}"
              "${smm} -m 2048 -nic none -vga none -device virtio-gpu-pci"
              " -drive if=pflash,format=raw,unit=0,readonly=on,file=${efi.firmware}"
              # New firmware settings, as on another computer: nothing the installer did there may matter.
              " -drive if=pflash,format=raw,unit=1,snapshot=on,file=${efi.variables}"
              f" -drive file={installer.state_dir}/empty1.qcow2,if=virtio",
              name="target",
          )
          target.start()
          target.wait_for_unit("greetd.service")
          target.wait_for_file("/var/lib/quietbook/started")
          target.succeed("findmnt -no LABEL /var/lib/quietbook | grep -qx QB_DATA")
          target.succeed("test $(stat -c %U:%a /var/lib/quietbook) = quietbook:750")
          target.fail("command -v quietbook-install")
          target.shutdown()
    '';
}
