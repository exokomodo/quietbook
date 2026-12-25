# Turns a computer into a QuietBook: it starts straight into QuietBook, with nothing else to open.
# Import airgap.nix too, to keep it offline.
{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.services.quietbook;

  dataDir = "/var/lib/quietbook";
  usbPackDir = "/run/quietbook-usb";

  command = lib.escapeShellArgs (
    [
      (lib.getExe pkgs.cage)
      "-s"
      "--"
      (lib.getExe' cfg.package "quietbook")
      "--kiosk"
      "--data-dir"
      dataDir
      "--usb-pack-dir"
      usbPackDir
    ]
    ++ lib.optionals cfg.littlesMode [
      "--littles"
      "--room"
      cfg.littlesRoom
    ]
  );

  # The same folder name that (quietbook profiles) would choose.
  slug = name: lib.replaceStrings [ " " ] [ "-" ] (lib.toLower name);
  slugs = map slug cfg.profiles;
  displayName = name: lib.toUpper (lib.substring 0 1 name) + lib.substring 1 (-1) name;

  # What (quietbook profiles) reads at startup. Settings that are missing keep their defaults.
  settings = pkgs.writeText "profiles.dron" ''
    ((profiles ${
      lib.concatMapStringsSep " " (name: ''("${slug name}" "${displayName name}")'') cfg.profiles
    }) (write-enabled? ${if cfg.enableWriteRoom then "#t" else "#f"}))
  '';
in
{
  options.services.quietbook = {
    enable = lib.mkEnableOption "QuietBook as the only thing this computer runs";

    package = lib.mkOption {
      type = lib.types.package;
      default = pkgs.callPackage ../../nix/quietbook-pkg.nix { };
      defaultText = lib.literalExpression "pkgs.callPackage ../../nix/quietbook-pkg.nix { }";
      description = "The QuietBook package to run.";
    };

    littlesMode = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = "Start in Littles Mode, the simpler mode for the youngest kids, locked to one room.";
    };

    littlesRoom = lib.mkOption {
      type = lib.types.enum [
        "art"
        "music"
      ];
      default = "music";
      description = "The room that {option}`services.quietbook.littlesMode` is locked to.";
    };

    enableWriteRoom = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = "Show the Write room. Applies to the first start only; after that, use the Parent Menu.";
    };

    enablePrinting = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = ''
        Print to a printer plugged in by USB. Network printers are never looked for. Name the printer with
        {option}`hardware.printers.ensurePrinters` and {option}`hardware.printers.ensureDefaultPrinter`.
      '';
    };

    enableDebugConsole = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = ''
        Offer login prompts on the other virtual terminals (Ctrl+Alt+F2 and up). To log in, some user
        needs a password; the `quietbook` user has none.
      '';
    };

    defaultVolumePercent = lib.mkOption {
      type = lib.types.ints.between 0 100;
      default = 70;
      description = "The volume at each start, in percent.";
    };

    profiles = lib.mkOption {
      type = lib.types.listOf (lib.types.strMatching "[A-Za-z0-9_-][A-Za-z0-9 _-]{0,39}");
      default = [ "explorer" ];
      example = [
        "Ada"
        "Mary Ann"
      ];
      description = "The kids who use this computer. Applies to the first start only; after that, use the Parent Menu.";
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = cfg.profiles != [ ] && lib.allUnique slugs && !lib.elem "shared" slugs;
        message = ''
          services.quietbook.profiles needs at least one name, no two names that differ only in capitals or
          in spaces and hyphens, and no "shared", which QuietBook uses for its own settings.
        '';
      }
    ];

    # Quiet startup. "quiet" also silences the initrd; NixOS has removed boot.initrd.verbose.
    boot.consoleLogLevel = 0;
    boot.kernelParams = [ "quiet" ];
    boot.plymouth.enable = true;

    # The user, who has no password and no administrator rights
    users.groups.quietbook = { };
    users.users.quietbook = {
      isNormalUser = true;
      group = "quietbook";
      home = dataDir;
      homeMode = "0750";
      extraGroups = [
        "audio"
        "video"
        "input"
      ];
    };

    # "C" copies the settings only if there are none yet, so it never undoes the Parent Menu.
    systemd.tmpfiles.rules = [
      "d ${dataDir} 0750 quietbook quietbook -"
      "d ${dataDir}/shared 0755 quietbook quietbook -"
      "C ${dataDir}/shared/profiles.dron 0644 quietbook quietbook - ${settings}"
      "d ${usbPackDir} 0755 root root -"
    ];

    # Screen. Mesa includes lavapipe, which draws on the CPU where the graphics card has no Vulkan.
    hardware.graphics.enable = true;
    services.greetd = {
      enable = true;
      settings.default_session = {
        inherit command;
        user = "quietbook";
      };
    };
    environment.sessionVariables = lib.mkIf cfg.enablePrinting { QUIETBOOK_ENABLE_PRINT = "1"; };

    # Sound
    security.rtkit.enable = true;
    services.pipewire = {
      enable = true;
      alsa.enable = true;
      pulse.enable = true;
      wireplumber.enable = true;
    };
    systemd.user.services.quietbook-volume = {
      description = "Set the QuietBook starting volume";
      wantedBy = [ "default.target" ];
      wants = [ "wireplumber.service" ];
      after = [ "wireplumber.service" ];
      unitConfig.ConditionUser = "quietbook";
      # The sound card can take a while to appear, so keep trying for a minute.
      startLimitIntervalSec = 120;
      startLimitBurst = 30;
      serviceConfig = {
        Type = "oneshot";
        ExecStart = "${lib.getExe' pkgs.wireplumber "wpctl"} set-volume @DEFAULT_AUDIO_SINK@ ${toString cfg.defaultVolumePercent}%";
        Restart = "on-failure";
        RestartSec = 2;
      };
    };

    # Speech, without the 700 MB of MBROLA voices that QuietBook never selects. For a more natural voice, set
    # environment.sessionVariables.QUIETBOOK_PIPER_MODEL to a Piper voice (an .onnx file, with its .onnx.json).
    environment.systemPackages = [ (pkgs.espeak-ng.override { mbrolaSupport = false; }) ];

    # Printing, by USB only
    services.printing = lib.mkIf cfg.enablePrinting {
      enable = true;
      browsing = false;
      browsed.enable = false;
      listenAddresses = [ "localhost:631" ];
      allowFrom = [ "localhost" ];
    };

    # Power button, lid, and virtual terminals
    services.logind.settings.Login = {
      HandlePowerKey = "poweroff";
      HandleLidSwitch = "suspend";
    }
    // lib.optionalAttrs (!cfg.enableDebugConsole) {
      NAutoVTs = 0;
      ReserveVT = 0;
    };

    # USB packs: a FAT32 or exFAT stick named QUIETBOOK is mounted read-only while it is plugged in.
    services.udev.extraRules = ''
      SUBSYSTEM=="block", ENV{ID_BUS}=="usb", ENV{ID_FS_LABEL}=="QUIETBOOK", ENV{ID_FS_TYPE}=="vfat|exfat", SYMLINK+="quietbook_usb", TAG+="systemd"
    '';
    systemd.mounts = [
      {
        description = "QuietBook USB pack";
        what = "/dev/quietbook_usb";
        where = usbPackDir;
        type = "auto";
        options = "ro,noexec,nosuid,nodev,umask=022";
        wantedBy = [ "dev-quietbook_usb.device" ];
        bindsTo = [ "dev-quietbook_usb.device" ];
        after = [ "dev-quietbook_usb.device" ];
      }
    ];
  };
}
