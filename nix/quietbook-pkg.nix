# QuietBook for Nix, in one of two modes:
#
#   distTarball = null (default): build //quietbook:quietbook_dist from source with Bazel. The sandbox
#     has no network, so `bazelVendor` downloads Bazel's external archives first, checked against
#     bazelVendorHashes. After changing MODULE.bazel.lock or flake.lock, run
#     nix/update-bazel-vendor.sh on each system.
#
#   distTarball = <path>: unpack a tarball built by
#     `bazel build --config=release //quietbook:quietbook_tarball`, with no Bazel in the sandbox.
#
# Both install the same tree:
#   bin/quietbook
#   share/quietbook/cartridges/quietbook/main.scm
#   share/quietbook/lib/quietbook/*.sld
#   share/quietbook/simplogic/lib/simplogic/*.sld
{
  lib,
  stdenv,
  makeWrapper,
  autoPatchelfHook,
  cacert,
  cctools,
  bazel_9,
  pkg-config,
  python3,
  writeText,
  # Libraries SDL3 opens at run time (Linux)
  alsa-lib,
  dbus,
  libdecor,
  libdrm,
  libgbm,
  libGL,
  libpulseaudio,
  libx11,
  libxcursor,
  libxext,
  libxfixes,
  libxi,
  libxkbcommon,
  libxrandr,
  libxscrnsaver,
  libxtst,
  mesa,
  pipewire,
  udev,
  vulkan-loader,
  wayland,
  # Offline speech
  espeak-ng,
  piper-tts ? null,
  # Build modes, see above
  distTarball ? null,
  bazelVendorHash ? null,
}:

let
  inherit (stdenv.hostPlatform) isDarwin isLinux system;

  # One per system, because Bazel downloads some tools built for the CPU. A system missing here fails
  # with a hash mismatch until nix/update-bazel-vendor.sh fills it in.
  bazelVendorHashes = {
    aarch64-darwin = lib.fakeHash;
    aarch64-linux = "sha256-qS/l++BFGofp/D0mtkiwbykCTIai+dOfsB1vKMiARVc=";
    x86_64-darwin = lib.fakeHash;
    x86_64-linux = "sha256-2J4qQnkiN+i7xuZBG6oD2wJSL76n+ljmsrwwRtf6CMA=";
  };

  fromSource = distTarball == null;

  runtimeLibs = lib.optionals isLinux [
    alsa-lib
    dbus
    libdecor
    libdrm
    libgbm
    libGL
    libpulseaudio
    libx11
    libxcursor
    libxext
    libxfixes
    libxi
    libxkbcommon
    libxrandr
    libxscrnsaver
    libxtst
    mesa
    pipewire
    udev
    vulkan-loader
    wayland
  ];

  # nixpkgs builds Piper with its voice-training tools, which bring in PyTorch. QuietBook only speaks.
  piper =
    (piper-tts.override {
      withAlignment = false;
      withHTTP = false;
      withJapanese = false;
      withTrain = false;
    }).overridePythonAttrs
      {
        doCheck = false; # the tests need the parts left out
        pythonImportsCheck = [ "piper" ];
      };

  ttsBins = [
    # MBROLA adds nearly 700 MB of voices that QuietBook never selects.
    (espeak-ng.override { mbrolaSupport = false; })
  ]
  ++ lib.optional (piper-tts != null && lib.meta.availableOn stdenv.hostPlatform piper-tts) piper;

  # Only what Bazel reads, so that editing docs or Nix files does not rebuild QuietBook.
  source = lib.fileset.toSource {
    root = ../.;
    fileset = lib.fileset.unions [
      ../.bazelignore
      ../.bazelrc
      ../BUILD.bazel
      ../MODULE.bazel
      ../MODULE.bazel.lock
      ../defs.bzl
      ../quietbook
      ../third_party/summa
    ];
  };

  # Some of SDL3's dependencies run Python tools while building. By default Bazel downloads a Python for
  # the CPU and starts it through /usr/bin/env; neither works in the Nix sandbox, so use nixpkgs' Python.
  pythonToolchain = writeText "BUILD.bazel" ''
    load("@@rules_python+//python:py_runtime.bzl", "py_runtime")
    load("@@rules_python+//python:py_runtime_pair.bzl", "py_runtime_pair")

    py_runtime(
        name = "runtime",
        interpreter_path = "${python3.interpreter}",
        python_version = "PY3",
        stub_shebang = "#!${python3.interpreter}",
    )

    py_runtime_pair(
        name = "runtime_pair",
        py3_runtime = ":runtime",
    )

    toolchain(
        name = "python",
        toolchain = ":runtime_pair",
        toolchain_type = "@@rules_python+//python:toolchain_type",
    )
  '';

  postPatch = lib.optionalString fromSource ''
    install -Dm644 ${pythonToolchain} nix-toolchain/BUILD.bazel
  '';

  bazelFlags = lib.concatStringsSep " " [
    "--curses=no --disk_cache= --repo_contents_cache="
    "--repository_cache=\"$NIX_BUILD_TOP/repository-cache\""
  ];

  bazelBuild = lib.concatStringsSep " " (
    [
      "bazel --batch build --config=release --extra_toolchains=//nix-toolchain:python --jobs=\"$NIX_BUILD_CORES\" ${bazelFlags}"
    ]
    # Nix's macOS sandbox cannot hold Bazel's.
    ++ lib.optional isDarwin "--spawn_strategy=local"
  );

  bazelTools = [ bazel_9 ] ++ lib.optional isDarwin cctools;

  # Bazel's repository cache: the external archives as downloaded, stored by checksum.
  # nixpkgs' Bazel can be newer than .bazelversion and read registry files that MODULE.bazel.lock lacks.
  # Bazel caches only files whose checksum it knows, so the first command completes the lock, the second
  # downloads with it, and the offline build uses the completed lock too.
  bazelVendor = stdenv.mkDerivation {
    name = "quietbook-bazel-vendor";
    src = source;
    inherit postPatch;
    nativeBuildInputs = bazelTools;
    env.SSL_CERT_FILE = "${cacert}/etc/ssl/certs/ca-bundle.crt";
    impureEnvVars = lib.fetchers.proxyImpureEnvVars;
    buildPhase = ''
      runHook preBuild
      export HOME="$NIX_BUILD_TOP"
      bazel --batch mod deps --lockfile_mode=update ${bazelFlags} >/dev/null
      ${bazelBuild} --nobuild //quietbook:quietbook_dist
      runHook postBuild
    '';
    installPhase = ''
      runHook preInstall
      mkdir "$out"
      cp -r "$NIX_BUILD_TOP/repository-cache" MODULE.bazel.lock "$out"
      runHook postInstall
    '';
    dontFixup = true;
    outputHashMode = "recursive";
    outputHash = if bazelVendorHash != null then bazelVendorHash else bazelVendorHashes.${system};
  };
in
stdenv.mkDerivation {
  pname = "quietbook";
  version = "0.1.0"; # keep equal to MODULE.bazel

  src = if fromSource then source else distTarball;
  dontUnpack = !fromSource;
  inherit postPatch;
  strictDeps = true;

  nativeBuildInputs = [
    makeWrapper
  ]
  ++ lib.optional isLinux autoPatchelfHook
  ++ lib.optionals fromSource (bazelTools ++ [ pkg-config ]);

  buildInputs = runtimeLibs;

  # SDL can also use these if present; nixpkgs has neither.
  autoPatchelfIgnoreMissingDeps = [
    "libGLES_CM.so.1"
    "libsteam_api.so"
  ];

  buildPhase = lib.optionalString fromSource ''
    runHook preBuild
    export HOME="$NIX_BUILD_TOP"
    cp -r ${bazelVendor}/repository-cache "$NIX_BUILD_TOP"
    cp ${bazelVendor}/MODULE.bazel.lock .
    chmod -R u+w "$NIX_BUILD_TOP/repository-cache" MODULE.bazel.lock
    ${bazelBuild} //quietbook:quietbook_dist
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    mkdir -p "$out"
    ${
      if fromSource then
        ''cp -rL bazel-bin/quietbook/quietbook_dist/. "$out"''
      else
        ''tar -xzf "$src" -C "$out"''
    }
    chmod -R u+w "$out"
    wrapProgram "$out/bin/quietbook" \
      --set QUIETBOOK_DATA_DIR "$out/share/quietbook" \
      ${lib.optionalString isLinux ''
        --set-default SDL_VIDEODRIVER "wayland,x11" \
        --prefix LD_LIBRARY_PATH : "${lib.makeLibraryPath runtimeLibs}" \
      ''} --prefix PATH : "${lib.makeBinPath ttsBins}"
    runHook postInstall
  '';

  # Boots the first room, so a missing file or library fails the build.
  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    "$out/bin/quietbook" --headless --data-dir "$NIX_BUILD_TOP/state" --dump-dron
    test -f "$out/share/quietbook/simplogic/lib/simplogic/kernel.sld"
    runHook postInstallCheck
  '';

  passthru = {
    inherit runtimeLibs;
  }
  // lib.optionalAttrs fromSource { inherit bazelVendor; };

  meta = {
    description = "Calm, offline, keyboard-first computer environment for kids";
    homepage = "https://github.com/exokomodo/quietbook";
    license = lib.licenses.mit0;
    mainProgram = "quietbook";
    platforms = lib.platforms.linux ++ lib.platforms.darwin;
  };
}
