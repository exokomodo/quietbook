# QuietBook

**QuietBook** is a free, open-source (MIT-0), 100% clean-room, calm, strictly offline, keyboard-first computer environment for kids (ages 3–10+). It boots an old laptop, desktop, or Raspberry Pi straight into open-ended creative rooms with no desktop clutter, no browser, no Wi-Fi, no telemetry, no AI chatbots, and no gamified streaks.

QuietBook is built with **Bazel 9** on top of **[exokomodo/summa](https://github.com/exokomodo/summa)** (Komodo SDL3 GPU engine, R7RS `summa/scheme`, `simplogic` digital logic simulator, `summa/sfx`, `summa/color`, `summa/fuzzy`, `summa/expr`, `summa/pdf`, `summa/dron`, and `summa/path`) and packaged as an air-gapped **NixOS** kiosk flake (`iso`, `rpi-sd`, `vm`).

## Rooms

1. **Art** — Key-color painting with perceptual OKLab chord mixing (`summa/color`), canvas typing with Sticky Shift, simple turtle commands, step-by-step Time Travel rewind, and printable PDF export.
2. **Music** — Harmonious pentatonic/major keyboard, procedural instruments and drums (`summa/sfx`), 4-bar DJ looper, letter/phonics mode (offline TTS), and screen-dark No-Screen Music mode.
3. **Play** — Forgiving word/picture explorer (`summa/fuzzy` + procedural vector illustrations + offline TTS) and forgiving visual math/patterns (`summa/expr` + countable dots/abacus).
4. **Blocks** — Color-coded visual block programming language that compiles cleanly to readable R7RS Scheme with live output canvas, live Scheme code view, and one-key graduation into the Scheme Studio.
5. **Scheme** — Calm R7RS Scheme coding studio (`summa/scheme`) with multi-line editor, live REPL, curated starter scripts, and sandboxed turtle/music/logic output canvas.
6. **Logic** — Interactive digital logic gate simulator powered directly by `summa`'s `simplogic` kernel, presets (Light Switch, Half Adder, SR Latch, Oscillator, MUX 4:1, Decoder 2:4, 16-Bit Computer), keyboard switch control, and live waveform traces.
7. **Write** *(optional, toggled in Parent Menu)* — Distraction-free plain-text notebook for stories and school writing with auto-save and PDF export.

`Esc` or `~` opens the room switcher. `F10` or `Ctrl+Shift+P` opens the Parent Menu, which has kid profiles, Littles Mode (locked to Art or Music), No-Screen Music, the Write room setting, and USB packs.

A USB pack is a file named `quietbook-pack.dron` that adds family words to Play, each with the name of a picture that Play can draw:

```scheme
((words ("Grandma" "flower") ("Rex" "dog")))
```

## Architecture

- **Host & Build**: C23 host (`quietbook/`) compiled with Bazel 9 (`-std=c2x -Wall -Wextra -Wpedantic -Werror`), linking `third_party/summa` via `local_path_override`.
- **UI & Rooms**: R7RS Scheme cartridge and libraries (`quietbook/cartridges/quietbook/main.scm`, `quietbook/lib/quietbook/*.sld`) running on Komodo SDL3 GPU.
- **Sandboxed Kid Code**: Dedicated isolated `KmCartridge*` running kid Scheme programs between frames (zero VM re-entrancy) with bounded turtle, audio, and `simplogic` gate bridge primitives.
- **Air-Gapped Appliance OS**: NixOS flake (`flake.nix`, `nix/quietbook-pkg.nix`, `nixos/modules/airgap.nix`, `nixos/modules/quietbook.nix`, `nixos/images/{iso,rpi,vm}.nix`) launching `greetd` → `cage` → `quietbook --kiosk` with networking kernel modules blacklisted.

## Development Workflow

```sh
# Clone with summa submodule
git clone --recurse-submodules https://github.com/exokomodo/quietbook.git
cd quietbook

# Build and test with Bazel
bazel build --config=asan //...
bazel test --config=asan //...
bazel test --config=release //...
make check

# Run it in a window, or build the release tarball (bin/ and share/quietbook/)
make run
make dist
bazel run //:quietbook -- --help
```

### Nix

The flake needs Nix 2.27 or later, because it includes the summa submodule.

```sh
nix run .                      # build QuietBook from source and run it
nix develop                    # a shell with Bazel, clang-format, and QEMU
nix/update-bazel-vendor.sh     # after changing Bazel dependencies or flake.lock
```

To turn a NixOS computer into a QuietBook, import the modules. `nixosModules.default` is both the kiosk (`quietbook`) and the offline guarantee ([`airgap`](nixos/modules/airgap.nix), short enough to read through):

```nix
{
  imports = [ quietbook.nixosModules.default ];
  services.quietbook = {
    enable = true;
    profiles = [ "Ada" "Mary Ann" ]; # first start only; then use the Parent Menu
  };
}
```

The options are in [`nixos/modules/quietbook.nix`](nixos/modules/quietbook.nix), and `nix flake check` tests them. A FAT32 or exFAT USB stick named `QUIETBOOK` is mounted read-only for USB packs.

To package a tarball that Bazel already built, call `lib.mkQuietbookPackage { inherit pkgs; distTarball = ./quietbook-dist.tar.gz; }`.

## License

Code in this repository is licensed under [MIT No Attribution (MIT-0)](LICENSE) (`Copyright 2026 ExoKomodo`).
