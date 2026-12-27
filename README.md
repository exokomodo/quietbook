# QuietBook

**QuietBook** is a free, open-source (MIT-0), 100% clean-room, calm, strictly offline, keyboard-first computer environment for kids (ages 3–10+). Built primarily for older Intel MacBook Air (`x86_64`) laptops—and also supporting other `x86_64` PCs and Raspberry Pi—it boots straight into open-ended creative rooms with no desktop clutter, no browser, no Wi-Fi, no telemetry, no AI chatbots, and no gamified streaks.

QuietBook is built with **Bazel 9** on top of **[exokomodo/summa](https://github.com/exokomodo/summa)** (Komodo SDL3 GPU engine, R7RS `summa/scheme`, `simplogic` digital logic simulator, `summa/sfx`, `summa/color`, `summa/fuzzy`, `summa/expr`, `summa/pdf`, `summa/dron`, and `summa/path`) and packaged as an air-gapped **NixOS** kiosk flake (`macbook-air-iso` / `iso`, `rpi-sd`, `vm`).

## Rooms

1. **Art** — Key-color painting with perceptual OKLab chord mixing (`summa/color`), a see-through preview of the next mark's shape and color at the pointer or brush, canvas typing with Sticky Shift, simple turtle commands, step-by-step Time Travel rewind, and printable PDF export.
2. **Music** — Harmonious pentatonic/major keyboard, 21 instruments and 10 drums made by code (`summa/sfx`), 4-bar DJ looper that remembers the instrument of each note, and a No-Screen Music setting in the Parent Menu that rests the screen while the keys still play.
3. **Play** — Forgiving word/picture explorer (`summa/fuzzy` + procedural vector illustrations + offline TTS) and forgiving visual math/patterns (`summa/expr` + countable dots/abacus). Known things can be counted in any order, with digits or number words from zero to twenty: `3 x dog`, `dog times three`, and `2 dogs + 3 cats`. It has 234 pictures, from animals and food to family, places, and shapes, and 8 paint splashes for colors. It knows more than 1,400 everyday words for them, such as `kitty`, `woof`, and `t rex`, and shows and says the word as it was typed. Each time the room opens, the start screen suggests three other words as pictures to click. A word it has no picture for is shown in large letters, with up to three close words as pictures to click.
4. **Blocks** — Color-coded visual block programming language that compiles cleanly to readable code with live output canvas, a read-only live code view (`Tab` hides and shows it), and one key to go on in the Code room. Blocks make decisions with `if`, `if / else`, and `unless`, whose slots hold questions (such as `step > 10`) and numbers (sums, variables, and `random`). Fill a slot by dragging a block into it, or by pressing `S` to choose the slot and `P` to go to the palette. Click a number or some text to type a new one, or press `Enter` to open the first slot of the selected block: `Tab` goes to the next slot, `Enter` saves, and `Esc` cancels. Colors, notes, and drums open a list to pick from. `A` adds a block. Underneath, blocks and code are two views of one program: any program that can be read turns into blocks and back without losing its data or its comments. That includes code with logic gates, which are built in the Logic room and are not in the palette. "Open in Code" (`E`), or a click on a line of the code view, opens the program there, and "Open in Blocks" (`F4`) in the Code room brings it back. If nothing changed in Blocks, the text comes back exactly as it was typed. If the other room holds different work, that is kept one Time Travel step back in Blocks, or as the "Before Blocks" program in Code. The room switcher never carries a program over, and each kid has their own.
5. **Code** — Calm coding studio that uses R7RS Scheme (`summa/scheme`) with multi-line editor, live REPL, curated starter scripts, suggestions while typing (`Tab` accepts one, `Esc` closes them, and `Ctrl+Space` asks for them), a Functions panel (`F3`) that explains every function with an example to try or insert, and sandboxed turtle/music/logic output canvas. `F4` shows the program as blocks; if a mistake keeps it from being read, the cursor goes to the mistake and a message explains it. The notes, drums, and speech in a program play one after another, in order, and `(note 'c4 1 'flute)` chooses the instrument. `F9` starts a new program from a small moving picture, with the cursor where its drawing happens.
6. **Logic** — Interactive digital logic gate simulator powered directly by `summa`'s `simplogic` kernel, presets (Light Switch, Half Adder, SR Latch, Oscillator, MUX 4:1, Decoder 2:4, 16-Bit Computer), keyboard switch control, and live waveform traces. Select a wire to see a handle on each part of it, then drag a handle, or the wire itself, to tidy the circuit. Wires stay square and on the grid, and keep their shape when a gate moves. `T` or "Tidy" routes the selected wire again, or every wire if none is selected. `Ctrl/Cmd+Z` or "Undo" takes back a wire drag, Tidy, a new name, or a gate or wire that was moved, added, or deleted, and `Ctrl/Cmd+Y` or "Redo" brings it back. Both put back the whole circuit as it was then, switches included. To rename a part, double-click it, or select it and press `N` or "Name". `Enter` or a click elsewhere saves, `Esc` cancels, and an empty name brings back the usual one. The name shows on the part and in the waveform, which starts again when a switch, clock, or light gets a new name. The 16-Bit Computer runs programs that kids can write. Press `M`, or select `PROG-ROM` and press "Program", to see its 16 words, each with its value and its meaning ("add 5" or "stop"), and the word that comes next highlighted. For each word, choose an operation (`Left` and `Right`), choose whether it uses the last answer (`U`), and type a number, or press `W` to type the raw word. `H` switches between hexadecimal and binary. "Load" (`L`) has the demo, Count Up, Add Two Numbers, Doubling, Light Pattern, and the kid's own programs; "Save" (`Ctrl+S`) keeps the program under a name in the kid's profile. Loading, clearing (`C`), and editing put the computer back at its first word with the answer 0, where it waits for "Run" (`P`), and each of them can be undone. `Esc` closes the panel.
7. **Write** *(optional, toggled in Parent Menu)* — Distraction-free plain-text notebook for stories and school writing with auto-save and PDF export.

Blocks and Code show a program run one step at a time. `F5` runs and stops it (`R` also runs it in Blocks), `F6` pauses it and goes on, and `F7` does the next step; on a stopped program, `F7` starts it paused at its first step. A turtle, a rabbit, and a lightning bolt beside Run set the speed: Slow (0.8 seconds a step), Medium (0.3), or Instant. `F8` changes it too. Blocks starts at Medium and Code at Instant, and each kid's choice in each room lasts until QuietBook closes. The block and the code that are running are highlighted, with the pass of a `repeat` ("2 of 4") and the answer to a question (yes or no), and an arrowhead shows the turtle's place and heading. If a step fails, the highlight stays on it with a friendly message beside it. Editing the program stops it.

A program that defines a function `draw` with no arguments makes a moving picture. The code outside of functions runs once, and then QuietBook calls `(draw)` 30 times a second until the kid presses Stop, leaves the room, or edits the program. Variables made outside of `draw` keep their values from call to call, while each call starts with an empty page and the turtle back in the middle, facing up, with its pen down and the usual color. At Slow and Medium, each call plays one step at a time before the next one. An error stops the moving picture. A sound made in `draw` is skipped while an earlier one is still playing, so sounds do not pile up. In Code, small labels beside the program mark the part that "runs once" and the part that runs "again and again"; in Blocks, `draw` is the "again and again" block, which goes at the top level. Both rooms have a moving starter: "Bouncing Ball" in Code and "Merry-Go-Round" in Blocks.

Press `F1`, or click the "?" in the corner of any room, to open the guide at the page for that room. It is also a tile in the room switcher and a button in the Parent Menu, where it opens at the pages for parents. Each page has short sentences and either a picture with labels or a live example: a small copy of a real room with a goal, such as "Change the shape to a star". The example notices when the goal is met, "Start over" (`F4`) makes it new, and nothing in it is scored, saved, or mixed with the kid's own work. Its programs run in a sandbox of their own, and saving or printing in it is only practice. The guide covers every room. Its pages about functions list everything in the function library, each gate has a page with a table to click, and "Find mistakes" has three small broken programs to fix. `PgUp` and `PgDn` turn the pages, `F3` finds a page by its words, "Read to me" (`F5`) speaks the page, and "Try it in the room" (`F6`) opens the room. On a page with a picture, `Left` and `Right` turn the pages too. When a program in Blocks or Code fails, its friendly message says "See how to fix it (F1)", and a click on that or `F1` opens the page about that kind of mistake. `F1` or `Esc` closes the guide, and the room is exactly as it was, because the room, its program, and its sounds stop while the guide is open. Littles Mode shows only the pages for its room. In the dark of No-Screen Music, `F1` leaves the screen dark; the Parent Menu still opens the guide there.

`Esc` or `~` opens the room switcher. `F10` or `Ctrl+Shift+P` opens the Parent Menu, which has kid profiles, Littles Mode (locked to Art or Music), No-Screen Music, the Write room setting, USB packs, and the guide.

Rest the pointer on a control in any room, the room switcher, or the Parent Menu for half a second, and a tip says what it does and which key does the same. A click, a key, or a drag hides it. Hold `F1` for half a second to label every control on screen with its name and key; let go to hide the labels. (A shorter press opens the guide.) The labels leave out the parts on the Logic canvas, which have their names on them, except the one at the pointer. In Code, the tip for a word in the program says what that function does, or suggests a name if nothing has that one. In Logic, the tip for a gate has a small table of what goes in and comes out. No-Screen Music never shows any tips.

In Music, letters play notes and the number keys `1` to `0` play the drums. `F2` opens the instrument picker: arrows look around, `Enter` or a click chooses an instrument and plays a sample, and `Esc` closes it. The loop keeps playing meanwhile. The record button says whether you are recording and what a click will do, and the speed of the loop is the number beside "Speed". In the beat grid, orange bars play notes, teal bars play only drums, pale bars are empty, and the dot shows which beat is playing.

No-Screen Music turns the Music room dark, and the keys still play. A message says so for 4 seconds and then fades, which leaves a small, dim moon in the corner. Clicking, or pressing a key that plays nothing, shows the message again. Only the Parent Menu turns the setting on or off, and it is remembered.

## Install

QuietBook's primary target is an Intel MacBook Air (`x86_64`). It also runs from a USB stick on other 64-bit Intel or AMD PCs, or from an SD card on a Raspberry Pi. It never goes online.

### Try it on an Intel MacBook Air (or other x86_64 PC) from a USB stick

This needs an Intel MacBook Air (or another 64-bit Intel or AMD computer) and an empty USB stick of 8 GB or more.

1. Get the `.iso` file. Build it with `nix build .#macbook-air-iso` (alias for `nix build .#iso`; it appears in `result/iso/`), or open a run of the [Nix release workflow](https://github.com/exokomodo/quietbook/actions/workflows/nix-release.yml) for a version tag, download `quietbook-iso`, and unzip it.
2. Write it to the USB stick with [balenaEtcher](https://etcher.balena.io), or with [Raspberry Pi Imager](https://www.raspberrypi.com/software/) (choose *Use custom*). This erases the stick.
3. Plug the stick into the computer that will be the QuietBook. Turn it on while holding `Option` (`⌥`) on an Intel MacBook Air (or the boot menu key—often `F12`, `F9`, or `Esc`—on other PCs), and choose the stick.

The `x86_64` live USB and installed system include pure-FOSS Intel MacBook Air hardware support out of the box: `F2`/`F5`/`F10` work directly without holding `Fn` (`hid_apple.fnmode=2`), built-in keyboard/multitouch trackpad/SSD drivers are available in initrd, `mbpfan` and `thermald` handle fans and thermals, Intel VA-API drivers (`intel-media-driver`, `intel-vaapi-driver`) are enabled alongside Mesa/lavapipe, and Broadcom Wi-Fi drivers are blacklisted by the air gap.

If the stick is refused on a PC, turn off Secure Boot in the computer's firmware settings. On a Windows computer with BitLocker or device encryption, find your [recovery key](https://support.microsoft.com/windows/find-your-bitlocker-recovery-key-6b71ad27-0b89-ea08-f143-056f5ab347d6) first, because Windows may ask for it after this change.

macOS or Windows is left as it was: turn the computer off, remove the stick, and it starts as before. The stick forgets everything when the computer turns off, including drawings and stories. To keep them, install QuietBook on the internal disk or use a Raspberry Pi.

### Install it on an Intel MacBook Air (or other x86_64 PC, optional)

This **erases a whole disk**, so back up anything you want to keep, and make a recovery USB stick for macOS or Windows if you may want it back.

1. Start from the USB stick (hold `Option` on an Intel MacBook Air), and choose **Parent tools** in the startup menu.
2. Run `sudo quietbook-install`. It lists the disks, shows what is on the one you choose, and changes nothing until you type `ERASE`.

The disk needs at least 20 GiB, and the computer must start in UEFI mode. The kids' work is kept on a partition of its own. At the end, the helper explains how to go back to macOS or Windows.

### Raspberry Pi 4, 5, 400, or 500

1. Build the image on a 64-bit ARM Linux computer: `nix build .#rpi-sd`. It appears in `result/sd-image/`.
2. Write the `.img.zst` file to an SD card of 16 GB or more with Raspberry Pi Imager (*Use custom*). When asked about OS customization, choose no.
3. Put the card in the Pi, connect a screen by HDMI, and turn it on. Sound comes from the HDMI screen.

Everything is kept on the card.

### Test it in a virtual machine

On x86_64 Linux with Nix, `nix run .#vm` starts the whole appliance in a QEMU window. Its files are kept in `quietbook.qcow2` in the current folder; delete that file to start over. For a console, press `Ctrl+Alt+F2` in the VM and log in as `root`, with no password.

### Add your family's words with a USB stick

A USB pack adds words to the Play room, such as the names of family and pets.

1. Format a second USB stick as FAT32 (or exFAT), and name it `QUIETBOOK`.
2. On it, save a plain text file named `quietbook-pack.dron`:

   ```scheme
   ((words ("Grandma" "flower") ("Rex" "dog")))
   ```

   Each entry is a word and the name of a picture that Play can draw. Any word that Play has a picture for works, such as `grandma`, `baby`, `teddy bear`, `kitty`, or the color `blue`. They are all in [`play-words.sld`](quietbook/lib/quietbook/play-words.sld). Anything else gets a heart. Your words come before the ones Play already knows.
3. Plug it into the QuietBook, open the Parent Menu (`F10`), and choose *Reload USB Pack*.

QuietBook only reads the stick, and never writes to it.

### Check that it is offline

Everything that keeps QuietBook offline is in [`nixos/modules/airgap.nix`](nixos/modules/airgap.nix), which is short enough to read. It turns off Wi-Fi, Bluetooth, and wired networking, blocks the drivers for common network hardware, and has a firewall that drops everything, in and out. Every image includes it, and the [Nix release workflow](.github/workflows/nix-release.yml) checks that. To ask an image yourself:

```sh
nix eval .#nixosConfigurations.quietbook-iso.config.networking.wireless.enable   # false
```

## Architecture

- **Host & Build**: C23 host (`quietbook/`) compiled with Bazel 9 (`-std=c2x -Wall -Wextra -Wpedantic -Werror`), linking `third_party/summa` via `local_path_override`.
- **UI & Rooms**: R7RS Scheme cartridge and libraries (`quietbook/cartridges/quietbook/main.scm`, `quietbook/lib/quietbook/*.sld`) running on Komodo SDL3 GPU.
- **Sandboxed Kid Code**: Dedicated isolated `KmCartridge*` running kid Scheme programs between frames (zero VM re-entrancy) with bounded turtle, audio, and `simplogic` gate bridge primitives.
- **Air-Gapped Appliance OS**: NixOS flake (`flake.nix`, `nix/quietbook-pkg.nix`, `nixos/modules/airgap.nix`, `nixos/modules/hardware-macbook-intel.nix`, `nixos/modules/quietbook.nix`, `nixos/images/{iso,installer,rpi,vm}.nix`) launching `greetd` → `cage` → `quietbook --kiosk` with networking kernel modules blacklisted.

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
nix build .#macbook-air-iso    # the Intel MacBook Air live USB image (x86_64 Linux, alias of .#iso)
nix build .#iso                # the live USB image (x86_64 Linux)
nix build .#rpi-sd             # the Raspberry Pi SD card image (aarch64 Linux)
nix run .#vm                   # the appliance in QEMU (x86_64 Linux)
nix/update-bazel-vendor.sh     # after changing Bazel dependencies or flake.lock
```

To turn a NixOS computer into a QuietBook, import the modules. `nixosModules.default` is both the kiosk (`quietbook`) and the offline guarantee ([`airgap`](nixos/modules/airgap.nix), short enough to read through); add `nixosModules.macbook-intel` for pure-FOSS Intel MacBook Air hardware support:

```nix
{
  imports = [
    quietbook.nixosModules.default
    quietbook.nixosModules.macbook-intel # optional: Intel MacBook Air (x86_64)
  ];
  services.quietbook = {
    enable = true;
    profiles = [ "Ada" "Mary Ann" ]; # first start only; then use the Parent Menu
  };
}
```

The options are in [`nixos/modules/quietbook.nix`](nixos/modules/quietbook.nix), and `nix flake check` tests them. A FAT32 or exFAT USB stick named `QUIETBOOK` is mounted read-only for USB packs.

To package a tarball that Bazel already built, call `lib.mkQuietbookPackage { inherit pkgs; distTarball = ./quietbook-dist.tar.gz; }`. To build an image from it, call `lib.mkQuietbookSystem`, as the [Nix release workflow](.github/workflows/nix-release.yml) does.

## License

Code in this repository is licensed under [MIT No Attribution (MIT-0)](LICENSE) (`Copyright 2026 ExoKomodo`).
