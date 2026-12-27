# AGENTS.md — QuietBook

Engineering conventions and hard invariants for **QuietBook**, a free, open-source (MIT-0), strictly offline, keyboard-first kids' computer OS built with Bazel 9 on `exokomodo/summa` and packaged as an air-gapped NixOS kiosk.

---

## Hard Rules

### 1. Clean-Room FOSS
- All code and assets in this repository must be 100% original or open-licensed (MIT-0 / CC0 / compatible FOSS).
- Never copy code, artwork, text, or assets from proprietary or source-available projects.

### 2. Reuse `exokomodo/summa` Everywhere
- `exokomodo/summa` is vendored as a git submodule at `third_party/summa` and imported in `MODULE.bazel` via `local_path_override(module_name = "summa", path = "third_party/summa")`.
- Do **not** add extra third-party C/C++ dependencies beyond `@summa` (and `@sdl3`, already pulled in via `@summa`).
- Reuse `summa`'s existing libraries and applications directly:
  - Engine & rendering: `@summa//komodo:core`, `@summa//komodo:scheme`, `@summa//komodo:sdl3`
  - Logic simulator: `@summa//simplogic:kernel`, `@summa//simplogic:simplogic_canvas`, `@summa//simplogic:simplogic_waveform`, and R7RS libraries in `third_party/summa/simplogic/lib/simplogic/*.sld`
  - Audio synth: `@summa//sfx:kernel` / `<summa/sfx/sfx.h>`
  - Utilities & Scheme bindings: `summa/color`, `summa/fuzzy`, `summa/expr`, `summa/pdf`, `summa/path`, `summa/dron`, `summa/test`

### 3. Strict C23 & Formatting
- Compile all first-party C code with `QUIETBOOK_COPTS = ["-std=c2x", "-Wall", "-Wextra", "-Wpedantic", "-Werror"]`.
- Use `clang-format` matching `third_party/summa/.clang-format` (checked by `make check`).
- Use `summa/test/test.h` for C23 unit tests. Scope allocations in tests with `SUMMA_TEST_SCOPED_VALUE` where appropriate.

### 4. CRITICAL: STB Single-Header Deduplication
Never define an `*_IMPLEMENTATION` macro that `@summa` already compiles:
- `@summa//komodo:core` already instantiates: `SUMMA_WORKER_POOL_IMPLEMENTATION`, `SUMMA_ARENA_IMPLEMENTATION`, `SUMMA_JSON_IMPLEMENTATION`, `SUMMA_REGEX_IMPLEMENTATION`, `SUMMA_DEFLATE_IMPLEMENTATION`, `SUMMA_PNG_IMPLEMENTATION`, `SUMMA_ZIP_IMPLEMENTATION`, `SUMMA_TTF_IMPLEMENTATION`, `SUMMA_IMAGE_IMPLEMENTATION`, `SUMMA_DRON_IMPLEMENTATION`, `SUMMA_SPIRV_IMPLEMENTATION`.
- `@summa//komodo:scheme` already instantiates: `SUMMA_SCHEME_IMPLEMENTATION`, `SUMMA_HASH_MAP_IMPLEMENTATION` (compiled with `defines = ["SUMMA_SCHEME_THREADSAFE"]`).
- `@summa//sfx:kernel` already instantiates: `SUMMA_SFX_IMPLEMENTATION`.
- **`quietbook/src/qb_summa_impl.c`** is the **only** translation unit allowed to define:
  - `SUMMA_COLOR_IMPLEMENTATION` + `SUMMA_COLOR_SCHEME_IMPLEMENTATION`
  - `SUMMA_FUZZY_IMPLEMENTATION` + `SUMMA_FUZZY_SCHEME_IMPLEMENTATION`
  - `SUMMA_EXPR_IMPLEMENTATION` + `SUMMA_EXPR_SCHEME_IMPLEMENTATION`
  - `SUMMA_PDF_IMPLEMENTATION` + `SUMMA_PDF_SCHEME_IMPLEMENTATION`
  - `SUMMA_PATH_IMPLEMENTATION` + `SUMMA_PATH_SCHEME_IMPLEMENTATION`
- **Every** translation unit that `#include`s `<summa/scheme/scheme.h>` or any `*_scheme.h` MUST set `defines = ["SUMMA_SCHEME_THREADSAFE"]` in its `BUILD.bazel` rule so struct layouts match `@summa//komodo:scheme`.

### 5. CRITICAL: Zero Scheme VM Re-Entrancy
- The UI cartridge (`ui_cart`) must **never** synchronously call `summa_scheme_eval_cstr` or evaluate kid Scheme code during `km_cartridge_step`.
- Kid Scheme code (from Blocks or Scheme Studio) is queued by `(quietbook host)` and executed strictly between frames on the main loop via `qb_host_drain_sandbox(host)` against an isolated `KmCartridge*` inside `qb_sandbox`.
- The same holds for the calls to a kid's `draw` function: `qb_host_drain_sandbox` makes at most one per frame.

### 6. Security & Offline Invariants
- **Never** call `system()` or `popen()`. Use `fork()` + `execvp()` with sanitized arguments for offline TTS (`piper` / `espeak-ng` / `say`) and optional local-only CUPS `lp`.
- Enforce path containment for all profile reads/writes using `summa/path` inside `<data_dir>/<profile>/`. Reject `..`, path separators, hidden dotfiles, and control characters in filenames/profile names.
- Never add networking, HTTP clients, browsers, telemetry, cloud sync, or LLM/AI chatbots to QuietBook or its NixOS images.
- Keep headless runs (`--headless`) strictly deterministic and side-effect-free (no audio playback, no TTS spawning, no printing).

---

## Repository Layout & Parallel-Safe Conventions

```plaintext
MODULE.bazel                  # Bazel 9 module with local_path_override for third_party/summa
BUILD.bazel                   # Public root aliases
defs.bzl                      # QUIETBOOK_COPTS, quietbook_scheme_test, quietbook_smoke_test
Makefile                      # build, test, run, format, check, dist, nix-iso, nix-vm, clean
third_party/summa/            # git submodule (exokomodo/summa)
quietbook/
  BUILD.bazel                 # Globs lib/**/*.sld and cartridges/**/*.scm
  main.c                      # CLI host + path resolution + main loop + sandbox drain
  include/quietbook/          # Public C23 headers (qb_sfx, qb_tts, qb_storage, qb_sandbox, qb_host)
  src/                        # C23 implementations + qb_summa_impl.c
  cartridges/quietbook/
    main.scm                  # Cartridge entrypoint
  lib/quietbook/              # Modular R7RS .sld libraries (theme, input, history, profiles, code-reader, blocks-compiler, function-catalog, logic-programs, tooltip, guide, guide-pages, guide-gates, room-*, shell)
  tests/
    BUILD.bazel               # Auto-discovers test_*.scm via glob(["test_*.scm"])
    *.test.c                  # C23 unit tests
    test_*.scm                # R7RS headless tests
nix/quietbook-pkg.nix         # Nix package wrapping Bazel output
nixos/modules/                # airgap.nix, quietbook.nix
nixos/images/                 # iso.nix, rpi.nix, vm.nix
flake.nix                     # Nix flake exports
```

- `quietbook/BUILD.bazel` globs `lib/**/*.sld` and `cartridges/**/*.scm`.
- A library's file name must match its import name exactly: `(quietbook room-art)` loads only from `quietbook/room-art.sld`.
- `quietbook/tests/BUILD.bazel` auto-discovers `test_*.scm` via `glob(["test_*.scm"])` so independent room PRs do not conflict on `BUILD.bazel`.

- `function-catalog.sld` is the only list of the functions kids can use. A new sandbox native needs an entry there.
- `qb_sfx.c` holds the only list of instruments and drums. The sandbox reads it from `qb_sfx.h`, and libraries call `(qb/instruments)` and `(qb/drums)` from `(quietbook host)`. A new instrument needs a picture in `instrument-pictures.sld`.
- The guide's pages are data in `guide-pages.sld`, and `guide.sld` shows them. Its pictures and live examples are real rooms, drawn small in a view (`qb/view-begin!`), and its labels are the rooms' tips, by title. A new live example needs its steps in `complete_example` in `qb_shell.test.c`. When a room's controls change, check its pages.
- The guide's pages about functions come from `function-catalog.sld`. The pages that friendly errors open are in `error-pages` in `playback.sld`, and each must exist. Programs in the guide run in the views' own sandbox in `qb_host.c`, so they never replace the kid's.
- Play's pictures are in `play-pictures.sld` and its words in `play-words.sld`. A new picture needs at least three words, and must be clear at 420 and at 60 pixels.
- A `define-library` body sees only its imports. Libraries get the `km/*` natives from `(quietbook komodo)` and the `simplogic/*` canvas natives from `(simplogic canvas)`.

### Uniform Room Contract
Every room library (`quietbook/lib/quietbook/room-<name>.sld`) must export:
- `(room-<name>-init)` (or with explicit config/context args documented in the library) — returns initial room state.
- `(room-<name>-update! state dt)` — updates room state for one frame using Komodo input & `(quietbook input)`/`(quietbook host)`.
- `(room-<name>-draw state)` — draws the room via Komodo draw primitives (or `simplogic/draw-canvas!` for Logic).
- `(room-<name>-state-summary state)` — returns a deterministic summary string/alist suitable for `km/set-state!` DRON snapshots.
- `(room-<name>-tips state)` — returns the tips (`make-tip` in `(quietbook tooltip)`) for what is on screen now, from bottom to top, or an empty list if the room has none yet. The shell draws them. A new control in a room with tips needs a tip. The top right corner of a room belongs to the "?" for the guide (`qb-help-rect` in `(quietbook theme)`).

---

## Verification Gate

Before opening or merging any PR:
- `bazel build --config=asan //...` must pass with zero warnings (`-Werror`).
- `bazel test --config=asan //...` must pass.
- `bazel test --config=release //...` must pass.
- `make check` (`clang-format --dry-run --Werror`) must pass for all changed `.c`/`.h` files.
- Every PR must reference its issue (`Closes #N`). Do not force-push `main` or merge with failing checks.
