#ifdef __APPLE__
#define _DARWIN_C_SOURCE
#endif
#define _XOPEN_SOURCE 700

#include <SDL3/SDL.h>
#include <errno.h>
#include <komodo/km_cartridge.h>
#include <komodo/km_engine.h>
#include <komodo/km_sdl3.h>
#include <limits.h>
#include <math.h>
#include <quietbook/qb_host.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#if defined(__APPLE__)
#include <mach-o/dyld.h>
#endif

static constexpr int      EXIT_USAGE = 2;
static constexpr uint64_t MAX_SIDE   = 8192u; /* pixels */

typedef struct {
    QbHostConfig host;
    uint64_t     frames; /* 0 means the default: one headless, or the whole replay, or until quit */
    double       dt;
    bool         dump_dron;
    const char*  capture;
    const char*  replay;
    const char*  cartridge;
    const char** lib_paths; /* room for every argument */
    size_t       lib_path_count;
} Options;

static void print_usage(FILE* f) {
    fputs("Usage: quietbook [options]\n"
          "\n"
          "With no options, QuietBook opens in a window.\n"
          "\n"
          "  -h, --help          Show this help and exit\n"
          "  --room NAME         First room: art, music, play, blocks, code, logic, write (default: art)\n"
          "                      (scheme is another name for code)\n"
          "  --littles           Simpler mode for the youngest kids\n"
          "  --kiosk             Fullscreen, for a computer that runs only QuietBook\n"
          "  --data-dir DIR      Where work is saved (default: $QUIETBOOK_DATA_DIR_STATE,\n"
          "                      then ~/.local/share/quietbook)\n"
          "  --usb-pack-dir DIR  Where USB packs appear (default: $QUIETBOOK_USB_PACK_DIR,\n"
          "                      then /run/quietbook-usb)\n"
          "  --width W           Width in pixels (default: 1280)\n"
          "  --height H          Height in pixels (default: 800)\n"
          "\n"
          "For testing:\n"
          "  --headless          Run with no window, sound, speech, or printing\n"
          "  --frames N          Stop after N frames (headless default: 1, or the length of the replay)\n"
          "  --seed S            Random seed (default: 1)\n"
          "  --dt F              Seconds per frame (default: 1/60)\n"
          "  --replay FILE       Play back recorded input; its seed replaces --seed\n"
          "  --capture FILE      Write the last frame to a PNG\n"
          "  --dump-dron         Print the final state to stdout\n"
          "  --cartridge FILE    Run this cartridge instead of QuietBook\n"
          "  --lib-path DIR      Look for .sld libraries here first (repeatable)\n",
          f);
}

/* ── Options ─────────────────────────────────────────────────────────────── */

static bool parse_uint(const char* text, uint64_t min, uint64_t max, uint64_t* out) {
    if (*text < '0' || *text > '9') /* strtoull accepts "-1" and " 1" */
        return false;
    char* end                      = nullptr;
    errno                          = 0;
    const unsigned long long value = strtoull(text, &end, 10);
    if (errno != 0 || *end != '\0' || value < min || value > max)
        return false;
    *out = value;
    return true;
}

static bool parse_dt(const char* text, double* out) {
    char*        end   = nullptr;
    const double value = strtod(text, &end);
    if (end == text || *end != '\0' || !(value > 0.0 && value <= 1.0))
        return false;
    *out = value;
    return true;
}

/* Returns false after explaining the problem on stderr. */
static bool parse_options(int argc, char** argv, Options* o) {
    const struct {
        const char* name;
        bool*       flag;
    } flags[] = {
        {"--headless", &o->host.headless},
        {"--kiosk", &o->host.kiosk},
        {"--littles", &o->host.littles},
        {"--dump-dron", &o->dump_dron},
    };
    const struct {
        const char*  name;
        const char** text;
    } texts[] = {
        {"--capture", &o->capture},
        {"--replay", &o->replay},
        {"--cartridge", &o->cartridge},
        {"--room", &o->host.initial_room},
        {"--data-dir", &o->host.data_dir},
        {"--usb-pack-dir", &o->host.usb_pack_dir},
    };
    uint64_t width  = o->host.width;
    uint64_t height = o->host.height;
    const struct {
        const char* name;
        uint64_t    min, max;
        uint64_t*   number;
    } numbers[] = {
        {"--frames", 1u, UINT64_MAX, &o->frames},
        {"--seed", 0u, UINT64_MAX, &o->host.seed},
        {"--width", 1u, MAX_SIDE, &width},
        {"--height", 1u, MAX_SIDE, &height},
    };

    for (int i = 1; i < argc; ++i) {
        const char* const name  = argv[i];
        const char* const value = i + 1 < argc ? argv[i + 1] : nullptr;
        bool              found = false;
        for (size_t f = 0u; !found && f < sizeof(flags) / sizeof(flags[0]); ++f) {
            if (strcmp(name, flags[f].name) == 0)
                found = *flags[f].flag = true;
        }
        if (found)
            continue;

        bool valid = value != nullptr;
        for (size_t t = 0u; !found && t < sizeof(texts) / sizeof(texts[0]); ++t) {
            if (strcmp(name, texts[t].name) == 0) {
                found          = true;
                valid          = value && *value;
                *texts[t].text = value;
            }
        }
        for (size_t n = 0u; !found && n < sizeof(numbers) / sizeof(numbers[0]); ++n) {
            if (strcmp(name, numbers[n].name) == 0) {
                found = true;
                valid = value && parse_uint(value, numbers[n].min, numbers[n].max, numbers[n].number);
            }
        }
        if (!found && strcmp(name, "--dt") == 0) {
            found = true;
            valid = value && parse_dt(value, &o->dt);
        }
        if (!found && strcmp(name, "--lib-path") == 0) {
            found = true;
            valid = value && *value;
            if (valid)
                o->lib_paths[o->lib_path_count++] = value;
        }

        if (!found)
            fprintf(stderr, "quietbook: unknown option %s\n", name);
        else if (!value)
            fprintf(stderr, "quietbook: %s needs a value\n", name);
        else if (!valid)
            fprintf(stderr, "quietbook: \"%s\" is not a valid value for %s\n", value, name);
        if (!found || !valid) {
            fprintf(stderr, "Run quietbook --help to see the options.\n");
            return false;
        }
        ++i;
    }
    o->host.width  = (uint32_t)width;
    o->host.height = (uint32_t)height;
    return true;
}

/* ── Finding the cartridge and libraries ─────────────────────────────────── */

typedef struct {
    const char* libs[5]; /* unused entries are null */
    const char* cartridge;
} Layout;

static const Layout INSTALLED = {
    .libs      = {"lib", "simplogic/lib"},
    .cartridge = "cartridges/quietbook/main.scm",
};
static const Layout RUNFILES = {
    .libs      = {"_main/quietbook/lib",
                  "summa+/simplogic/lib",
                  "_main/third_party/summa/simplogic/lib",
                  "summa/simplogic/lib"},
    .cartridge = "_main/quietbook/cartridges/quietbook/main.scm",
};
static const Layout SOURCE_TREE = {
    .libs      = {"quietbook/lib", "third_party/summa/simplogic/lib"},
    .cartridge = "quietbook/cartridges/quietbook/main.scm",
};

typedef struct {
    KmCartridge* cart;
    char         cartridge[PATH_MAX]; /* empty until found */
} Search;

/* Adds what exists under <root><suffix>. Earlier calls win. */
static void search_root(Search* s, const char* root, const char* suffix, const Layout* layout) {
    if (!root || !*root)
        return;
    char path[PATH_MAX];
    for (size_t i = 0u; i < sizeof(layout->libs) / sizeof(layout->libs[0]) && layout->libs[i]; ++i) {
        const int n = snprintf(path, sizeof(path), "%s%s/%s", root, suffix, layout->libs[i]);
        if (n > 0 && (size_t)n < sizeof(path) && access(path, R_OK) == 0)
            (void)km_cartridge_add_library_path(s->cart, path);
    }
    const int n = snprintf(path, sizeof(path), "%s%s/%s", root, suffix, layout->cartridge);
    if (s->cartridge[0] == '\0' && n > 0 && (size_t)n < sizeof(path) && access(path, R_OK) == 0)
        memcpy(s->cartridge, path, (size_t)n + 1u);
}

/* The real path of this program, or an empty string. */
static void find_executable(char out[PATH_MAX]) {
    out[0] = '\0';
#if defined(__APPLE__)
    char     raw[PATH_MAX];
    uint32_t cap = sizeof(raw);
    if (_NSGetExecutablePath(raw, &cap) != 0 || !realpath(raw, out))
        out[0] = '\0';
#elif defined(__linux__)
    const ssize_t n    = readlink("/proc/self/exe", out, PATH_MAX - 1u);
    out[n > 0 ? n : 0] = '\0';
#endif
}

static bool load_cartridge(QbHost* host, const Options* o, const char* argv0) {
    Search s = {.cart = host->ui_cart};
    for (size_t i = 0u; i < o->lib_path_count; ++i)
        (void)km_cartridge_add_library_path(host->ui_cart, o->lib_paths[i]);

    char exe[PATH_MAX];
    find_executable(exe);
    search_root(&s, getenv("QUIETBOOK_DATA_DIR"), "", &INSTALLED);
    char* const slash = strrchr(exe, '/');
    if (slash) {
        *slash = '\0';
        search_root(&s, exe, "/../share/quietbook", &INSTALLED);
        *slash = '/';
    }
    search_root(&s, getenv("TEST_SRCDIR"), "", &RUNFILES);
    search_root(&s, getenv("RUNFILES_DIR"), "", &RUNFILES);
    search_root(&s, exe, ".runfiles", &RUNFILES);
    search_root(&s, argv0, ".runfiles", &RUNFILES);
    search_root(&s, ".", "", &SOURCE_TREE);

    const char* const path = o->cartridge ? o->cartridge : s.cartridge;
    if (!*path) {
        fprintf(stderr,
                "quietbook: cannot find cartridges/quietbook/main.scm\n"
                "Set QUIETBOOK_DATA_DIR to the installed share/quietbook folder, or pass --cartridge FILE.\n");
        return false;
    }
    char err[256] = {};
    if (!km_cartridge_load_file(host->ui_cart, path, err, sizeof(err))) {
        fprintf(stderr, "quietbook: cannot load %s: %s\n", path, err);
        return false;
    }
    return true;
}

/* ── Running ─────────────────────────────────────────────────────────────── */

static KmWindow* open_window(const Options* o) {
    char            err[256] = {};
    KmWindow* const win      = km_window_open("QuietBook", o->host.width, o->host.height, err, sizeof(err));
    if (!win) {
        fprintf(stderr, "quietbook: cannot open a window: %s\nUse --headless to run without one.\n", err);
        return nullptr;
    }
    if (o->host.kiosk) {
        km_window_unbind_cmd_w(win);
        int                count   = 0;
        SDL_Window** const windows = SDL_GetWindows(&count);
        if (!windows || count < 1 || !SDL_SetWindowFullscreen(windows[0], true))
            fprintf(stderr, "quietbook: cannot go fullscreen: %s\n", SDL_GetError());
        SDL_free(windows);
    }
    return win;
}

/* Runs until quit, the cartridge exits, or `frames` have passed (0 means no limit). `win` is null when headless. */
static bool run_frames(QbHost* host, KmWindow* win, const KmReplayLog* replay, uint64_t frames, double dt) {
    KmEngine* const engine   = &host->engine;
    char            err[256] = {};
    for (uint64_t f = 0u; frames == 0u || f < frames; ++f) {
        const uint64_t start = win ? SDL_GetTicksNS() : 0u;
        if (win)
            km_window_poll(win, engine);
        if (engine->quit_requested || km_cartridge_exit_requested(host->ui_cart, nullptr))
            break;
        km_replay_apply_frame(replay, (size_t)f, engine); /* does nothing past the end */
        if (!km_cartridge_step(host->ui_cart, (float)dt, false, err, sizeof(err))) {
            fprintf(stderr, "quietbook: cartridge error on frame %llu: %s\n", (unsigned long long)f, err);
            return false;
        }
        qb_host_drain_sandbox(host, dt);
        if (!win)
            continue;
        if (!km_window_present(win, engine, err, sizeof(err))) {
            fprintf(stderr, "quietbook: cannot draw: %s\n", err);
            return false;
        }
        const uint64_t frame_ns = (uint64_t)(dt * 1e9);
        const uint64_t spent    = SDL_GetTicksNS() - start;
        if (spent < frame_ns)
            SDL_DelayNS(frame_ns - spent);
    }
    return true;
}

static bool write_outputs(QbHost* host, const Options* o) {
    if (o->capture && !km_engine_snapshot_png(&host->engine, o->capture)) {
        fprintf(stderr, "quietbook: cannot write %s\n", o->capture);
        return false;
    }
    if (o->dump_dron) {
        char* const text = km_engine_snapshot_dron(&host->engine, true, nullptr);
        const bool  ok   = text && puts(text) >= 0 && fflush(stdout) == 0;
        free(text);
        if (!ok) {
            fprintf(stderr, "quietbook: cannot print the state\n");
            return false;
        }
    }
    return true;
}

static int run(Options* o, const char* argv0) {
    KmReplayLog replay = {};
    if (o->replay) {
        if (!km_replay_load_dron(&replay, o->replay)) {
            fprintf(stderr, "quietbook: cannot read the replay %s\n", o->replay);
            return EXIT_FAILURE;
        }
        o->host.seed = replay.seed;
        if (o->frames == 0u)
            o->frames = replay.count;
    }
    if (o->host.headless && o->frames == 0u)
        o->frames = 1u;

    int       code     = EXIT_FAILURE;
    char      err[256] = {};
    QbHost*   host     = nullptr;
    KmWindow* win      = nullptr;
    if (!qb_host_create(&host, &o->host, err, sizeof(err)))
        fprintf(stderr, "quietbook: %s\n", err);
    else if (load_cartridge(host, o, argv0) && (o->host.headless || (win = open_window(o))) &&
             run_frames(host, win, &replay, o->frames, o->dt) && write_outputs(host, o)) {
        code = EXIT_SUCCESS;
        (void)km_cartridge_exit_requested(host->ui_cart, &code); /* (exit n) sets it to n */
    }
    if (win)
        km_window_close(win);
    qb_host_destroy(host);
    km_replay_free(&replay);
    return code;
}

int main(int argc, char** argv) {
    for (int i = 1; i < argc; ++i) {
        if (strcmp(argv[i], "-h") == 0 || strcmp(argv[i], "--help") == 0) {
            print_usage(stdout);
            return EXIT_SUCCESS;
        }
    }
    Options o   = {.host = qb_host_config_default(), .dt = 1.0 / 60.0};
    o.lib_paths = calloc((size_t)argc + 1u, sizeof(*o.lib_paths));
    if (!o.lib_paths) {
        fprintf(stderr, "quietbook: out of memory\n");
        return EXIT_FAILURE;
    }
    const int code = parse_options(argc, argv, &o) ? run(&o, argc > 0 ? argv[0] : nullptr) : EXIT_USAGE;
    free(o.lib_paths);
    return code;
}
