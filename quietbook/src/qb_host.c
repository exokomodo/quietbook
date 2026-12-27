#define _POSIX_C_SOURCE 200809L
#include <math.h>
#include <quietbook/qb_host.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <summa/color/color_scheme.h>
#include <summa/expr/expr_scheme.h>
#include <summa/fuzzy/fuzzy_scheme.h>
#include <summa/path/path_scheme.h>
#include <summa/pdf/pdf_scheme.h>

static const char* const ROOMS[] = {"art", "music", "play", "blocks", "scheme", "logic", "write"};

[[gnu::format(printf, 3, 4)]] static bool fail(char* err, size_t err_cap, const char* fmt, ...) {
    if (err && err_cap > 0u) {
        va_list args;
        va_start(args, fmt);
        vsnprintf(err, err_cap, fmt, args);
        va_end(args);
    }
    return false;
}

/* ── Natives of (quietbook host) ─────────────────────────────────────────── */

#define NATIVE(name)                                              \
    static bool name([[maybe_unused]] size_t             argc,    \
                     [[maybe_unused]] const KmHostValue* argv,    \
                     KmHostValue*                        out,     \
                     [[maybe_unused]] char*              err,     \
                     [[maybe_unused]] size_t             err_cap, \
                     void*                               userdata)

/* Strings and symbols both arrive as KM_HOST_STRING. True when there are at least `count` of them. */
static bool strings(size_t argc, const KmHostValue* argv, size_t count) {
    for (size_t i = 0u; i < count; ++i) {
        if (i >= argc || argv[i].kind != KM_HOST_STRING || !argv[i].as.string)
            return false;
    }
    return true;
}

static bool number(const KmHostValue* v, double* out) {
    if (v->kind == KM_HOST_INT)
        *out = (double)v->as.integer;
    else if (v->kind == KM_HOST_FLOAT && isfinite(v->as.floating))
        *out = v->as.floating;
    else
        return false;
    return true;
}

/* As in Scheme, everything but #f is true. */
static bool truthy(const KmHostValue* v) {
    return v->kind != KM_HOST_BOOL || v->as.boolean;
}

static void put(KmHostValue* alist, const char* key, KmHostValue value) {
    (void)km_host_list_push(alist, km_host_pair_new(km_host_symbol_dup(key), value));
}

NATIVE(host_text_input) {
    const QbHost* const host = userdata;
    *out                     = km_host_string_dup(host->engine.input.text_input);
    return true;
}

NATIVE(host_config) {
    const QbHostConfig* const cfg = &((const QbHost*)userdata)->cfg;
    *out                          = km_host_list_new(6u);
    put(out, "headless?", km_host_bool(cfg->headless));
    put(out, "kiosk?", km_host_bool(cfg->kiosk));
    put(out, "littles?", km_host_bool(cfg->littles));
    put(out, "initial-room", km_host_string_dup(cfg->initial_room));
    put(out, "data-dir", km_host_string_dup(cfg->data_dir));
    put(out, "usb-pack-dir", km_host_string_dup(cfg->usb_pack_dir));
    return true;
}

NATIVE(host_speak) {
    QbHost* const host = userdata;
    if (argc != 1u || !strings(argc, argv, 1u))
        return fail(err, err_cap, "qb/speak! expects (text)");
    *out = km_host_bool(qb_tts_speak(host->tts, argv[0].as.string));
    return true;
}

NATIVE(host_sfx_note) {
    QbHost* const host = userdata;
    double        midi = 0.0, seconds = 0.0, volume = 0.0;
    if (argc != 4u || !strings(argc, argv, 1u) || !number(&argv[1], &midi) || !number(&argv[2], &seconds) ||
        !number(&argv[3], &volume))
        return fail(err, err_cap, "qb/sfx-note! expects (instrument midi-note seconds volume)");
    if (!host->cfg.headless) {
        const int note = (int)fmin(fmax(midi, 0.0), 127.0);
        (void)qb_sfx_play_note(host->sfx, &host->engine.audio, argv[0].as.string, note, seconds, (float)volume);
    }
    *out = km_host_bool(true);
    return true;
}

NATIVE(host_sfx_drum) {
    QbHost* const host   = userdata;
    double        volume = 0.0;
    if (argc != 2u || !strings(argc, argv, 1u) || !number(&argv[1], &volume))
        return fail(err, err_cap, "qb/sfx-drum! expects (drum volume)");
    if (!host->cfg.headless)
        (void)qb_sfx_play_drum(host->sfx, &host->engine.audio, argv[0].as.string, (float)volume);
    *out = km_host_bool(true);
    return true;
}

static void drop_programs(QbHost* host) {
    for (size_t i = 0u; i < host->program_count; ++i)
        free(host->programs[i]);
    host->program_count = 0u;
}

/* Only queues. Running the program here would re-enter the interpreter that is calling. */
NATIVE(host_sandbox_run) {
    QbHost* const host = userdata;
    if (argc < 1u || argc > 2u || !strings(argc, argv, 1u))
        return fail(err, err_cap, "qb/sandbox-run! expects (source [reset-first?])");
    char* const source = strdup(argv[0].as.string);
    if (!source)
        return fail(err, err_cap, "qb/sandbox-run!: out of memory");
    if (argc == 2u && truthy(&argv[1])) {
        drop_programs(host);
        host->reset_pending = true;
    }
    const bool room = host->program_count < QB_HOST_MAX_PROGRAMS;
    if (room)
        host->programs[host->program_count++] = source;
    else
        free(source);
    *out = km_host_bool(room);
    return true;
}

NATIVE(host_sandbox_reset) {
    QbHost* const host = userdata;
    drop_programs(host);
    host->reset_pending = true;
    *out                = km_host_bool(true);
    return true;
}

NATIVE(host_sandbox_result) {
    const QbHost* const          host = userdata;
    const QbSandboxStatus* const st   = qb_sandbox_status(host->sandbox);
    *out                              = km_host_list_new(13u);
    put(out, "seq", km_host_uint64(host->eval_seq));
    put(out, "ok?", km_host_bool(st->ok));
    put(out, "pending?", km_host_bool(host->reset_pending || host->program_count > 0u));
    put(out, "result", km_host_string_dup(st->result));
    put(out, "stdout", km_host_string_dup(st->stdout_text));
    put(out, "stderr", km_host_string_dup(st->stderr_text));
    put(out, "error", km_host_string_dup(st->error_text));
    put(out, "truncated-draw?", km_host_bool(st->truncated_draw));
    put(out, "truncated-audio?", km_host_bool(host->truncated_audio));
    put(out, "turtle-x", km_host_float(st->turtle_x));
    put(out, "turtle-y", km_host_float(st->turtle_y));
    put(out, "turtle-heading", km_host_float(st->turtle_heading_deg));
    put(out, "pen-down?", km_host_bool(st->pen_down));
    return true;
}

NATIVE(host_sandbox_turtle_ops) {
    static const char* const kinds[] = {
        [QB_TURTLE_LINE] = "line", [QB_TURTLE_DOT] = "dot", [QB_TURTLE_CIRCLE] = "circle"};
    const QbHost* const     host  = userdata;
    size_t                  count = 0u;
    const QbTurtleOp* const ops   = qb_sandbox_turtle_ops(host->sandbox, &count);
    *out                          = km_host_list_new(count);
    for (size_t i = 0u; i < count; ++i) {
        const QbTurtleOp* const op        = &ops[i];
        const float             numbers[] = {op->x0, op->y0, op->x1, op->y1, op->radius, op->thickness};
        const uint8_t           color[]   = {op->r, op->g, op->b, op->a};
        KmHostValue             item      = km_host_list_new(11u);
        (void)km_host_list_push(&item, km_host_symbol_dup(kinds[op->kind]));
        for (size_t n = 0u; n < sizeof(numbers) / sizeof(numbers[0]); ++n)
            (void)km_host_list_push(&item, km_host_float((double)numbers[n]));
        for (size_t n = 0u; n < sizeof(color); ++n)
            (void)km_host_list_push(&item, km_host_int(color[n]));
        (void)km_host_list_push(out, item);
    }
    return true;
}

NATIVE(host_sandbox_logic_state) {
    const QbHost* const                host  = userdata;
    size_t                             count = 0u;
    const QbSandboxGateSnapshot* const gates = qb_sandbox_logic_gates(host->sandbox, &count);
    *out                                     = km_host_list_new(count);
    for (size_t i = 0u; i < count; ++i) {
        KmHostValue item = km_host_list_new(5u);
        (void)km_host_list_push(&item, km_host_int(gates[i].id));
        (void)km_host_list_push(&item, km_host_string_dup(gates[i].kind));
        (void)km_host_list_push(&item, km_host_float((double)gates[i].x));
        (void)km_host_list_push(&item, km_host_float((double)gates[i].y));
        (void)km_host_list_push(&item, km_host_bool(gates[i].value));
        (void)km_host_list_push(out, item);
    }
    return true;
}

NATIVE(host_storage_save) {
    QbHost* const host = userdata;
    if (argc != 3u || !strings(argc, argv, 3u))
        return fail(err, err_cap, "qb/storage-save! expects (profile filename content)");
    const char* const content    = argv[2].as.string;
    char              cause[512] = {};
    const bool        ok         = qb_storage_save(
        host->storage, argv[0].as.string, argv[1].as.string, content, strlen(content), cause, sizeof(cause));
    if (!ok)
        fprintf(stderr, "quietbook: %s\n", cause);
    *out = km_host_bool(ok);
    return true;
}

NATIVE(host_storage_load) {
    QbHost* const host = userdata;
    if (argc != 2u || !strings(argc, argv, 2u))
        return fail(err, err_cap, "qb/storage-load expects (profile filename)");
    char*      data = nullptr;
    size_t     len  = 0u;
    const bool ok   = qb_storage_load(host->storage, argv[0].as.string, argv[1].as.string, &data, &len, nullptr, 0u);
    *out            = ok ? km_host_string_take(data) : km_host_bool(false);
    return true;
}

NATIVE(host_storage_list) {
    QbHost* const host = userdata;
    if (argc != 1u || !strings(argc, argv, 1u))
        return fail(err, err_cap, "qb/storage-list expects (profile)");
    char** names = nullptr;
    size_t count = 0u;
    (void)qb_storage_list(host->storage, argv[0].as.string, &names, &count, nullptr, 0u);
    *out = km_host_list_new(count);
    for (size_t i = 0u; i < count; ++i)
        (void)km_host_list_push(out, km_host_string_dup(names[i]));
    qb_storage_free_list(names, count);
    return true;
}

NATIVE(host_print_pdf) {
    QbHost* const host = userdata;
    if (argc != 5u || !strings(argc, argv, 4u))
        return fail(err, err_cap, "qb/print-pdf! expects (profile filename title text print-after?)");
    char cause[512] = {};

    const bool ok = qb_storage_export_pdf_text(host->storage,
                                               argv[0].as.string,
                                               argv[1].as.string,
                                               argv[2].as.string,
                                               argv[3].as.string,
                                               nullptr,
                                               0u,
                                               truthy(&argv[4]),
                                               cause,
                                               sizeof(cause));
    if (!ok)
        fprintf(stderr, "quietbook: %s\n", cause);
    *out = km_host_bool(ok);
    return true;
}

NATIVE(host_load_usb_pack) {
    QbHost* const host       = userdata;
    char*         text       = nullptr;
    size_t        len        = 0u;
    char          cause[512] = {};
    if (!qb_storage_load_usb_pack(host->storage, &text, &len, cause, sizeof(cause)))
        fprintf(stderr, "quietbook: %s\n", cause);
    *out = text ? km_host_string_take(text) : km_host_bool(false);
    return true;
}

NATIVE(host_request_quit) {
    QbHost* const host    = userdata;
    const bool    allowed = !host->cfg.kiosk || (argc > 0u && truthy(&argv[0]));
    if (allowed)
        host->engine.quit_requested = true;
    *out = km_host_bool(allowed);
    return true;
}

/* A library body cannot see the cartridge's global natives, so the ones named with a prefix are copied into a library.
 * KmSchemeRegisterFn has no userdata, so the source environment is passed through here while registering. */
static thread_local SummaSchemeEnvironment g_natives_source;

static bool copy_natives(SummaSchemeEnvironment to, const char* prefix) {
    for (size_t i = 0u; i < g_natives_source->bindings.length; ++i) {
        const SummaSchemeBinding* const b = &g_natives_source->bindings.value[i];
        if (strncmp(b->name->value, prefix, strlen(prefix)) != 0 || b->value.type != SummaSchemeProcedureType)
            continue;
        const SummaSchemeProcedure proc = b->value.value.procedure;
        if (summa_scheme_environment_define_native(to, b->name->value, proc->native, proc->native_userdata).had)
            return false;
    }
    return true;
}

static bool copy_komodo_natives(SummaSchemeEnvironment to) {
    return copy_natives(to, "km/");
}

static bool copy_canvas_natives(SummaSchemeEnvironment to) {
    return copy_natives(to, "simplogic/");
}

static SummaSchemeError capture_globals(const SummaSchemeEnvironment     env,
                                        [[maybe_unused]] const SummaList args,
                                        void*                            userdata,
                                        SummaSchemeValue*                out) {
    SummaSchemeEnvironment globals = env;
    while (globals->parent)
        globals = globals->parent;
    *(SummaSchemeEnvironment*)userdata = globals;
    *out                               = summa_make_scheme_boolean(true);
    return summa_success();
}

static bool register_native_libraries(QbHost* host) {
    static const char* const komodo[] = {"quietbook", "komodo"};
    static const char* const canvas[] = {"simplogic", "canvas"};

    /* Komodo keeps the cartridge's environment private, but hands it to any native it calls. */
    SummaSchemeValue capture =
        summa_make_scheme_native(summa_scheme_symbol_intern("capture"), capture_globals, &g_natives_source);
    const KmHostBinding binding = {.name = "capture", .value = {.kind = KM_HOST_PROC, .as.proc = &capture}};
    char                out[8]  = {};
    const bool          ok =
        km_cartridge_eval_with_bindings(host->ui_cart, &binding, 1u, "(capture)", out, sizeof(out), nullptr, 0u) &&
        g_natives_source && km_cartridge_register_binding(host->ui_cart, komodo, 2u, copy_komodo_natives, false) &&
        km_cartridge_register_binding(host->ui_cart, canvas, 2u, copy_canvas_natives, false);
    g_natives_source = nullptr;
    summa_scheme_value_free(&capture);
    return ok;
}

static bool register_libraries(QbHost* host) {
    static const struct {
        const char*        name[2];
        KmSchemeRegisterFn fn;
    } bindings[] = {
        {{"summa", "color"}, summa_color_scheme_register},
        {{"summa", "fuzzy"}, summa_fuzzy_scheme_register},
        {{"summa", "expr"}, summa_expr_scheme_register},
        {{"summa", "pdf"}, summa_pdf_scheme_register},
        {{"summa", "path"}, summa_path_scheme_register},
    };
    for (size_t i = 0u; i < sizeof(bindings) / sizeof(bindings[0]); ++i) {
        if (!km_cartridge_register_binding(host->ui_cart, bindings[i].name, 2u, bindings[i].fn, false))
            return false;
    }

    static const char* const name[]    = {"quietbook", "host"};
    const KmHostNativeEntry  entries[] = {
        {"qb/text-input", host_text_input, host},
        {"qb/config", host_config, host},
        {"qb/speak!", host_speak, host},
        {"qb/sfx-note!", host_sfx_note, host},
        {"qb/sfx-drum!", host_sfx_drum, host},
        {"qb/sandbox-run!", host_sandbox_run, host},
        {"qb/sandbox-reset!", host_sandbox_reset, host},
        {"qb/sandbox-result", host_sandbox_result, host},
        {"qb/sandbox-turtle-ops", host_sandbox_turtle_ops, host},
        {"qb/sandbox-logic-state", host_sandbox_logic_state, host},
        {"qb/storage-save!", host_storage_save, host},
        {"qb/storage-load", host_storage_load, host},
        {"qb/storage-list", host_storage_list, host},
        {"qb/print-pdf!", host_print_pdf, host},
        {"qb/load-usb-pack", host_load_usb_pack, host},
        {"qb/request-quit!", host_request_quit, host},
    };
    return simplogic_canvas_register(host->ui_cart, host->logic_canvas) && register_native_libraries(host) &&
           km_cartridge_register_library(host->ui_cart, name, 2u, entries, sizeof(entries) / sizeof(entries[0]));
}

/* ── Lifecycle ───────────────────────────────────────────────────────────── */

QbHostConfig qb_host_config_default(void) {
    return (QbHostConfig){.width = 1280u, .height = 800u, .seed = 1u};
}

static const char* env_or(const char* value, const char* env_name, const char* fallback) {
    if (value && *value)
        return value;
    const char* const env = getenv(env_name);
    return env && *env ? env : fallback;
}

static char* default_data_dir(void) {
    const char* const home = getenv("HOME");
    if (!home || !*home)
        return nullptr;
    static const char suffix[] = "/.local/share/quietbook";
    const size_t      cap      = strlen(home) + sizeof(suffix);
    char* const       dir      = malloc(cap);
    if (dir)
        snprintf(dir, cap, "%s%s", home, suffix);
    return dir;
}

static bool fill_config(QbHostConfig* cfg, char* err, size_t err_cap) {
    const char* const asked  = cfg->initial_room && *cfg->initial_room ? cfg->initial_room : ROOMS[0];
    const char* const wanted = strcmp(asked, "code") == 0 ? "scheme" : asked; /* kids see "Code" */
    const char* const data   = env_or(cfg->data_dir, "QUIETBOOK_DATA_DIR_STATE", nullptr);
    const char* const usb    = env_or(cfg->usb_pack_dir, "QUIETBOOK_USB_PACK_DIR", "/run/quietbook-usb");
    cfg->initial_room        = nullptr;
    cfg->data_dir            = data ? strdup(data) : default_data_dir();
    cfg->usb_pack_dir        = strdup(usb);
    for (size_t i = 0u; i < sizeof(ROOMS) / sizeof(ROOMS[0]); ++i) {
        if (strcmp(wanted, ROOMS[i]) == 0)
            cfg->initial_room = ROOMS[i];
    }
    if (!cfg->initial_room)
        return fail(err,
                    err_cap,
                    "There is no room called \"%.40s\"; choose art, music, play, blocks, code, logic, or write",
                    wanted);
    if (!cfg->data_dir)
        return fail(err, err_cap, "There is nowhere to save work; pass --data-dir DIR or set HOME");
    return cfg->usb_pack_dir || fail(err, err_cap, "Out of memory");
}

bool qb_host_create(QbHost** out, const QbHostConfig* cfg, char* err, size_t err_cap) {
    if (!out || !cfg)
        return fail(err, err_cap, "No configuration");
    *out               = nullptr;
    QbHost* const host = calloc(1u, sizeof(*host));
    if (!host)
        return fail(err, err_cap, "Out of memory");
    host->cfg          = *cfg;
    const char* broken = nullptr;
    if (!fill_config(&host->cfg, err, err_cap)) {
        qb_host_destroy(host);
        return false;
    }
    if (!km_engine_init(&host->engine, cfg->width, cfg->height, cfg->seed))
        broken = "the Komodo engine";
    else if (!(host->ui_cart = km_cartridge_create(&host->engine)))
        broken = "the cartridge";
    else if (!(host->logic_canvas = simplogic_canvas_create(&host->engine)))
        broken = "the logic canvas";
    else if (!qb_sandbox_create(&host->sandbox))
        broken = "the sandbox";
    else if (!qb_sfx_init(&host->sfx, &host->engine.audio))
        broken = "sound";
    else if (!qb_tts_init(&host->tts, cfg->headless))
        broken = "speech";
    else if (!qb_storage_init(&host->storage, host->cfg.data_dir, host->cfg.usb_pack_dir, cfg->headless))
        broken = "storage";
    else if (!register_libraries(host))
        broken = "the room libraries";
    if (broken) {
        qb_host_destroy(host);
        return fail(err, err_cap, "Cannot start %s", broken);
    }
    *out = host;
    return true;
}

void qb_host_destroy(QbHost* host) {
    if (!host)
        return;
    drop_programs(host);
    km_cartridge_destroy(host->ui_cart);
    simplogic_canvas_destroy(host->logic_canvas);
    qb_sandbox_destroy(host->sandbox);
    qb_sfx_free(host->sfx, &host->engine.audio);
    qb_tts_free(host->tts);
    qb_storage_free(host->storage);
    km_engine_free(&host->engine);
    free((char*)host->cfg.data_dir);
    free((char*)host->cfg.usb_pack_dir);
    free(host);
}

/* ── Between frames ──────────────────────────────────────────────────────── */

static void play_program_sounds(QbHost* host) {
    size_t                        count = 0u;
    const QbSandboxAudioOp* const ops   = qb_sandbox_audio_ops(host->sandbox, &count);
    for (size_t i = 0u; i < count; ++i) {
        const QbSandboxAudioOp* const op = &ops[i];
        switch (op->kind) {
        case QB_SANDBOX_AUDIO_NOTE:
            (void)qb_sfx_play_note(
                host->sfx, &host->engine.audio, op->name, op->midi_note, op->duration_sec, op->volume);
            break;
        case QB_SANDBOX_AUDIO_DRUM:
            (void)qb_sfx_play_drum(host->sfx, &host->engine.audio, op->name, op->volume);
            break;
        case QB_SANDBOX_AUDIO_SAY:
            (void)qb_tts_speak(host->tts, op->text);
            break;
        }
    }
}

void qb_host_drain_sandbox(QbHost* host) {
    if (!host)
        return;
    if (host->reset_pending) {
        host->reset_pending   = false;
        host->truncated_audio = false;
        if (!qb_sandbox_reset(host->sandbox))
            fprintf(stderr, "quietbook: cannot reset the sandbox\n");
    }
    if (host->program_count > 0u) {
        char* const source = host->programs[0];
        host->program_count -= 1u;
        memmove(host->programs, host->programs + 1, host->program_count * sizeof(host->programs[0]));
        (void)qb_sandbox_eval(host->sandbox, source, true); /* the status holds the outcome */
        free(source);
        host->eval_seq += 1u;
        host->truncated_audio = qb_sandbox_status(host->sandbox)->truncated_audio;
        if (!host->cfg.headless)
            play_program_sounds(host);
        qb_sandbox_clear_audio_ops(host->sandbox);
    }
    qb_tts_poll(host->tts);
}

void qb_host_drain_now_for_test(QbHost* host) {
    qb_host_drain_sandbox(host);
}
