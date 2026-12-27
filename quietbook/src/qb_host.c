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

static constexpr double DRUM_SECONDS       = 0.25;
static constexpr double MAX_SPEECH_SECONDS = 15.0;
static constexpr double DRAW_SECONDS       = 1.0 / 30.0;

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

/* A view that takes no input is a picture, which makes no sound either. */
static bool in_picture(const QbHost* host) {
    return host->view.open && !host->view.live;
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
    *out = km_host_bool(in_picture(host) || qb_tts_speak(host->tts, argv[0].as.string));
    return true;
}

NATIVE(host_sfx_note) {
    QbHost* const host = userdata;
    double        midi = 0.0, seconds = 0.0, volume = 0.0;
    if (argc != 4u || !strings(argc, argv, 1u) || !number(&argv[1], &midi) || !number(&argv[2], &seconds) ||
        !number(&argv[3], &volume))
        return fail(err, err_cap, "qb/sfx-note! expects (instrument midi-note seconds volume)");
    if (!host->cfg.headless && !in_picture(host)) {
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
    if (!host->cfg.headless && !in_picture(host))
        (void)qb_sfx_play_drum(host->sfx, &host->engine.audio, argv[0].as.string, (float)volume);
    *out = km_host_bool(true);
    return true;
}

NATIVE(host_sfx_prepare) {
    QbHost* const host = userdata;
    double        midi = 0.0, seconds = 0.0;
    if (argc != 3u || !strings(argc, argv, 1u) || !number(&argv[1], &midi) || !number(&argv[2], &seconds))
        return fail(err, err_cap, "qb/sfx-prepare! expects (instrument midi-note seconds)");
    if (!host->cfg.headless && !in_picture(host)) {
        const int note = (int)fmin(fmax(midi, 0.0), 127.0);
        qb_sfx_prepare_note(host->sfx, &host->engine.audio, argv[0].as.string, note, seconds);
    }
    *out = km_host_bool(true);
    return true;
}

NATIVE(host_instruments) {
    (void)userdata;
    *out = km_host_list_new(8u);
    for (size_t i = 0u; qb_sfx_instrument_name(i);) {
        const char* const group = qb_sfx_instrument_group(i);
        KmHostValue       row   = km_host_list_new(8u);
        (void)km_host_list_push(&row, km_host_string_dup(group));
        for (; qb_sfx_instrument_name(i) && strcmp(qb_sfx_instrument_group(i), group) == 0; ++i)
            (void)km_host_list_push(&row, km_host_string_dup(qb_sfx_instrument_name(i)));
        (void)km_host_list_push(out, row);
    }
    return true;
}

NATIVE(host_drums) {
    (void)userdata;
    *out = km_host_list_new(qb_sfx_drum_count());
    for (size_t i = 0u; i < qb_sfx_drum_count(); ++i)
        (void)km_host_list_push(out, km_host_string_dup(qb_sfx_drum_name(i)));
    return true;
}

/* ── Playback ────────────────────────────────────────────────────────────── */

/* Starts one sound and returns how long the next step waits for it. */
static double play_sound(QbHost* host, const QbSandboxAudioOp* op) {
    QbPlayback* const   p     = &host->playback;
    KmAudioMixer* const mixer = &host->engine.audio;
    const bool          quiet = host->cfg.headless;
    switch (op->kind) {
    case QB_SANDBOX_AUDIO_NOTE:
        if (!quiet)
            p->voice = qb_sfx_play_note(host->sfx, mixer, op->name, op->midi_note, op->duration_sec, op->volume);
        return op->duration_sec;
    case QB_SANDBOX_AUDIO_DRUM:
        if (!quiet)
            p->voice = qb_sfx_play_drum(host->sfx, mixer, op->name, op->volume);
        return DRUM_SECONDS;
    case QB_SANDBOX_AUDIO_SAY:
        if (!qb_tts_speak(host->tts, op->text))
            return 0.0;
        p->speaking = !quiet;
        /* Headless there is no voice to wait for, so guess how long one would take. */
        return quiet ? fmin(0.3 + 0.06 * (double)strlen(op->text), MAX_SPEECH_SECONDS) : MAX_SPEECH_SECONDS;
    }
    return 0.0;
}

static bool has_more(const QbHost* host) {
    size_t steps  = 0u;
    size_t sounds = 0u;
    (void)qb_sandbox_steps(host->sandbox, &steps);
    (void)qb_sandbox_audio_ops(host->sandbox, &sounds);
    return host->playback.step < steps || host->playback.next_sound < sounds;
}

/* Releases one step or, after the last step of a truncated trace, one of the sounds it left out.
 * Returns true if there was a sound to play. */
static bool release_step(QbHost* host) {
    QbPlayback* const             p      = &host->playback;
    size_t                        count  = 0u;
    size_t                        total  = 0u;
    const QbSandboxStep* const    steps  = qb_sandbox_steps(host->sandbox, &count);
    const QbSandboxAudioOp* const sounds = qb_sandbox_audio_ops(host->sandbox, &total);
    const size_t                  end    = p->step < count ? steps[p->step++].audio_end : total;
    p->all_shown                         = p->all_shown || p->step == count;
    p->wait += p->delay;
    if (p->next_sound >= end)
        return false;
    p->hold += play_sound(host, &sounds[p->next_sound++]);
    return true;
}

static void advance_playback(QbHost* host, double dt) {
    QbPlayback* const p = &host->playback;
    if (!p->playing || p->paused)
        return;
    /* What a frame overshoots by comes off the next wait, so a tune keeps its time. */
    p->wait = fmax(p->wait - dt, -dt);
    p->hold = fmax(p->hold - dt, -dt);
    if (p->speaking && (p->hold <= 0.0 || !qb_tts_speaking(host->tts))) {
        qb_tts_stop(host->tts);
        p->speaking = false;
        p->hold     = 0.0;
    }
    while (p->wait <= 0.0 && p->hold <= 0.0 && has_more(host)) {
        if (release_step(host))
            break; /* one sound a frame, however long the frame was */
    }
    p->playing = p->animating || p->wait > 0.0 || p->hold > 0.0 || has_more(host);
}

/* Ends the program's sounds. What it drew so far stays. */
static void stop_playback(QbHost* host) {
    QbPlayback* const p = &host->playback;
    if (p->speaking)
        qb_tts_stop(host->tts);
    km_audio_stop_voice(&host->engine.audio, p->voice);
    p->speaking  = false;
    p->playing   = false;
    p->animating = false;
    p->voice     = 0u;
}

/* Begins at the first step of whatever the sandbox holds now. */
static void start_playback(QbHost* host) {
    const QbPlayback old = host->playback;
    host->playback       = (QbPlayback){.delay      = old.delay,
                                        .paused     = old.paused,
                                        .step_first = old.step_first,
                                        .playing    = true,
                                        .all_shown  = old.delay <= 0.0};
}

/* Shows one more step and waits there. After the last one it asks for the next call to draw, or ends the program. */
static void next_step(QbHost* host) {
    QbPlayback* const p = &host->playback;
    p->paused           = true;
    if (!p->playing)
        return;
    if (!has_more(host)) {
        if (p->animating)
            p->step_first = true; /* the drain calls draw */
        else
            stop_playback(host);
        return;
    }
    p->all_shown = false;
    p->wait      = 0.0;
    /* Speech goes on until it ends or the next utterance cuts it off. */
    if (!p->speaking)
        p->hold = 0.0;
    (void)release_step(host);
}

/* Calls draw if it is time to. */
static void animate(QbHost* host, double dt) {
    QbPlayback* const p = &host->playback;
    if (!p->animating || (p->paused && !p->step_first))
        return;
    p->draw_wait        = fmax(p->draw_wait - dt, -dt);
    const bool sounding = p->hold > 0.0 || has_more(host);
    const bool stepping = p->step_first || p->delay > 0.0;
    const bool mute     = !stepping && sounding;
    if (!p->step_first && (p->draw_wait > 0.0 || (stepping && (sounding || p->wait > 0.0))))
        return;
    /* A slow call delays the next one; it does not leave more to catch up on. */
    p->draw_wait = fmin(p->draw_wait, 0.0) + DRAW_SECONDS;
    if (p->draw_wait <= 0.0)
        p->draw_wait = DRAW_SECONDS;
    p->animating = qb_sandbox_call_draw(host->sandbox, mute) && qb_sandbox_has_draw(host->sandbox);
    p->draws += 1u;
    p->all_shown = !stepping;
    p->step      = 0u;
    if (!mute)
        p->next_sound = 0u;
    if (!stepping)
        (void)qb_sandbox_steps(host->sandbox, &p->step);
    if (p->step_first) {
        p->step_first = false;
        if (has_more(host))
            next_step(host);
    }
    advance_playback(host, 0.0);
}

static void set_delay(QbPlayback* p, double seconds) {
    p->delay     = fmax(seconds, 0.0);
    p->wait      = fmin(p->wait, p->delay);
    p->all_shown = p->all_shown || (p->playing && !p->paused && p->delay <= 0.0);
}

NATIVE(host_sandbox_playback) {
    const QbHost* const        host  = userdata;
    const QbPlayback* const    p     = &host->playback;
    size_t                     count = 0u;
    const QbSandboxStep* const steps = qb_sandbox_steps(host->sandbox, &count);
    /* When whole calls to draw go by, their last step is nothing to point at. */
    const bool                 flows = p->animating && !p->paused && p->delay <= 0.0 && p->draws > 0u;
    const QbSandboxStep* const last  = p->step > 0u && !flows ? &steps[p->step - 1u] : nullptr;
    KmHostValue                span  = km_host_bool(false);
    if (last && last->has_span) {
        span = km_host_list_new(4u);
        (void)km_host_list_push(&span, km_host_int(last->start_line));
        (void)km_host_list_push(&span, km_host_int(last->start_col));
        (void)km_host_list_push(&span, km_host_int(last->end_line));
        (void)km_host_list_push(&span, km_host_int(last->end_col));
    }
    static const char* const answers[] = {[QB_SANDBOX_ANSWER_YES] = "yes", [QB_SANDBOX_ANSWER_NO] = "no"};

    KmHostValue pass = km_host_bool(false);
    if (last && last->pass > 0u) {
        pass = km_host_list_new(2u);
        (void)km_host_list_push(&pass, km_host_int(last->pass));
        (void)km_host_list_push(&pass, km_host_int(last->passes));
    }
    const QbTurtlePose pose   = qb_sandbox_turtle_at(host->sandbox, p->step);
    KmHostValue        turtle = km_host_list_new(3u);
    (void)km_host_list_push(&turtle, km_host_float(pose.x));
    (void)km_host_list_push(&turtle, km_host_float(pose.y));
    (void)km_host_list_push(&turtle, km_host_float(pose.heading_deg));

    const bool answered = last && last->answer != QB_SANDBOX_ANSWER_NONE;
    *out                = km_host_list_new(10u);
    put(out, "step", km_host_uint64(p->step));
    put(out, "count", km_host_uint64(count));
    put(out, "span", span);
    put(out, "playing?", km_host_bool(p->playing && !p->paused));
    put(out, "paused?", km_host_bool(p->playing && p->paused));
    put(out, "failed?", km_host_bool(last && p->step == count && !qb_sandbox_status(host->sandbox)->ok));
    put(out, "pass", pass);
    put(out, "answer", answered ? km_host_symbol_dup(answers[last->answer]) : km_host_bool(false));
    put(out, "turtle", turtle);
    put(out, "truncated-trace?", km_host_bool(qb_sandbox_status(host->sandbox)->truncated_trace));
    return true;
}

NATIVE(host_sandbox_playback_set) {
    QbHost* const     host    = userdata;
    QbPlayback* const p       = &host->playback;
    const char* const command = strings(argc, argv, 1u) ? argv[0].as.string : "";
    double            seconds = 0.0;
    if (strcmp(command, "delay") == 0 && argc == 2u && number(&argv[1], &seconds)) {
        set_delay(p, seconds);
    } else if (strcmp(command, "pause") == 0) {
        p->paused = true;
    } else if (strcmp(command, "resume") == 0) {
        p->paused = false;
        set_delay(p, p->delay);
    } else if (strcmp(command, "step") == 0) {
        if (host->program_count > 0u)
            p->step_first = true;
        else
            next_step(host);
    } else if (strcmp(command, "finish") == 0) {
        (void)qb_sandbox_steps(host->sandbox, &p->step);
        (void)qb_sandbox_audio_ops(host->sandbox, &p->next_sound);
        p->all_shown = true;
        p->wait      = 0.0;
    } else if (strcmp(command, "stop") == 0) {
        stop_playback(host);
    } else {
        return fail(
            err,
            err_cap,
            "qb/sandbox-playback-set! expects 'delay and seconds, or 'pause, 'resume, 'step, 'finish, or 'stop");
    }
    *out = km_host_bool(true);
    return true;
}

/* ── Programs ────────────────────────────────────────────────────────────── */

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
    if (room) {
        host->programs[host->program_count++] = source;
        host->playback.paused                 = false; /* pausing after this call pauses the new program */
        host->playback.step_first             = false;
    } else {
        free(source);
    }
    *out = km_host_bool(room);
    return true;
}

NATIVE(host_sandbox_reset) {
    QbHost* const host = userdata;
    drop_programs(host);
    host->reset_pending       = true;
    host->playback.paused     = false;
    host->playback.step_first = false;
    *out                      = km_host_bool(true);
    return true;
}

NATIVE(host_sandbox_result) {
    const QbHost* const          host = userdata;
    const QbSandboxStatus* const st   = qb_sandbox_status(host->sandbox);
    *out                              = km_host_list_new(14u);
    put(out, "seq", km_host_uint64(host->eval_seq));
    put(out, "ok?", km_host_bool(st->ok));
    put(out, "pending?", km_host_bool(host->reset_pending || host->program_count > 0u));
    put(out, "result", km_host_string_dup(st->result));
    put(out, "stdout", km_host_string_dup(st->stdout_text));
    put(out, "stderr", km_host_string_dup(st->stderr_text));
    put(out, "error", km_host_string_dup(st->error_text));
    put(out, "truncated-draw?", km_host_bool(st->truncated_draw));
    put(out, "truncated-audio?", km_host_bool(st->truncated_audio));
    put(out, "turtle-x", km_host_float(st->turtle_x));
    put(out, "turtle-y", km_host_float(st->turtle_y));
    put(out, "turtle-heading", km_host_float(st->turtle_heading_deg));
    put(out, "pen-down?", km_host_bool(st->pen_down));
    put(out, "draws", host->playback.animated ? km_host_uint64(host->playback.draws) : km_host_bool(false));
    return true;
}

NATIVE(host_sandbox_turtle_ops) {
    static const char* const kinds[] = {
        [QB_TURTLE_LINE] = "line", [QB_TURTLE_DOT] = "dot", [QB_TURTLE_CIRCLE] = "circle"};
    const QbHost* const     host  = userdata;
    size_t                  count = 0u;
    const QbTurtleOp* const ops   = host->playback.all_shown
                                        ? qb_sandbox_turtle_ops(host->sandbox, &count)
                                        : qb_sandbox_turtle_ops_at(host->sandbox, host->playback.step, &count);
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
    if (host->view.open) {
        *out = km_host_bool(host->view.live); /* a rehearsal */
        return true;
    }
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
    if (host->view.open) {
        *out = km_host_bool(host->view.live); /* a rehearsal */
        return true;
    }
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

/* ── Views ───────────────────────────────────────────────────────────────── */

static void move_point(float* x, float* y, const QbView* v) {
    *x = v->rect.x + *x * v->scale;
    *y = v->rect.y + *y * v->scale;
}

static void move_rect(KmRect* r, const QbView* v) {
    move_point(&r->x, &r->y, v);
    r->w *= v->scale;
    r->h *= v->scale;
}

/* A thin line stays visible. */
static float thin(float thickness, const QbView* v) {
    return fmaxf(thickness * v->scale, fminf(thickness, 1.0f));
}

/* From the view's screen to the real one. */
static void move_command(KmDrawCmd* c, const QbView* v) {
    switch (c->kind) {
    case KM_CMD_CLEAR:
    case KM_CMD_INSTANCES:
        break;
    case KM_CMD_RECT:
        move_rect(&c->as.rect.rect, v);
        c->as.rect.thickness = thin(c->as.rect.thickness, v);
        break;
    case KM_CMD_LINE:
        move_point(&c->as.line.x0, &c->as.line.y0, v);
        move_point(&c->as.line.x1, &c->as.line.y1, v);
        c->as.line.thickness = thin(c->as.line.thickness, v);
        break;
    case KM_CMD_CIRCLE:
        move_point(&c->as.circle.cx, &c->as.circle.cy, v);
        c->as.circle.radius *= v->scale;
        c->as.circle.thickness = thin(c->as.circle.thickness, v);
        break;
    case KM_CMD_TRIANGLE:
        move_point(&c->as.triangle.x0, &c->as.triangle.y0, v);
        move_point(&c->as.triangle.x1, &c->as.triangle.y1, v);
        move_point(&c->as.triangle.x2, &c->as.triangle.y2, v);
        break;
    case KM_CMD_TEXT:
        move_point(&c->as.text.x, &c->as.text.y, v);
        c->as.text.scale *= v->scale;
        c->as.text.max_w *= v->scale;
        break;
    case KM_CMD_SPRITE:
        move_rect(&c->as.sprite.dst, v);
        break;
    case KM_CMD_CLIP:
        move_rect(&c->as.clip.rect, v);
        break;
    }
}

/* Puts the views' sandbox in the place of the kid's, or back. */
static void swap_runners(QbHost* host) {
    const QbRunner in = host->other;
    host->other       = (QbRunner){.sandbox       = host->sandbox,
                                   .program_count = host->program_count,
                                   .reset_pending = host->reset_pending,
                                   .eval_seq      = host->eval_seq,
                                   .playback      = host->playback};
    memcpy(host->other.programs, host->programs, sizeof(host->programs));
    memcpy(host->programs, in.programs, sizeof(host->programs));
    host->sandbox       = in.sandbox;
    host->program_count = in.program_count;
    host->reset_pending = in.reset_pending;
    host->eval_seq      = in.eval_seq;
    host->playback      = in.playback;
}

static void end_view(QbHost* host) {
    QbView* const   v = &host->view;
    KmEngine* const e = &host->engine;
    v->spare          = e->draw;
    e->draw           = v->outer;
    e->width          = v->width;
    e->height         = v->height;
    e->input          = v->input;
    v->outer          = (KmDrawList){};
    v->open           = false;
    swap_runners(host);
    for (size_t i = 0u; i < v->spare.count; ++i)
        move_command(&v->spare.cmds[i], v);
    for (size_t i = 0u; i < v->spare.instance_count; ++i)
        move_rect(&v->spare.instances[i].dst, v);
    km_draw_push_clip(&e->draw, v->rect);
    (void)km_draw_list_append(&e->draw, &v->spare); /* turns a clear into a fill of the clip */
    km_draw_pop_clip(&e->draw);
}

NATIVE(host_view_begin) {
    QbHost* const host = userdata;
    double        n[6] = {};
    bool          ok   = argc == 7u && !host->view.open;
    for (size_t i = 0u; ok && i < 6u; ++i)
        ok = number(&argv[i], &n[i]) && (i < 2u || (n[i] >= 1.0 && n[i] <= 16384.0));
    if (!ok)
        return fail(err, err_cap, "qb/view-begin! expects (x y w h width height live?), with no view open");
    QbView* const       v     = &host->view;
    KmEngine* const     e     = &host->engine;
    KmInputState* const in    = &e->input;
    const double        scale = fmin(n[2] / n[4], n[3] / n[5]);
    v->open                   = true;
    v->used                   = true;
    swap_runners(host);
    v->live   = truthy(&argv[6]);
    v->scale  = (float)scale;
    v->rect   = (KmRect){(float)n[0], (float)n[1], (float)(n[4] * scale), (float)(n[5] * scale)};
    v->width  = e->width;
    v->height = e->height;
    v->input  = *in;
    v->outer  = e->draw;
    e->draw   = v->spare;
    v->spare  = (KmDrawList){};
    km_draw_reset(&e->draw);
    e->width  = (uint32_t)n[4];
    e->height = (uint32_t)n[5];
    if (!v->live) {
        *in         = (KmInputState){};
        in->mouse_x = -10000.0f;
        in->mouse_y = -10000.0f;
    } else {
        if (!km_rect_contains(v->rect, in->mouse_x, in->mouse_y)) {
            memset(in->mouse_pressed, 0, sizeof(in->mouse_pressed));
            in->scroll_y = 0.0f;
        }
        in->mouse_x = (in->mouse_x - v->rect.x) / v->scale;
        in->mouse_y = (in->mouse_y - v->rect.y) / v->scale;
        in->mouse_dx /= v->scale;
        in->mouse_dy /= v->scale;
    }
    *out = km_host_bool(true);
    return true;
}

NATIVE(host_view_end) {
    QbHost* const host = userdata;
    if (!host->view.open)
        return fail(err, err_cap, "qb/view-end!: no view is open");
    end_view(host);
    *out = km_host_bool(true);
    return true;
}

NATIVE(host_hush) {
    QbHost* const host = userdata;
    qb_tts_stop(host->tts);
    km_audio_stop_all(&host->engine.audio);
    *out = km_host_bool(true);
    return true;
}

/* ── (quietbook words) ───────────────────────────────────────────────────── */

typedef struct {
    size_t                  distance;
    const SummaSchemeValue* entry;
} NearWord;

/* One bit for each letter in the text. */
static uint32_t letters_in(SummaString text) {
    uint32_t bits = 0u;
    for (size_t i = 0u; i < text->length; ++i)
        bits |= 1u << ((unsigned char)text->value[i] % 32u);
    return bits;
}

/* (near-words typed entries reach) returns a (distance . entry) for each (word . anything) in `entries` that is at
 * most `reach` slips from `typed`, the closest first and otherwise in order. In Scheme, this takes milliseconds. */
static SummaSchemeError near_words([[maybe_unused]] const SummaSchemeEnvironment env,
                                   const SummaList                               args,
                                   [[maybe_unused]] void*                        userdata,
                                   SummaSchemeValue*                             out) {
    if (!args || args->length != 3u || args->value[0].type != SummaSchemeStringType ||
        !args->value[0].value.string.value || args->value[2].type != SummaSchemeIntegerType ||
        args->value[2].value.integer.value < 0)
        return summa_make_error("near-words - expects (typed entries reach)");
    const SummaString typed   = args->value[0].value.string.value;
    const size_t      reach   = (size_t)args->value[2].value.integer.value;
    const uint32_t    letters = letters_in(typed);
    NearWord*         near    = nullptr;
    size_t            count   = 0u;
    size_t            cap     = 0u;
    bool              ok      = true;
    for (const SummaSchemeValue* rest = &args->value[1]; ok && rest->type == SummaSchemePairType && rest->value.pair;
         rest                         = &rest->value.pair->cdr) {
        const SummaSchemeValue* const entry = &rest->value.pair->car;
        if (entry->type != SummaSchemePairType || !entry->value.pair ||
            entry->value.pair->car.type != SummaSchemeStringType || !entry->value.pair->car.value.string.value)
            continue;
        const SummaString word = entry->value.pair->car.value.string.value;
        const size_t      longer =
            word->length > typed->length ? word->length - typed->length : typed->length - word->length;
        /* A slip changes the length by at most one, and the set of letters by at most two. These skip most words. */
        if (longer > reach || (size_t)__builtin_popcount(letters ^ letters_in(word)) > 2u * reach)
            continue;
        size_t distance = 0u;
        ok = summa_fuzzy_damerau_levenshtein(typed->value, typed->length, word->value, word->length, &distance) ==
             SUMMA_FUZZY_OK;
        if (!ok || distance > reach)
            continue;
        if (count == cap) {
            cap                   = cap ? cap * 2u : 64u;
            NearWord* const grown = realloc(near, cap * sizeof(*near));
            ok                    = grown != nullptr;
            if (!ok)
                break;
            near = grown;
        }
        near[count++] = (NearWord){.distance = distance, .entry = entry};
    }

    SummaSchemeValue result = summa_make_scheme_null();
    for (size_t distance = reach + 1u; ok && distance-- > 0u;) {
        for (size_t i = count; ok && i-- > 0u;) {
            if (near[i].distance != distance)
                continue;
            SummaSchemeValue entry = {};
            ok                     = !summa_scheme_value_copy(&entry, near[i].entry).had;
            if (ok)
                result = summa_scheme_pair_make(
                    summa_scheme_pair_make(summa_make_scheme_integer((int64_t)distance), entry), result);
        }
    }
    free(near);
    if (!ok) {
        summa_scheme_value_free(&result);
        return summa_make_error("near-words - out of memory");
    }
    *out = result;
    return summa_success();
}

static bool register_words(SummaSchemeEnvironment env) {
    return !summa_scheme_environment_define_native(env, "near-words", near_words, nullptr).had;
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
        {{"quietbook", "words"}, register_words},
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
        {"qb/sfx-prepare!", host_sfx_prepare, host},
        {"qb/instruments", host_instruments, host},
        {"qb/drums", host_drums, host},
        {"qb/sandbox-run!", host_sandbox_run, host},
        {"qb/sandbox-reset!", host_sandbox_reset, host},
        {"qb/sandbox-result", host_sandbox_result, host},
        {"qb/sandbox-playback", host_sandbox_playback, host},
        {"qb/sandbox-playback-set!", host_sandbox_playback_set, host},
        {"qb/sandbox-turtle-ops", host_sandbox_turtle_ops, host},
        {"qb/sandbox-logic-state", host_sandbox_logic_state, host},
        {"qb/storage-save!", host_storage_save, host},
        {"qb/storage-load", host_storage_load, host},
        {"qb/storage-list", host_storage_list, host},
        {"qb/print-pdf!", host_print_pdf, host},
        {"qb/load-usb-pack", host_load_usb_pack, host},
        {"qb/hush!", host_hush, host},
        {"qb/view-begin!", host_view_begin, host},
        {"qb/view-end!", host_view_end, host},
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
    else if (!qb_sandbox_create(&host->sandbox, cfg->seed) || !qb_sandbox_create(&host->other.sandbox, cfg->seed))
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
    if (host->view.open)
        end_view(host);
    drop_programs(host);
    swap_runners(host);
    drop_programs(host);
    km_cartridge_destroy(host->ui_cart);
    simplogic_canvas_destroy(host->logic_canvas);
    qb_sandbox_destroy(host->sandbox);
    qb_sandbox_destroy(host->other.sandbox);
    qb_sfx_free(host->sfx, &host->engine.audio);
    qb_tts_free(host->tts);
    qb_storage_free(host->storage);
    km_draw_free(&host->view.spare);
    km_engine_free(&host->engine);
    free((char*)host->cfg.data_dir);
    free((char*)host->cfg.usb_pack_dir);
    free(host);
}

/* ── Between frames ──────────────────────────────────────────────────────── */

static void run_programs(QbHost* host, double dt) {
    if (host->reset_pending) {
        host->reset_pending = false;
        stop_playback(host);
        if (!qb_sandbox_reset(host->sandbox))
            fprintf(stderr, "quietbook: cannot reset the sandbox\n");
        start_playback(host);
    }
    if (host->program_count > 0u) {
        char* const source = host->programs[0];
        host->program_count -= 1u;
        memmove(host->programs, host->programs + 1, host->program_count * sizeof(host->programs[0]));
        const bool animating = host->playback.animating;
        stop_playback(host);
        const bool ok = qb_sandbox_eval(host->sandbox, source, true); /* the status holds the outcome */
        free(source);
        host->eval_seq += 1u;
        start_playback(host);
        host->playback.animating =
            ok && qb_sandbox_has_draw(host->sandbox) && (animating || qb_sandbox_defined_draw(host->sandbox));
        host->playback.animated = host->playback.animating;
        if (host->playback.step_first) {
            host->playback.step_first = false;
            next_step(host);
        }
        advance_playback(host, 0.0);
    } else {
        advance_playback(host, dt);
        animate(host, dt);
    }
}

void qb_host_drain_sandbox(QbHost* host, double dt) {
    if (!host)
        return;
    if (host->view.open)
        end_view(host);
    qb_tts_poll(host->tts);
    const bool viewed = host->view.used;
    host->view.used   = false;
    if (viewed)
        swap_runners(host);
    run_programs(host, dt);
    if (viewed)
        swap_runners(host);
}

void qb_host_drain_now_for_test(QbHost* host, double dt) {
    qb_host_drain_sandbox(host, dt);
}
