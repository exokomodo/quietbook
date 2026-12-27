#define _POSIX_C_SOURCE 200809L
#define _DARWIN_C_SOURCE /* macOS hides mkdtemp in strict POSIX mode */
#define SUMMA_TEST_IMPLEMENTATION
#include <quietbook/qb_host.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <summa/test/test.h>
#include <sys/stat.h>
#include <time.h>
#include <unistd.h>

typedef QbHost* HostPtr;

static char g_root[512];

static constexpr double DT = 1.0 / 60.0;

static HostPtr host_make(bool kiosk) {
    QbHostConfig cfg = qb_host_config_default();
    cfg.headless     = true;
    cfg.kiosk        = kiosk;
    cfg.initial_room = "logic";
    cfg.data_dir     = g_root;
    cfg.usb_pack_dir = g_root;
    char    err[256] = {};
    QbHost* host     = nullptr;

    const bool ok = qb_host_create(&host, &cfg, err, sizeof(err)) &&
                    km_cartridge_load_cstr(host->ui_cart,
                                           "(import (scheme base) (quietbook host))"
                                           "(define (result key) (cdr (assq key (qb/sandbox-result))))"
                                           "(define (playback key) (cdr (assq key (qb/sandbox-playback))))",
                                           err,
                                           sizeof(err));
    SUMMA_TEST_ASSERT_MSG(ok, err);
    return host;
}

#define WITH_HOST(name, kiosk) SUMMA_TEST_SCOPED_VALUE(HostPtr, name, host_make(kiosk), qb_host_destroy)

/* Evaluates in the UI cartridge and compares the printed result. */
static void expect(QbHost* host, const char* expr, const char* want) {
    char out[2048] = {};
    char err[256]  = {};
    char msg[2600];
    (void)km_cartridge_eval(host->ui_cart, expr, out, sizeof(out), err, sizeof(err));
    snprintf(msg, sizeof(msg), "%.200s => %.1000s %.200s, not %.1000s", expr, out, err, want);
    SUMMA_TEST_ASSERT_MSG(strcmp(out, want) == 0, msg);
}

static void expect_error(QbHost* host, const char* expr) {
    char out[256] = {};
    char err[256] = {};
    SUMMA_TEST_ASSERT_MSG(!km_cartridge_eval(host->ui_cart, expr, out, sizeof(out), err, sizeof(err)), expr);
    SUMMA_TEST_ASSERT(err[0] != '\0');
}

static void step(QbHost* host) {
    char err[256] = {};
    SUMMA_TEST_ASSERT_MSG(km_cartridge_step(host->ui_cart, 1.0f / 60.0f, false, err, sizeof(err)), err);
}

static void test_libraries_are_registered(void) {
    WITH_HOST(host, false) {
        expect(host, "(begin (import (summa color)) (procedure? color-mix))", "#t");
        expect(host, "(begin (import (summa fuzzy)) (procedure? fuzzy-rank))", "#t");
        expect(host, "(begin (import (summa expr)) (procedure? expr-eval))", "#t");
        expect(host, "(begin (import (summa pdf)) (procedure? pdf-render))", "#t");
        expect(host, "(begin (import (summa path)) (procedure? path-join-safe))", "#t");
        expect(host, "(and (procedure? simplogic/draw-canvas!) (procedure? simplogic/draw-waveform!))", "#t");
        expect(host, "(fuzzy-levenshtein \"dino\" \"dno\")", "1");
        expect(host, "(begin (import (quietbook words)) (procedure? near-words))", "#t");
        expect(host, "(near-words \"dgo\" '((\"cat\") (\"dog\" . 1) 7 (\"dgo\")) 1)", "((0 \"dgo\") (1 \"dog\" . 1))");
        expect(host, "(near-words \"dgo\" 5 1)", "()");
        expect(host, "(guard (e (#t 'refused)) (near-words 'dgo '() 1))", "refused");
        expect(host, "(guard (e (#t 'refused)) (near-words \"dgo\" '() -1))", "refused");
    }
}

/* A library body sees only what it imports, so rooms need the drawing and input natives as libraries. */
static void test_natives_are_importable_from_libraries(void) {
    WITH_HOST(host, false) {
        expect(host,
               "(begin (define-library (test room) (export size canvas?)"
               "  (import (scheme base) (quietbook komodo) (simplogic canvas))"
               "  (begin (define (size) (list (km/width) (km/height)))"
               "         (define (canvas?) (procedure? simplogic/draw-canvas!))))"
               "  (import (test room)) (list (size) (canvas?)))",
               "((1280 800) #t)");
    }
}

static void test_config(void) {
    WITH_HOST(host, true) {
        expect(host,
               "(map (lambda (k) (cdr (assq k (qb/config)))) '(headless? kiosk? littles? initial-room))",
               "(#t #t #f \"logic\")");
        expect(host, "(string? (cdr (assq 'data-dir (qb/config))))", "#t");
        expect(host, "(string? (cdr (assq 'usb-pack-dir (qb/config))))", "#t");
    }
}

static void test_bad_configs_fail(void) {
    char         err[256] = {};
    QbHost*      host     = nullptr;
    QbHostConfig cfg      = qb_host_config_default();
    cfg.data_dir          = g_root;
    cfg.headless          = true;
    cfg.initial_room      = "attic";
    SUMMA_TEST_ASSERT(!qb_host_create(&host, &cfg, err, sizeof(err)));
    SUMMA_TEST_ASSERT(host == nullptr);
    SUMMA_TEST_ASSERT_MSG(strstr(err, "attic") && strstr(err, "music"), err);

    cfg.initial_room = nullptr;
    cfg.width        = 0u;
    SUMMA_TEST_ASSERT(!qb_host_create(&host, &cfg, err, sizeof(err)));
    SUMMA_TEST_ASSERT(host == nullptr);
    qb_host_destroy(nullptr);
}

static void test_programs_wait_for_the_drain(void) {
    WITH_HOST(host, false) {
        char err[256] = {};
        SUMMA_TEST_ASSERT(km_cartridge_load_cstr(host->ui_cart,
                                                 "(define queued #f)"
                                                 "(define (km-update dt)"
                                                 "  (if (not queued) (set! queued (qb/sandbox-run! \"(+ 40 2)\"))))",
                                                 err,
                                                 sizeof(err)));
        step(host);
        expect(host, "queued", "#t");
        expect(host, "(map result '(seq pending? result))", "(0 #t \"\")");

        qb_host_drain_sandbox(host, DT);
        expect(host, "(map result '(seq pending? ok? result error))", "(1 #f #t \"42\" \"\")");

        step(host);
        qb_host_drain_now_for_test(host, DT);
        expect(host, "(result 'seq)", "1");
    }
}

static void test_programs_run_in_order(void) {
    WITH_HOST(host, false) {
        expect(host, "(begin (qb/sandbox-run! \"(define a 1)\") (qb/sandbox-run! \"(+ a 1)\"))", "#t");
        qb_host_drain_sandbox(host, DT);
        expect(host, "(map result '(seq pending?))", "(1 #t)");
        qb_host_drain_sandbox(host, DT);
        expect(host, "(map result '(seq pending? result))", "(2 #f \"2\")");

        /* A fresh run replaces what is waiting and forgets `a`. */
        expect(host, "(begin (qb/sandbox-run! \"(define a 5)\") (qb/sandbox-run! \"a\" #t))", "#t");
        qb_host_drain_sandbox(host, DT);
        expect(host, "(map result '(seq pending? ok?))", "(3 #f #f)");
        expect(host, "(> (string-length (result 'error)) 0)", "#t");

        /* A full queue says no, and destroying the host frees what is left. */
        for (int i = 0; i < QB_HOST_MAX_PROGRAMS; ++i)
            expect(host, "(qb/sandbox-run! \"1\")", "#t");
        expect(host, "(qb/sandbox-run! \"1\")", "#f");
        expect(host, "(qb/sandbox-run! \"2\" #t)", "#t");
        expect_error(host, "(qb/sandbox-run!)");
        expect_error(host, "(qb/sandbox-run! 5)");
    }
}

static void test_drawing_gates_and_reset(void) {
    WITH_HOST(host, false) {
        expect(host,
               "(qb/sandbox-run! \"(fd 10) (dot 4) (circle 5) (gate-add 'input 1 2) (say \\\"hi\\\") (display 7)\")",
               "#t");
        qb_host_drain_sandbox(host, DT);
        expect(host, "(map result '(ok? stdout error))", "(#t \"7\" \"\")");
        expect(host, "(map car (qb/sandbox-turtle-ops))", "(line dot circle)");
        expect(host, "(map length (qb/sandbox-turtle-ops))", "(11 11 11)");
        expect(host, "(symbol? (car (car (qb/sandbox-turtle-ops))))", "#t");
        expect(host, "(map length (qb/sandbox-logic-state))", "(5)");
        expect(host, "(boolean? (list-ref (car (qb/sandbox-logic-state)) 4))", "#t");
        expect(host, "(begin (qb/sandbox-reset!) (length (qb/sandbox-turtle-ops)))", "3");
        qb_host_drain_sandbox(host, DT);
        expect(host, "(append (qb/sandbox-turtle-ops) (qb/sandbox-logic-state))", "()");
        expect(host, "(map result '(seq turtle-x turtle-y pen-down?))", "(1 0.0 0.0 #t)");
    }
}

static void test_dropped_sounds_are_reported(void) {
    WITH_HOST(host, false) {
        expect(host, "(qb/sandbox-run! \"(do ((i 0 (+ i 1))) ((= i 65)) (note 60))\")", "#t");
        qb_host_drain_sandbox(host, DT);
        expect(host, "(map result '(ok? truncated-audio? truncated-draw?))", "(#t #t #f)");
        expect(host, "(qb/sandbox-run! \"(note 60)\")", "#t");
        qb_host_drain_sandbox(host, DT);
        expect(host, "(result 'truncated-audio?)", "#f");
    }
}

static void test_kid_exit_does_not_end_the_ui(void) {
    WITH_HOST(host, false) {
        expect(host, "(qb/sandbox-run! \"(exit 3)\")", "#t");
        qb_host_drain_sandbox(host, DT);
        step(host);
        SUMMA_TEST_ASSERT(!km_cartridge_exit_requested(host->ui_cart, nullptr));
        SUMMA_TEST_ASSERT(!host->engine.quit_requested);
    }
}

static void test_storage(void) {
    WITH_HOST(host, false) {
        expect(host, "(qb/storage-list \"sam\")", "()");
        expect(host, "(qb/storage-load \"sam\" \"story.txt\")", "#f");
        expect(host, "(qb/storage-save! \"sam\" \"story.txt\" \"Once upon\\na time\")", "#t");
        expect(host, "(string=? (qb/storage-load \"sam\" \"story.txt\") \"Once upon\\na time\")", "#t");
        expect(host, "(qb/print-pdf! \"sam\" \"story.pdf\" \"Story\" \"Once\" #t)", "#t");
        expect(host, "(qb/storage-list \"sam\")", "(\"story.pdf\" \"story.txt\")");

        expect(host, "(qb/storage-save! \"sam\" \"../evil\" \"x\")", "#f");
        expect(host, "(qb/storage-save! \"../evil\" \"story.txt\" \"x\")", "#f");
        expect(host, "(qb/storage-load \"sam\" \"../evil\")", "#f");
        expect(host, "(qb/storage-load \"../evil\" \"story.txt\")", "#f");
        expect(host, "(qb/storage-list \"../evil\")", "()");
        expect(host, "(qb/print-pdf! \"sam\" \"../evil.pdf\" \"Story\" \"Once\" #f)", "#f");
        expect_error(host, "(qb/storage-save! \"sam\" \"story.txt\" 5)");
    }
}

static void test_usb_pack(void) {
    WITH_HOST(host, false) {
        expect(host, "(qb/load-usb-pack)", "#f");
        char path[600];
        snprintf(path, sizeof(path), "%s/quietbook-pack.dron", g_root);
        FILE* const f = fopen(path, "wb");
        SUMMA_TEST_ASSERT_NOT_NULL(f);
        if (f) {
            fputs("{:words []}", f);
            fclose(f);
        }
        expect(host, "(qb/load-usb-pack)", "\"{:words []}\"");
        unlink(path);
    }
}

static void test_input_sound_and_speech(void) {
    WITH_HOST(host, false) {
        expect(host, "(qb/text-input)", "\"\"");
        km_engine_inject_text(&host->engine, "hi");
        expect(host, "(qb/text-input)", "\"hi\"");

        /* Headless: accepted, but silent. */
        expect(host, "(qb/speak! \"hello\")", "#t");
        expect(host, "(qb/sfx-note! \"bell\" 60 0.5 0.5)", "#t");
        expect(host, "(qb/sfx-drum! 'kick 1)", "#t");
        expect(host, "(qb/sfx-prepare! \"flute\" 60 0.5)", "#t");
        SUMMA_TEST_ASSERT(qb_sfx_notes_made(host->sfx) == 0u);
        expect(host, "(car (qb/instruments))", "(\"Keys\" \"piano\" \"organ\" \"accordion\")");
        expect(host, "(length (qb/instruments))", "5");
        expect(host, "(car (qb/drums))", "\"kick\"");
        expect(host, "(length (qb/drums))", "10");
        for (size_t i = 0u; i < KM_AUDIO_MAX_VOICES; ++i)
            SUMMA_TEST_ASSERT(!host->engine.audio.voices[i].active);
        expect_error(host, "(qb/speak! 5)");
        expect_error(host, "(qb/sfx-note! \"bell\" \"loud\" 0.5 0.5)");
        expect_error(host, "(qb/sfx-drum! \"kick\")");
        expect_error(host, "(qb/sfx-prepare! \"flute\" 60)");
    }
}

static size_t active_voices(const QbHost* host) {
    size_t n = 0u;
    for (size_t i = 0u; i < KM_AUDIO_MAX_VOICES; ++i)
        n += host->engine.audio.voices[i].active ? 1u : 0u;
    return n;
}

/* Without a window nothing reaches a speaker, but the mixer shows what would play. */
static void test_sound_when_not_headless(void) {
    QbHostConfig cfg = qb_host_config_default();
    cfg.data_dir     = g_root;
    char    err[256] = {};
    QbHost* host     = nullptr;

    const bool ok = qb_host_create(&host, &cfg, err, sizeof(err)) &&
                    km_cartridge_load_cstr(host->ui_cart, "(import (scheme base) (quietbook host))", err, sizeof(err));
    SUMMA_TEST_ASSERT_MSG(ok, err);
    if (ok) {
        expect(host, "(qb/sfx-prepare! \"flute\" 60 0.5)", "#t");
        SUMMA_TEST_ASSERT(active_voices(host) == 0u && qb_sfx_notes_made(host->sfx) == 1u);
        expect(host, "(qb/sfx-note! \"bell\" 1e300 0.5 0.5)", "#t");
        SUMMA_TEST_ASSERT(active_voices(host) == 1u);
        km_audio_stop_all(&host->engine.audio);

        /* One at a time: the drum waits for the note. */
        expect(host, "(qb/sandbox-run! \"(note 'C4 1) (drum 'kick)\")", "#t");
        SUMMA_TEST_ASSERT(active_voices(host) == 0u);
        qb_host_drain_sandbox(host, 0.25);
        SUMMA_TEST_ASSERT(active_voices(host) == 1u);
        for (int i = 0; i < 3; ++i)
            qb_host_drain_sandbox(host, 0.25);
        SUMMA_TEST_ASSERT(active_voices(host) == 1u);
        qb_host_drain_sandbox(host, 0.25);
        SUMMA_TEST_ASSERT(active_voices(host) == 2u);

        /* Stopping silences the note that is ringing, and so does a new run. */
        km_audio_stop_all(&host->engine.audio);
        expect(host, "(qb/sandbox-run! \"(note 'C4 4) (note 'e4 4)\")", "#t");
        qb_host_drain_sandbox(host, DT);
        SUMMA_TEST_ASSERT(active_voices(host) == 1u);
        expect(host, "(qb/sandbox-playback-set! 'stop)", "#t");
        SUMMA_TEST_ASSERT(active_voices(host) == 0u);
        qb_host_drain_sandbox(host, 5.0);
        SUMMA_TEST_ASSERT(active_voices(host) == 0u);
        expect(host, "(qb/sandbox-run! \"(note 'C4 4)\")", "#t");
        qb_host_drain_sandbox(host, DT);
        expect(host, "(qb/sandbox-run! \"1\")", "#t");
        qb_host_drain_sandbox(host, DT);
        SUMMA_TEST_ASSERT(active_voices(host) == 0u);
    }
    qb_host_destroy(host);
}

/* ── Playback ────────────────────────────────────────────────────────────── */

#define PLAYBACK "(map playback '(step count span playing?))"

static void run(QbHost* host, const char* call) {
    expect(host, call, "#t");
    qb_host_drain_sandbox(host, DT);
}

static void test_playback_waits_between_steps(void) {
    WITH_HOST(host, false) {
        expect(host,
               "(qb/sandbox-playback)",
               "((step . 0) (count . 0) (span . #f) (playing? . #f) (paused? . #f) (failed? . #f) (pass . #f)"
               " (answer . #f) (turtle 0.0 0.0 -9e+01) (truncated-trace? . #f))");
        expect(host, "(qb/sandbox-playback-set! 'delay 0.5)", "#t");
        run(host, "(qb/sandbox-run! \"(dot 1)\\n(clear)\\n(dot 2) (dot 3)\")");
        expect(host, PLAYBACK, "(1 4 (1 1 1 8) #t)");
        expect(host, "(length (qb/sandbox-turtle-ops))", "1");
        qb_host_drain_sandbox(host, 0.25);
        expect(host, "(playback 'step)", "1");
        qb_host_drain_sandbox(host, 0.25);
        expect(host, PLAYBACK, "(2 4 (2 1 2 8) #t)");
        expect(host, "(length (qb/sandbox-turtle-ops))", "0");
        qb_host_drain_sandbox(host, 1.0);              /* a slow frame catches up */
        expect(host, PLAYBACK, "(4 4 (3 9 3 16) #t)"); /* the last step gets its time too */
        qb_host_drain_sandbox(host, 0.5);
        expect(host, PLAYBACK, "(4 4 (3 9 3 16) #f)");
        expect(host, "(length (qb/sandbox-turtle-ops))", "2");

        /* The delay lasts from run to run, and shortening it takes effect at once. */
        run(host, "(qb/sandbox-run! \"(dot 1) (dot 2) (dot 3)\" #t)");
        expect(host, "(playback 'step)", "1");
        run(host, "(qb/sandbox-playback-set! 'delay 0)");
        expect(host, "(map playback '(step playing?))", "(3 #f)");
    }
}

static void test_playback_commands(void) {
    WITH_HOST(host, false) {
        expect(host, "(qb/sandbox-playback-set! 'delay 0.5)", "#t");
        /* Pausing right after asking for a run starts it paused. */
        expect(host,
               "(begin (qb/sandbox-run! \"(dot 1) (dot 2) (dot 3) (dot 4)\") (qb/sandbox-playback-set! 'pause))",
               "#t");
        qb_host_drain_sandbox(host, 5.0);
        expect(host, "(map playback '(step span playing?))", "(0 #f #f)");
        expect(host, "(qb/sandbox-turtle-ops)", "()");
        expect(host, "(begin (qb/sandbox-playback-set! 'step) (qb/sandbox-playback-set! 'step))", "#t");
        qb_host_drain_sandbox(host, 5.0);
        expect(host, "(map playback '(step playing?))", "(2 #f)");
        expect(host, "(length (qb/sandbox-turtle-ops))", "2");
        run(host, "(qb/sandbox-playback-set! 'resume)");
        expect(host, "(playback 'playing?)", "#t");

        expect(host, "(qb/sandbox-playback-set! 'stop)", "#t");
        qb_host_drain_sandbox(host, 5.0);
        expect(host, "(map playback '(step count playing?))", "(2 4 #f)");
        expect(host, "(length (qb/sandbox-turtle-ops))", "2");
        expect(host, "(begin (qb/sandbox-playback-set! 'step) (playback 'step))", "2");

        run(host, "(qb/sandbox-run! \"(dot 1) (note 60 4) (note 60 4)\" #t)");
        expect(host, "(playback 'playing?)", "#t");
        run(host, "(qb/sandbox-playback-set! 'finish)");
        expect(host, "(map playback '(step count playing?))", "(3 3 #f)");
        expect(host, "(length (qb/sandbox-turtle-ops))", "1");

        run(host, "(qb/sandbox-run! \"(dot 1) (dot 2)\")");
        expect(host, "(playback 'playing?)", "#t");
        run(host, "(qb/sandbox-reset!)");
        expect(host, PLAYBACK, "(0 0 #f #f)");

        expect_error(host, "(qb/sandbox-playback-set! 'rewind)");
        expect_error(host, "(qb/sandbox-playback-set! 'delay)");
        expect_error(host, "(qb/sandbox-playback-set! 'delay \"fast\")");
        expect_error(host, "(qb/sandbox-playback-set! 5)");
        expect_error(host, "(qb/sandbox-playback-set!)");
    }
}

static void test_playback_starts_at_a_step(void) {
    WITH_HOST(host, false) {
        /* A step right after asking for a run starts it paused at its first step, at any speed. */
        run(host, "(begin (qb/sandbox-run! \"(dot 1) (dot 2)\" #t) (qb/sandbox-playback-set! 'step))");
        expect(host, "(map playback '(step playing? paused?))", "(1 #f #t)");
        expect(host, "(length (qb/sandbox-turtle-ops))", "1");
        expect(host, "(begin (qb/sandbox-playback-set! 'step) (map playback '(step paused?)))", "(2 #t)");
        /* One more ends it. */
        expect(host, "(begin (qb/sandbox-playback-set! 'step) (map playback '(step playing? paused?)))", "(2 #f #f)");
        run(host, "(qb/sandbox-run! \"(dot 1) (dot 2)\" #t)");
        expect(host, "(map playback '(step playing? paused?))", "(2 #f #f)");

        run(host, "(begin (qb/sandbox-run! \"(+ 1 2)\" #t) (qb/sandbox-playback-set! 'step))");
        expect(host, "(map playback '(step playing? paused?))", "(0 #f #f)"); /* nothing to step through */

        /* Pausing with no delay, and then stepping, shows the drawing so far. Going on shows it all. */
        run(host, "(qb/sandbox-run! \"(note 60 1) (dot 1) (dot 2) (note 60 1)\" #t)");
        expect(host, "(length (qb/sandbox-turtle-ops))", "2");
        expect(host, "(begin (qb/sandbox-playback-set! 'step) (length (qb/sandbox-turtle-ops)))", "1");
        expect(host, "(begin (qb/sandbox-playback-set! 'resume) (length (qb/sandbox-turtle-ops)))", "2");
    }
}

static void test_playback_tells_about_the_step(void) {
    WITH_HOST(host, false) {
        run(host,
            "(begin (qb/sandbox-run! \"(repeat 2 (lambda () (forward 5) (if #f 1) (car 5)))\" #t)"
            " (qb/sandbox-playback-set! 'step))");
        expect(host, "(map playback '(pass answer failed?))", "((1 2) #f #f)");
        expect(host, "(map (lambda (n) (exact (round n))) (playback 'turtle))", "(0 -5 -90)");
        expect(host, "(begin (qb/sandbox-playback-set! 'step) (map playback '(pass answer)))", "((1 2) no)");
        expect(host,
               "(begin (qb/sandbox-playback-set! 'step) (map playback '(span answer failed?)))",
               "((1 44 1 51) #f #t)");
        run(host, "(qb/sandbox-playback-set! 'resume)");
        expect(host, "(map playback '(playing? paused? failed?))", "(#f #f #t)");
        run(host, "(qb/sandbox-run! \"1\")");
        expect(host, "(playback 'failed?)", "#f");
    }
}

static void test_sounds_hold_the_next_step(void) {
    WITH_HOST(host, false) {
        /* With no delay the whole drawing shows, while the sounds take their time. */
        run(host, "(qb/sandbox-run! \"(note 60 1) (dot 1) (drum 'kick) (dot 2) (say \\\"hello\\\") (dot 3)\")");
        expect(host, "(length (qb/sandbox-turtle-ops))", "3");
        expect(host, "(map playback '(step playing?))", "(1 #t)");
        qb_host_drain_sandbox(host, 0.75);
        expect(host, "(playback 'step)", "1");
        qb_host_drain_sandbox(host, 0.25);
        expect(host, "(playback 'step)", "3");
        qb_host_drain_sandbox(host, 0.25);
        expect(host, "(playback 'step)", "5");
        qb_host_drain_sandbox(host, 0.25);
        expect(host, "(playback 'step)", "5"); /* headless, speech still takes a while */
        qb_host_drain_sandbox(host, 1.0);
        expect(host, "(map playback '(step playing?))", "(6 #f)");
    }
}

static void test_a_long_trace_ends_all_at_once(void) {
    WITH_HOST(host, false) {
        expect(host, "(qb/sandbox-playback-set! 'delay 0.001)", "#t");
        run(host,
            "(qb/sandbox-run! \"(do ((i 0 (+ i 1))) ((= i 4096)) (pen-down)) (dot 1) (note 60 1) (note 62 1)\")");
        expect(host, "(map playback '(count truncated-trace?))", "(4096 #t)");
        expect(host, "(qb/sandbox-turtle-ops)", "()");
        qb_host_drain_sandbox(host, 10.0);
        expect(host, "(map playback '(step playing?))", "(4096 #t)"); /* the notes still take turns */
        expect(host, "(length (qb/sandbox-turtle-ops))", "1");
        for (int i = 0; i < 3; ++i)
            qb_host_drain_sandbox(host, 1.0);
        expect(host, "(playback 'playing?)", "#f");
    }
}

/* A host that really speaks, through a script that notes when it starts and ends. */
static HostPtr speaking_host_make(const char* script) {
    char path[600];
    snprintf(path, sizeof(path), "%s/voice", g_root);
    FILE* const f = fopen(path, "wb");
    SUMMA_TEST_ASSERT_NOT_NULL(f);
    if (f) {
        fprintf(f, "#!/bin/sh\n%s\n", script);
        fclose(f);
    }
    SUMMA_TEST_ASSERT(chmod(path, 0755) == 0);
    setenv("QUIETBOOK_TTS_CMD", path, 1);
    snprintf(path, sizeof(path), "%s/heard", g_root);
    unlink(path);
    setenv("QB_TEST_OUT", path, 1);

    QbHostConfig cfg = qb_host_config_default();
    cfg.data_dir     = g_root;
    char    err[256] = {};
    QbHost* host     = nullptr;
    SUMMA_TEST_ASSERT_MSG(qb_host_create(&host, &cfg, err, sizeof(err)), err);

    static const char setup[] = "(import (scheme base) (quietbook host))"
                                "(define (playback key) (cdr (assq key (qb/sandbox-playback))))";
    SUMMA_TEST_ASSERT_MSG(km_cartridge_load_cstr(host->ui_cart, setup, err, sizeof(err)), err);
    unsetenv("QUIETBOOK_TTS_CMD");
    return host;
}

static void read_heard(char* out, size_t cap) {
    char path[600];
    snprintf(path, sizeof(path), "%s/heard", g_root);
    FILE* const f                             = fopen(path, "rb");
    out[f ? fread(out, 1u, cap - 1u, f) : 0u] = '\0';
    if (f)
        fclose(f);
}

/* Drains in real time until exactly `want` has been heard and playback matches `playing`, for up to ten seconds. */
static void wait_to_hear(QbHost* host, const char* want, const char* playing) {
    char heard[512] = {};
    char now[8]     = {};
    for (int i = 0; i < 1000; ++i) {
        qb_host_drain_sandbox(host, 0.01);
        read_heard(heard, sizeof(heard));
        (void)km_cartridge_eval(host->ui_cart, "(playback 'playing?)", now, sizeof(now), nullptr, 0u);
        if (strcmp(heard, want) == 0 && strcmp(now, playing) == 0)
            return;
        nanosleep(&(const struct timespec){.tv_nsec = 10'000'000}, nullptr);
    }
    SUMMA_TEST_ASSERT_EQ_STR(want, heard);
    SUMMA_TEST_ASSERT_EQ_STR(playing, now);
}

static void test_every_say_is_heard_in_full(void) {
    HostPtr host = speaking_host_make("echo \"<$1\" >> \"$QB_TEST_OUT\"; sleep 0.1; echo \">\" >> \"$QB_TEST_OUT\"");
    expect(host, "(qb/sandbox-run! \"(repeat 4 (lambda () (say \\\"hello\\\")))\")", "#t");
    wait_to_hear(host, "<hello\n>\n<hello\n>\n<hello\n>\n<hello\n>\n", "#f");
    qb_host_destroy(host);
}

static void test_speech_can_be_cut_off(void) {
    HostPtr host = speaking_host_make("echo \"$1\" >> \"$QB_TEST_OUT\"; exec sleep 60");
    expect(host, "(qb/sandbox-run! \"(say 1) (say 2)\")", "#t");
    wait_to_hear(host, "1\n", "#t");
    qb_host_drain_sandbox(host, 12.0);
    SUMMA_TEST_ASSERT(qb_tts_speaking(host->tts));
    expect(host, "(playback 'step)", "1");
    qb_host_drain_sandbox(host, 3.0); /* too long: the next one gets its turn */
    expect(host, "(playback 'step)", "2");
    wait_to_hear(host, "1\n2\n", "#t");
    expect(host, "(qb/sandbox-playback-set! 'stop)", "#t");
    SUMMA_TEST_ASSERT(!qb_tts_speaking(host->tts));

    expect(host, "(qb/sandbox-run! \"(say 3) (say 4)\")", "#t");
    wait_to_hear(host, "1\n2\n3\n", "#t");
    expect(host, "(qb/sandbox-run! \"5\")", "#t");
    wait_to_hear(host, "1\n2\n3\n", "#f");
    SUMMA_TEST_ASSERT(!qb_tts_speaking(host->tts));

    expect(host, "(qb/sandbox-run! \"(say 6)\")", "#t");
    wait_to_hear(host, "1\n2\n3\n6\n", "#t");
    expect(host, "(qb/sandbox-reset!)", "#t");
    qb_host_drain_sandbox(host, DT);
    SUMMA_TEST_ASSERT(!qb_tts_speaking(host->tts));
    qb_host_destroy(host);
}

#define COUNTER "(define n 0) (define setups 0) (set! setups (+ setups 1)) (define (draw) (set! n (+ n 1)) (dot n))"
#define FRAME "(list (result 'draws) (map (lambda (op) (list-ref op 5)) (qb/sandbox-turtle-ops)))"

static void drain(QbHost* host, int frames) {
    for (int i = 0; i < frames; ++i)
        qb_host_drain_sandbox(host, 1.0 / 30.0);
}

static void test_draw_is_called_again_and_again(void) {
    WITH_HOST(host, false) {
        run(host, "(qb/sandbox-run! \"(define (draw size) size)\")");
        drain(host, 3);
        expect(host, "(list (result 'draws) (playback 'playing?))", "(#f #f)");

        run(host, "(qb/sandbox-run! \"" COUNTER "\" #t)");
        expect(host, "(list (result 'draws) (playback 'playing?))", "(0 #t)");
        for (int i = 1; i <= 5; ++i) {
            drain(host, 1);
            char want[32];
            snprintf(want, sizeof(want), "(%d (%d.0))", i, i); /* one dot, so the last one was cleared */
            expect(host, FRAME, want);
        }
        /* A program is one program, however often it draws. The step that shows is no news at this speed. */
        expect(host, "(map result '(seq ok?))", "(2 #t)");
        expect(host, "(map playback '(playing? paused? span))", "(#t #f #f)");

        /* 30 calls a second at any frame rate, and a slow frame does not queue more. */
        for (int i = 0; i < 60; ++i)
            qb_host_drain_sandbox(host, 1.0 / 60.0);
        expect(host, "(<= 34 (result 'draws) 36)", "#t");
        run(host, "(qb/sandbox-run! \"" COUNTER "\" #t)");
        qb_host_drain_sandbox(host, 5.0);
        expect(host, "(result 'draws)", "1");
        qb_host_drain_sandbox(host, 1.0 / 60.0);
        qb_host_drain_sandbox(host, 1.0 / 60.0);
        expect(host, "(result 'draws)", "2");

        run(host, "(qb/sandbox-playback-set! 'pause)");
        drain(host, 5);
        expect(host, "(list (result 'draws) (playback 'paused?))", "(2 #t)");
        expect(host, "(qb/sandbox-playback-set! 'resume)", "#t");
        drain(host, 1);
        expect(host, "(result 'draws)", "3");

        /* More lines can run while it goes on, and they do not start it again once it stopped. */
        run(host, "(qb/sandbox-run! \"(set! n 100) setups\")");
        expect(host, "(result 'result)", "\"1\"");
        drain(host, 1);
        expect(host, FRAME, "(1 (101.0))");
        run(host, "(qb/sandbox-playback-set! 'stop)");
        drain(host, 5);
        expect(host, FRAME, "(1 (101.0))");
        expect(host, "(playback 'playing?)", "#f");
        run(host, "(qb/sandbox-run! \"n\")");
        drain(host, 5);
        expect(host, "(list (result 'draws) (result 'result) (playback 'playing?))", "(#f \"101\" #f)");

        run(host, "(qb/sandbox-run! \"" COUNTER "\" #t)");
        drain(host, 2);
        run(host, "(qb/sandbox-reset!)");
        drain(host, 2);
        expect(host, "(list (result 'draws) (playback 'playing?) (qb/sandbox-turtle-ops))", "(#f #f ())");
    }
}

static void test_a_failing_draw_stops(void) {
    WITH_HOST(host, false) {
        run(host,
            "(qb/sandbox-run! \"(define n 0) (define (draw) (set! n (+ n 1)) (dot n) (if (= n 3) (car n)))\" #t)");
        drain(host, 10);
        expect(host, FRAME, "(3 (3.0))");
        expect(host, "(map result '(seq ok?))", "(1 #f)");
        expect(host, "(map playback '(playing? failed? span))", "(#f #t (1 66 1 73))");

        run(host, "(qb/sandbox-run! \"(define (draw) (let loop () (loop)))\" #t)");
        drain(host, 3);
        expect(
            host, "(list (result 'draws) (result 'error))", "(1 \"This program ran for too long, so I stopped it\")");
        expect(host, "(playback 'playing?)", "#f");

        run(host, "(qb/sandbox-run! \"(define (draw) (dot 1)) (car 5)\" #t)");
        drain(host, 3);
        expect(host, "(list (result 'ok?) (result 'draws))", "(#f #f)");
        /* QuietBook goes on, and so does the next program. */
        run(host, "(qb/sandbox-run! \"(+ 1 2)\")");
        expect(host, "(map result '(ok? result))", "(#t \"3\")");
    }
}

static void test_draw_drops_sounds_that_would_pile_up(void) {
    WITH_HOST(host, false) {
        run(host,
            "(qb/sandbox-run! \"(note 60 1) (define n 0) (define (draw) (set! n (+ n 1)) (note 62 1) (dot n))\" #t)");
        drain(host, 29); /* the first note goes on */
        size_t sounds = 0u;
        SUMMA_TEST_ASSERT(qb_sandbox_audio_ops(host->sandbox, &sounds)->midi_note == 60 && sounds == 1u);
        expect(host, "(result 'draws)", "29");
        drain(host, 3);
        SUMMA_TEST_ASSERT(qb_sandbox_audio_ops(host->sandbox, &sounds)->midi_note == 62 && sounds == 1u);
        SUMMA_TEST_ASSERT(host->playback.hold > 0.8);
        expect(host, "(map result '(draws truncated-audio?))", "(32 #f)");
    }
}

static void test_draw_step_by_step(void) {
    WITH_HOST(host, false) {
        expect(host, "(qb/sandbox-playback-set! 'delay 0.3)", "#t");
        run(host, "(qb/sandbox-run! \"(dot 7)\\n(define (draw)\\n  (dot 1)\\n  (dot 2))\" #t)");
        /* The setup plays first. */
        expect(host, "(cons (result 'draws) (map playback '(step count span)))", "(0 1 2 (1 1 1 8))");
        qb_host_drain_sandbox(host, 0.3);
        qb_host_drain_sandbox(host, 0.3);
        expect(host, "(cons (result 'draws) (map playback '(step count span)))", "(1 1 2 (3 3 3 10))");
        expect(host, FRAME, "(1 (1.0))");
        qb_host_drain_sandbox(host, 0.15);
        expect(host, "(cons (result 'draws) (map playback '(step count span)))", "(1 1 2 (3 3 3 10))");
        qb_host_drain_sandbox(host, 0.15);
        expect(host, FRAME, "(1 (1.0 2.0))");
        qb_host_drain_sandbox(host, 0.3);
        expect(host, FRAME, "(2 (1.0))");

        /* Next Step goes from the last step of one call to the first step of the next. */
        for (int i = 0; i < 2; ++i)
            run(host, "(qb/sandbox-playback-set! 'step)");
        expect(host, "(cons (result 'draws) (map playback '(step paused? span)))", "(3 1 #t (3 3 3 10))");
        drain(host, 9);
        expect(host, FRAME, "(3 (1.0))");
        run(host, "(begin (qb/sandbox-playback-set! 'delay 0) (qb/sandbox-playback-set! 'resume))");
        drain(host, 2);
        expect(host, "(> (result 'draws) 4)", "#t");
        run(host, "(qb/sandbox-playback-set! 'step)");
        expect(host, "(cons (> (result 'draws) 4) (map playback '(step paused? span)))", "(#t 1 #t (3 3 3 10))");

        /* A call with no steps is not worth waiting for. */
        run(host, "(begin (qb/sandbox-playback-set! 'delay 0.3) (qb/sandbox-run! \"(define (draw) 5)\" #t))");
        drain(host, 30);
        expect(host, "(>= (result 'draws) 15)", "#t");
        run(host, "(begin (qb/sandbox-playback-set! 'step) (qb/sandbox-playback-set! 'step))");
        expect(host, "(map playback '(step paused?))", "(0 #t)");
    }
}

/* A view draws a smaller screen inside of the real one, and has the pointer to match. */
static void test_a_view_is_a_small_screen(void) {
    WITH_HOST(host, false) {
        KmInputState* const in           = &host->engine.input;
        in->mouse_x                      = 200.0f;
        in->mouse_y                      = 150.0f;
        in->mouse_pressed[KM_MOUSE_LEFT] = true;
        in->keys_down['a']               = true;
        km_draw_reset(&host->engine.draw);
        expect(host, "(begin (km/clear 1 2 3 255) (qb/view-begin! 100 50 400 300 800 600 #t))", "#t");
        expect(host, "(list (km/width) (km/height) (exact (km/mouse-x)) (exact (km/mouse-y)))", "(800 600 200 200)");
        expect(host, "(list (km/mouse-pressed? 0) (km/key-down? 97))", "(#t #t)");
        expect_error(host, "(qb/view-begin! 0 0 10 10 10 10 #t)");
        expect(host, "(qb/storage-save! \"ada\" \"viewed.txt\" \"no\")", "#t"); /* a rehearsal */
        expect(host, "(qb/print-pdf! \"ada\" \"viewed.pdf\" \"no\" \"no\" #f)", "#t");
        expect(host,
               "(begin (km/clear 9 9 9 255) (km/rect 10 20 40 60 5 5 5 255) (km/push-clip 0 0 80 60)"
               "  (km/text \"hi\" 100 200 2 5 5 5 255) (km/pop-clip) (km/circle 0 0 10 5 5 5 255) (qb/view-end!))",
               "#t");
        expect(host, "(list (km/width) (km/height) (exact (km/mouse-x)) (exact (km/mouse-y)))", "(1280 800 200 150)");
        expect(
            host, "(map (lambda (name) (qb/storage-load \"ada\" name)) '(\"viewed.txt\" \"viewed.pdf\"))", "(#f #f)");

        const KmDrawList* const dl = &host->engine.draw;
        SUMMA_TEST_ASSERT(dl->cmds[0].kind == KM_CMD_CLEAR && dl->clip_depth == 0u);
        size_t clears = 0u;
        for (size_t i = 0u; i < dl->count; ++i) {
            const KmDrawCmd* const c = &dl->cmds[i];
            clears += c->kind == KM_CMD_CLEAR;
            if (c->kind == KM_CMD_RECT && c->color.r == 9)
                SUMMA_TEST_ASSERT(c->as.rect.rect.x == 100.0f && c->as.rect.rect.w == 400.0f);
            if (c->kind == KM_CMD_RECT && c->color.r == 5)
                SUMMA_TEST_ASSERT(c->as.rect.rect.x == 105.0f && c->as.rect.rect.y == 60.0f &&
                                  c->as.rect.rect.w == 20.0f && c->as.rect.rect.h == 30.0f);
            if (c->kind == KM_CMD_TEXT)
                SUMMA_TEST_ASSERT(c->as.text.x == 150.0f && c->as.text.y == 150.0f && c->as.text.scale == 1.0f &&
                                  strncmp(km_draw_cmd_text_ptr(dl, c), "hi", 2u) == 0);
            if (c->kind == KM_CMD_CIRCLE)
                SUMMA_TEST_ASSERT(c->as.circle.cx == 100.0f && c->as.circle.radius == 5.0f);
        }
        SUMMA_TEST_ASSERT(clears == 1u); /* the view's own only fills the view */

        /* A press outside does not count, and a view that is only a picture gets no input at all. */
        expect(host, "(begin (qb/view-begin! 300 50 400 300 800 600 #t) (km/mouse-pressed? 0))", "#f");
        expect(host, "(begin (qb/view-end!) (km/mouse-pressed? 0))", "#t");
        expect(host,
               "(begin (qb/view-begin! 100 50 400 300 800 600 #f) (list (km/mouse-pressed? 0) (km/key-down? 97)"
               "  (< (km/mouse-x) 0)))",
               "(#f #f #t)");
        qb_host_drain_sandbox(host, 1.0 / 60.0); /* closes one that an error left open */
        expect(host, "(list (km/width) (km/key-down? 97))", "(1280 #t)");
        expect_error(host, "(qb/view-end!)");
        expect_error(host, "(qb/view-begin! 0 0 0 10 10 10 #t)");
        expect(host, "(qb/hush!)", "#t");
    }
}

/* A program in a view cannot reach the kid's program, which waits for the view to go away. */
static void test_a_view_has_its_own_sandbox(void) {
    static const char* const open = "(qb/view-begin! 0 0 400 300 800 600 #t)";
    WITH_HOST(host, false) {
        run(host, "(qb/sandbox-run! \"(define a 1) (dot 5)\" #t)");
        run(host, "(qb/sandbox-run! \"(define n 0) (define (draw) (set! n (+ n 1)) (circle n))\")");
        drain(host, 10);
        const uint64_t draws = host->playback.draws;
        const uint64_t seq   = host->eval_seq;
        SUMMA_TEST_ASSERT(draws > 0u);

        expect(host, open, "#t");
        expect(host, "(begin (qb/sandbox-run! \"(dot 7) a\" #t) (qb/view-end!))", "#t");
        SUMMA_TEST_ASSERT(host->program_count == 0u);
        for (int i = 0; i < 5; ++i) { /* one view a frame, as in the guide */
            qb_host_drain_sandbox(host, 1.0 / 60.0);
            expect(host, open, "#t");
            expect(host, "(result 'ok?)", "#f"); /* it has no `a` */
            expect(host, "(length (qb/sandbox-turtle-ops))", "1");
            expect(host, "(qb/storage-save! \"ada\" \"viewed.txt\" \"no\")", "#t");
            expect(host, "(qb/view-end!)", "#t");
        }
        SUMMA_TEST_ASSERT(host->playback.draws == draws && host->eval_seq == seq);
        expect(host, "(result 'ok?)", "#t");
        qb_host_drain_sandbox(host, 1.0 / 60.0);
        drain(host, 10);
        SUMMA_TEST_ASSERT(host->playback.draws > draws);

        expect(host, open, "#t"); /* destroying the host closes this one, and drops its program */
        expect(host, "(qb/sandbox-run! \"(dot 7)\")", "#t");
    }
}

static void test_quit(void) {
    WITH_HOST(open, false) {
        expect(open, "(qb/request-quit!)", "#t");
        SUMMA_TEST_ASSERT(open->engine.quit_requested);
    }
    WITH_HOST(kiosk, true) {
        expect(kiosk, "(qb/request-quit!)", "#f");
        SUMMA_TEST_ASSERT(!kiosk->engine.quit_requested);
        expect(kiosk, "(qb/request-quit! #t)", "#t");
        SUMMA_TEST_ASSERT(kiosk->engine.quit_requested);
    }
}

int main(int argc, char** argv) {
    const char* const tmp = getenv("TEST_TMPDIR");
    snprintf(g_root, sizeof(g_root), "%.400s/qb_host.XXXXXX", tmp ? tmp : "/tmp");
    if (!mkdtemp(g_root)) {
        perror("mkdtemp");
        return 1;
    }
    summa_test_begin("qb_host", argc, argv);
    SUMMA_TEST_RUN(test_libraries_are_registered);
    SUMMA_TEST_RUN(test_natives_are_importable_from_libraries);
    SUMMA_TEST_RUN(test_config);
    SUMMA_TEST_RUN(test_a_view_is_a_small_screen);
    SUMMA_TEST_RUN(test_a_view_has_its_own_sandbox);
    SUMMA_TEST_RUN(test_bad_configs_fail);
    SUMMA_TEST_RUN(test_programs_wait_for_the_drain);
    SUMMA_TEST_RUN(test_programs_run_in_order);
    SUMMA_TEST_RUN(test_drawing_gates_and_reset);
    SUMMA_TEST_RUN(test_dropped_sounds_are_reported);
    SUMMA_TEST_RUN(test_kid_exit_does_not_end_the_ui);
    SUMMA_TEST_RUN(test_storage);
    SUMMA_TEST_RUN(test_usb_pack);
    SUMMA_TEST_RUN(test_input_sound_and_speech);
    SUMMA_TEST_RUN(test_sound_when_not_headless);
    SUMMA_TEST_RUN(test_playback_waits_between_steps);
    SUMMA_TEST_RUN(test_playback_commands);
    SUMMA_TEST_RUN(test_playback_starts_at_a_step);
    SUMMA_TEST_RUN(test_playback_tells_about_the_step);
    SUMMA_TEST_RUN(test_sounds_hold_the_next_step);
    SUMMA_TEST_RUN(test_a_long_trace_ends_all_at_once);
    SUMMA_TEST_RUN(test_every_say_is_heard_in_full);
    SUMMA_TEST_RUN(test_speech_can_be_cut_off);
    SUMMA_TEST_RUN(test_draw_is_called_again_and_again);
    SUMMA_TEST_RUN(test_a_failing_draw_stops);
    SUMMA_TEST_RUN(test_draw_drops_sounds_that_would_pile_up);
    SUMMA_TEST_RUN(test_draw_step_by_step);
    SUMMA_TEST_RUN(test_quit);
    return summa_test_end();
}
