#ifndef QUIETBOOK_QB_HOST_H
#define QUIETBOOK_QB_HOST_H

/*
 * quietbook/qb_host.h — everything behind the QuietBook cartridge: engine, sandbox, sound, speech, and files.
 *
 * The cartridge can import (summa color), (summa fuzzy), (summa expr), (summa pdf), (summa path), and
 * (quietbook host), and it has the km/ and simplogic/ natives. A define-library body cannot see those two, so
 * libraries import them from (quietbook komodo) and (simplogic canvas). (quietbook host) exports:
 *
 *   (qb/text-input)                                 text typed this frame
 *   (qb/config)                                     alist: headless? kiosk? littles? initial-room data-dir
 *                                                   usb-pack-dir
 *   (qb/speak! text)                                #f if there is nothing to say
 *   (qb/sfx-note! instrument midi-note seconds volume)
 *   (qb/sfx-drum! drum volume)
 *   (qb/sfx-prepare! instrument midi-note seconds)  makes a note ahead of time, so that playing it causes no pause
 *   (qb/instruments)                                a list of (group name ...), from the one list in qb_sfx.h
 *   (qb/drums)                                      a list of names, from the same place
 *   (qb/sandbox-run! source [reset-first?])         queues a program; #f if QB_HOST_MAX_PROGRAMS are waiting. With
 *                                                   reset-first?, it replaces the ones waiting.
 *   (qb/sandbox-reset!)                             queues a reset and drops waiting programs
 *   (qb/sandbox-result)                             alist about the last program: seq ok? pending? result stdout
 *                                                   stderr error truncated-draw? truncated-audio? turtle-x turtle-y
 *                                                   turtle-heading pen-down? draws (how many times its function
 *                                                   `draw` was called, or #f for a program that does not animate)
 *   (qb/sandbox-playback)                           alist about showing the last program: step (how many have been
 *                                                   released), count, span (of the last one released: start line,
 *                                                   start column, end line, end column, all from 1 with the end
 *                                                   column just past the form; or #f), playing? paused? (never both),
 *                                                   failed? (the last one released is what went wrong), pass (of the
 *                                                   innermost repeat, as (number of-how-many), or #f), answer (to the
 *                                                   question in it: yes, no, or #f), turtle (x y heading),
 *                                                   truncated-trace?
 *   (qb/sandbox-playback-set! command [value])      delay seconds: between steps, for this and later programs; 0, the
 *                                                   default, shows the whole drawing at once
 *                                                   pause, resume
 *                                                   step: releases the next step now and pauses, or after the last
 * step, ends the program; right after qb/sandbox-run!, starts it paused at its first step finish: releases every step
 * and drops the sounds still waiting stop: releases nothing more and silences the program (qb/sandbox-turtle-ops) the
 * drawing so far: list of (kind x0 y0 x1 y1 radius thickness r g b a), where kind is line, dot, or circle
 *   (qb/sandbox-logic-state)                        list of (id kind x y value)
 *   (qb/storage-save! profile filename content)     #f on failure
 *   (qb/storage-load profile filename)              #f if missing or not allowed
 *   (qb/storage-list profile)                       filenames in byte order
 *   (qb/print-pdf! profile filename title text print-after?)   #f on failure
 *   (qb/load-usb-pack)                              DRON text, or #f with no pack
 *   (qb/hush!)                                      silences every note, drum, and voice
 *   (qb/view-begin! x y w h width height live?)     until (qb/view-end!), the screen is width by height, and is drawn
 *                                                   scaled to fit that rectangle of the real one. The pointer is where
 *                                                   it is in the view; if not live?, there is no input and no sound.
 *                                                   Views do not nest. Nothing can be saved or printed from one:
 *                                                   if live?, that is a rehearsal, which returns #t and does nothing.
 *                                                   Views share a second sandbox, so in one, every (qb/sandbox-...) is
 *                                                   about that and not about the kid's program. The kid's program
 * stands still in each frame that has a view. (qb/view-end!) (qb/request-quit! [from-parent-menu?])          in kiosk
 * mode, #f and no effect unless from-parent-menu? is true
 *
 * A program runs all at once, and then its steps play back. Its sounds take turns, in order, at every speed: a note
 * holds the next step for its length, a drum for a quarter of a second, and speech until it ends or 15 seconds pass.
 *
 * If a program leaves a function `draw` with no arguments, the program is setup, and the host then calls (draw) until
 * an error, (exit), a stop, a reset, or a program that replaces it. Each call starts with an empty page and the turtle
 * back at the start, and playback then shows that call; between calls the program still counts as playing. With a
 * delay the steps of one call play before the next call. Without one there are 30 calls a second, each shown at once
 * with no span, pass, or answer, and a call's sounds are dropped while an earlier sound is still playing or waiting.
 * More programs can run in between; only one that defines `draw` starts calls that had stopped.
 *
 * Wrong argument types raise an error. Everything else that goes wrong returns #f, so it cannot stop the UI.
 */

#include <komodo/km_cartridge.h>
#include <komodo/km_engine.h>
#include <quietbook/qb_sandbox.h>
#include <quietbook/qb_sfx.h>
#include <quietbook/qb_storage.h>
#include <quietbook/qb_tts.h>
#include <simplogic/simplogic_canvas.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

enum {
    QB_HOST_MAX_PROGRAMS = 8
};

typedef struct {
    uint32_t    width, height;
    uint64_t    seed;
    bool        headless; /* no sound, speech, or printing */
    bool        kiosk;
    bool        littles;
    const char* initial_room; /* art, music, play, blocks, scheme (or code), logic, or write; null means art */
    const char* data_dir;     /* null means $QUIETBOOK_DATA_DIR_STATE, then $HOME/.local/share/quietbook */
    const char* usb_pack_dir; /* null means $QUIETBOOK_USB_PACK_DIR, then /run/quietbook-usb */
} QbHostConfig;

/* Where the last program's playback is. */
typedef struct {
    double    delay; /* seconds per step; outlives the program */
    bool      paused;
    bool      step_first; /* the waiting program starts paused at its first step */
    bool      playing;    /* paused or not */
    bool      all_shown;  /* the whole drawing, wherever `step` is */
    bool      speaking;   /* one of its utterances */
    size_t    step;       /* steps released */
    size_t    next_sound; /* index into the sandbox's audio ops */
    double    wait;       /* seconds left of the delay */
    double    hold;       /* seconds left of the last sound */
    KmVoiceId voice;      /* the last note or drum */
    bool      animating;  /* more calls to draw will come */
    bool      animated;   /* the program had a draw to call */
    uint64_t  draws;      /* calls so far */
    double    draw_wait;  /* seconds until the next call may come */
} QbPlayback;

/* What (qb/view-begin!) put aside for (qb/view-end!). */
typedef struct {
    bool         open;
    bool         used; /* since the last drain */
    bool         live;
    KmRect       rect;
    float        scale;
    uint32_t     width, height; /* of the real screen, like the next two */
    KmInputState input;
    KmDrawList   outer;
    KmDrawList   spare; /* the view's own list, kept from one use to the next */
} QbView;

/* A sandbox with its queue and its playback. */
typedef struct {
    QbSandbox* sandbox;
    char*      programs[QB_HOST_MAX_PROGRAMS]; /* waiting, oldest first */
    size_t     program_count;
    bool       reset_pending; /* happens before the first waiting program */
    uint64_t   eval_seq;      /* programs run so far */
    QbPlayback playback;
} QbRunner;

typedef struct {
    QbHostConfig            cfg; /* with every default filled in; the host owns the strings */
    KmEngine                engine;
    KmCartridge*            ui_cart;
    SimplogicCanvasContext* logic_canvas;
    QbSandbox*              sandbox;
    QbSfx*                  sfx;
    QbTts*                  tts;
    QbStorage*              storage;

    char*      programs[QB_HOST_MAX_PROGRAMS]; /* waiting, oldest first */
    size_t     program_count;
    bool       reset_pending; /* happens before the first waiting program */
    uint64_t   eval_seq;      /* programs run so far */
    QbPlayback playback;
    QbView     view;
    QbRunner   other; /* the views' own; while a view is open, the kid's is here and the fields above are the views' */
} QbHost;

/* 1280x800, seed 1, everything else off or null. */
QbHostConfig qb_host_config_default(void);

/* On failure `*out` is null and `err` says why. The caller then adds library paths and loads a cartridge
 * into `ui_cart`. */
bool qb_host_create(QbHost** out, const QbHostConfig* cfg, char* err, size_t err_cap);
void qb_host_destroy(QbHost* host);

/* For the kid's program, or for the one in the views if there was a view since the last call:
 * runs a queued reset and at most one queued program or call to its `draw`, moves playback on by `dt` seconds, and
 * collects finished speech. Call once per frame, only after km_cartridge_step has returned. */
void qb_host_drain_sandbox(QbHost* host, double dt);
/* The same thing, named for tests. */
void qb_host_drain_now_for_test(QbHost* host, double dt);

#endif /* QUIETBOOK_QB_HOST_H */
