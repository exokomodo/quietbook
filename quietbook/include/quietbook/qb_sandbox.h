#ifndef QUIETBOOK_QB_SANDBOX_H
#define QUIETBOOK_QB_SANDBOX_H

/*
 * quietbook/qb_sandbox.h — runs kid-written R7RS Scheme in its own interpreter, apart from the UI's.
 *
 * Programs draw, play, and build circuits by filling the buffers below; nothing is shown or played here.
 * They cannot reach files, the environment, stdin, or Komodo, and one that runs too long is stopped.
 *
 * The turtle starts at (0, 0) facing up. Coordinates are screen-like: x grows right, y grows down, and a
 * heading of 0 degrees points right, so up is -90 and (turn-right 90) turns clockwise.
 *
 * Never call these functions from a native of another cartridge: only between frames, from the main loop.
 */

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

enum {
    QB_SANDBOX_MAX_DRAW_OPS  = 4096,
    QB_SANDBOX_MAX_AUDIO_OPS = 64,
    QB_SANDBOX_MAX_LOGIC_OPS = 256, /* circuit changes and ticks per eval; reading is free */
    QB_SANDBOX_MAX_STEPS     = 4096,
};

typedef enum {
    QB_TURTLE_LINE = 0, /* from (x0, y0) to (x1, y1) */
    QB_TURTLE_DOT,      /* filled, centered on (x0, y0) */
    QB_TURTLE_CIRCLE,   /* outline, centered on (x0, y0) */
} QbTurtleOpKind;

typedef struct {
    QbTurtleOpKind kind;
    float          x0, y0, x1, y1;
    float          radius;
    float          thickness;
    uint8_t        r, g, b, a;
} QbTurtleOp;

typedef enum {
    QB_SANDBOX_AUDIO_NOTE = 0, /* name (instrument), midi_note, duration_sec, volume */
    QB_SANDBOX_AUDIO_DRUM,     /* name (drum), volume */
    QB_SANDBOX_AUDIO_SAY,      /* text */
} QbSandboxAudioKind;

typedef struct {
    QbSandboxAudioKind kind;
    char               name[32];
    int                midi_note;
    double             duration_sec; /* one beat lasts one second */
    float              volume;
    char               text[256];
} QbSandboxAudioOp;

typedef struct {
    int32_t id;
    char    kind[16];
    float   x, y;
    bool    value;
} QbSandboxGateSnapshot;

/* Whether the question in an if, cond, when, or unless came out true. For a cond, that is any question but else. */
typedef enum {
    QB_SANDBOX_ANSWER_NONE = 0, /* not a question, or the program ended before there was an answer */
    QB_SANDBOX_ANSWER_YES,
    QB_SANDBOX_ANSWER_NO,
} QbSandboxAnswer;

typedef struct {
    double x, y;
    double heading_deg;
} QbTurtlePose;

/* One thing the last program, or the last call to its `draw`, did: a call to one of the natives below, a define, a
 * set!, or an if, cond, case, when, or unless. A form that runs many times makes a step each time. If the program
 * failed, the last step is the form that failed.
 *
 * The ranges count what the program has made so far, from start up to but not including end. They are empty for a
 * step that made nothing. */
typedef struct {
    bool     has_span;               /* false if no form in this program led here */
    uint32_t start_line, end_line;   /* from 1 */
    uint32_t start_col, end_col;     /* from 1, in characters; the end column is just past the last one */
    size_t   draw_start, draw_end;   /* drawings from earlier programs count too, and (clear) takes nothing away */
    size_t   audio_start, audio_end; /* these index qb_sandbox_audio_ops */
    size_t   logic_start, logic_end;
    uint32_t pass, passes; /* of the innermost repeat, from 1; both 0 outside of one */

    QbSandboxAnswer answer;
    QbTurtlePose    turtle; /* after the step */
} QbSandboxStep;

typedef struct {
    bool ok;
    bool truncated_draw;
    bool truncated_audio;
    bool truncated_trace; /* there were more than QB_SANDBOX_MAX_STEPS steps; the rest, but for one that failed,
                           * are not listed */
    char   result[2048];
    char   stdout_text[4096];
    char   stderr_text[2048];
    char   error_text[1024];
    double turtle_x;
    double turtle_y;
    double turtle_heading_deg;
    bool   pen_down;
} QbSandboxStatus;

typedef struct QbSandbox QbSandbox;

/* Programs that ask for random numbers get the same ones, in the same order, after each create with this seed. */
bool qb_sandbox_create(QbSandbox** out, uint64_t seed);
void qb_sandbox_destroy(QbSandbox* sb);

/* Forgets every definition, drawing, sound, and gate, and puts the turtle back at the start. Random numbers go on from
 * where they were, so that a program can surprise a kid who runs it again. */
bool qb_sandbox_reset(QbSandbox* sb);

/* Runs every form in `source` and returns status->ok. Definitions, the drawing, and gates stay for the next
 * call, so programs can grow line by line; call qb_sandbox_reset first for a fresh run. */
bool qb_sandbox_eval(QbSandbox* sb, const char* source, bool clear_audio_first);

/* Whether there is a function `draw` with no arguments to call. (exit) takes that chance away until the next eval. */
bool qb_sandbox_has_draw(const QbSandbox* sb);
/* Whether the last program defined `draw`, rather than one before it. */
bool qb_sandbox_defined_draw(const QbSandbox* sb);
/* Calls (draw) with an empty page and the turtle back at the start, and returns status->ok. The steps, drawing,
 * sounds, and errors are then those of this call, and stdout_text is what the last program printed and then what the
 * call did. With `mute`, the call's sounds are dropped and the ones from before stay. */
bool qb_sandbox_call_draw(QbSandbox* sb, bool mute);

/* Eval, reset, and clear change what these return, so ask again after each. */
const QbSandboxStatus* qb_sandbox_status(const QbSandbox* sb);
const QbTurtleOp*      qb_sandbox_turtle_ops(const QbSandbox* sb, size_t* out_count);
/* The drawing as it was after this many steps of the last program. 0 means before it began. */
const QbTurtleOp* qb_sandbox_turtle_ops_at(const QbSandbox* sb, size_t steps, size_t* out_count);
/* Where the turtle was after that many steps. */
QbTurtlePose qb_sandbox_turtle_at(const QbSandbox* sb, size_t steps);
/* The last program's steps, in the order they happened. */
const QbSandboxStep*         qb_sandbox_steps(const QbSandbox* sb, size_t* out_count);
const QbSandboxAudioOp*      qb_sandbox_audio_ops(const QbSandbox* sb, size_t* out_count);
void                         qb_sandbox_clear_audio_ops(QbSandbox* sb);
const QbSandboxGateSnapshot* qb_sandbox_logic_gates(const QbSandbox* sb, size_t* out_count);

/* The names that kid programs can call besides standard Scheme, counted from 0; null after the last one.
 * Each needs an entry in (quietbook function-catalog). */
const char* qb_sandbox_native_name(size_t index);

#endif /* QUIETBOOK_QB_SANDBOX_H */
