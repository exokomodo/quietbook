#define _POSIX_C_SOURCE 200809L
#include <inttypes.h>
#include <komodo/km_cartridge.h>
#include <komodo/km_engine.h>
#include <math.h>
#include <quietbook/qb_sandbox.h>
#include <simplogic/simplogic_kernel.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <summa/color/color.h>
#include <summa/scheme/scheme.h>

static constexpr uint64_t MAX_STEPS =
    3'000'000u; /* evaluator events per eval; at most about a second in a release build */
static constexpr size_t MAX_NATIVES = 40u;
static constexpr size_t MAX_GATES   = 128u;     /* the kernel's own limit */
static constexpr double MAX_MOVE    = 2000.0;   /* per command, and the largest radius */
static constexpr double MAX_COORD   = 100000.0; /* keeps every coordinate exact enough for a float */
static constexpr double HEADING_UP  = -90.0;
static constexpr float  PEN_WIDTH   = 3.0f;
static constexpr float  VOLUME      = 0.7f;
static constexpr double PI          = 3.14159265358979323846;

typedef struct {
    const char* name;
    uint8_t     r, g, b;
} NamedColor;

/* Calm versions; every other name goes to summa_color_parse. */
static const NamedColor COLORS[] = {
    {"teal", 47, 128, 128},
    {"terracotta", 196, 106, 78},
    {"plum", 126, 78, 126},
    {"ochre", 201, 148, 58},
    {"sage", 138, 160, 128},
    {"sky", 116, 168, 204},
    {"ink", 45, 48, 56},
    {"coral", 226, 125, 106},
    {"gold", 214, 172, 76},
    {"indigo", 76, 84, 146},
    {"rose", 204, 122, 140},
    {"olive", 122, 128, 70},
    {"paper", 247, 242, 230},
};
static constexpr SummaColorRgba8 INK = {.r = 45u, .g = 48u, .b = 56u, .a = 255u};

typedef struct KidNative KidNative;

typedef struct {
    QbSandbox*       sb;
    const KidNative* def;
} NativeSlot;

struct QbSandbox {
    KmEngine               engine;
    KmCartridge*           cart;
    SummaSchemeEnvironment env; /* the cartridge's global environment; the cartridge owns it */
    SimplogicKernelState*  gates;
    NativeSlot             slots[MAX_NATIVES];

    SummaColorRgba8       pen;
    size_t                draw_count;
    size_t                audio_count;
    size_t                gate_count;
    size_t                logic_ops; /* this eval */
    uint64_t              steps;     /* this eval */
    int64_t               ticks;     /* since the last gate-reset! */
    QbSandboxStatus       status;
    QbTurtleOp            draw[QB_SANDBOX_MAX_DRAW_OPS];
    QbSandboxAudioOp      audio[QB_SANDBOX_MAX_AUDIO_OPS];
    QbSandboxGateSnapshot snapshots[MAX_GATES];
};

/* ── Arguments ───────────────────────────────────────────────────────────── */

typedef struct {
    QbSandbox*         sb;
    size_t             argc;
    const KmHostValue* argv;
    KmHostValue*       out;
    char*              err;
    size_t             err_cap;
} Call;

/* Returning false without calling fail() shows the native's usage line instead. */
typedef bool (*KidFn)(const Call* c);

struct KidNative {
    const char* name;
    KidFn       fn;
    size_t      min_args, max_args;
    const char* usage;
};

[[gnu::format(printf, 2, 3)]] static bool fail(const Call* c, const char* fmt, ...) {
    va_list args;
    va_start(args, fmt);
    vsnprintf(c->err, c->err_cap, fmt, args);
    va_end(args);
    return false;
}

static double clamp(double v, double lo, double hi) {
    return v < lo ? lo : v > hi ? hi : v;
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

/* Strings and symbols both arrive as KM_HOST_STRING. */
static const char* text_of(const KmHostValue* v) {
    return v->kind == KM_HOST_STRING ? v->as.string : nullptr;
}

/* A number that names no gate becomes -1, which the kernel turns down. */
static bool gate_id(const KmHostValue* v, int32_t* out) {
    double n = 0.0;
    if (!number(v, &n))
        return false;
    *out = n >= 0.0 && n < (double)MAX_GATES && floor(n) == n ? (int32_t)n : -1;
    return true;
}

/* ── Turtle ──────────────────────────────────────────────────────────────── */

static void draw(QbSandbox* sb, QbTurtleOpKind kind, double x1, double y1, double radius) {
    if (sb->draw_count == QB_SANDBOX_MAX_DRAW_OPS) {
        sb->status.truncated_draw = true;
        return;
    }
    sb->draw[sb->draw_count++] = (QbTurtleOp){
        .kind      = kind,
        .x0        = (float)sb->status.turtle_x,
        .y0        = (float)sb->status.turtle_y,
        .x1        = (float)x1,
        .y1        = (float)y1,
        .radius    = (float)radius,
        .thickness = PEN_WIDTH,
        .r         = sb->pen.r,
        .g         = sb->pen.g,
        .b         = sb->pen.b,
        .a         = sb->pen.a,
    };
}

static void move_to(QbSandbox* sb, double x, double y) {
    const double to_x = clamp(x, -MAX_COORD, MAX_COORD);
    const double to_y = clamp(y, -MAX_COORD, MAX_COORD);
    if (sb->status.pen_down)
        draw(sb, QB_TURTLE_LINE, to_x, to_y, 0.0);
    sb->status.turtle_x = to_x;
    sb->status.turtle_y = to_y;
}

static bool walk(QbSandbox* sb, const KmHostValue* arg, double sign) {
    double n = 0.0;
    if (!number(arg, &n))
        return false;
    const double dist    = sign * clamp(n, -MAX_MOVE, MAX_MOVE);
    const double heading = sb->status.turtle_heading_deg * PI / 180.0;
    move_to(sb, sb->status.turtle_x + dist * cos(heading), sb->status.turtle_y + dist * sin(heading));
    return true;
}

static bool turn(QbSandbox* sb, const KmHostValue* arg, double sign) {
    double deg = 0.0;
    if (!number(arg, &deg))
        return false;
    sb->status.turtle_heading_deg = remainder(sb->status.turtle_heading_deg + sign * remainder(deg, 360.0), 360.0);
    return true;
}

static bool kid_forward(const Call* c) {
    return walk(c->sb, &c->argv[0], 1.0);
}

static bool kid_backward(const Call* c) {
    return walk(c->sb, &c->argv[0], -1.0);
}

static bool kid_right(const Call* c) {
    return turn(c->sb, &c->argv[0], 1.0);
}

static bool kid_left(const Call* c) {
    return turn(c->sb, &c->argv[0], -1.0);
}

static bool kid_pen_up(const Call* c) {
    c->sb->status.pen_down = false;
    return true;
}

static bool kid_pen_down(const Call* c) {
    c->sb->status.pen_down = true;
    return true;
}

static bool kid_home(const Call* c) {
    move_to(c->sb, 0.0, 0.0);
    c->sb->status.turtle_heading_deg = HEADING_UP;
    return true;
}

static bool kid_goto(const Call* c) {
    double x = 0.0;
    double y = 0.0;
    if (!number(&c->argv[0], &x) || !number(&c->argv[1], &y))
        return false;
    move_to(c->sb, x, y);
    return true;
}

static bool stamp(const Call* c, QbTurtleOpKind kind) {
    double r = 0.0;
    if (!number(&c->argv[0], &r))
        return false;
    draw(c->sb, kind, c->sb->status.turtle_x, c->sb->status.turtle_y, clamp(r, 0.0, MAX_MOVE));
    return true;
}

static bool kid_dot(const Call* c) {
    return stamp(c, QB_TURTLE_DOT);
}

static bool kid_circle(const Call* c) {
    return stamp(c, QB_TURTLE_CIRCLE);
}

static bool kid_clear(const Call* c) {
    c->sb->draw_count            = 0u;
    c->sb->status.truncated_draw = false;
    return true;
}

static bool kid_color(const Call* c) {
    const char* const name = text_of(&c->argv[0]);
    if (c->argc == 1u && name) {
        for (size_t i = 0u; i < sizeof(COLORS) / sizeof(COLORS[0]); ++i) {
            if (strcasecmp(name, COLORS[i].name) == 0) {
                c->sb->pen = (SummaColorRgba8){.r = COLORS[i].r, .g = COLORS[i].g, .b = COLORS[i].b, .a = 255u};
                return true;
            }
        }
        SummaColorRgba parsed = {};
        if (summa_color_parse(name, strlen(name), &parsed) != SUMMA_COLOR_OK)
            return fail(c, "I don't know the color %.60s. Try teal, coral, gold, or \"#ff8800\"", name);
        c->sb->pen = summa_color_to_rgba8(parsed);
        return true;
    }
    const bool         is_list = c->argc == 1u && c->argv[0].kind == KM_HOST_LIST;
    const KmHostValue* rgb     = is_list ? c->argv[0].as.list.items : c->argv;
    const size_t       count   = is_list ? c->argv[0].as.list.count : c->argc;
    double             v[3]    = {};
    if (count != 3u || !number(&rgb[0], &v[0]) || !number(&rgb[1], &v[1]) || !number(&rgb[2], &v[2]))
        return false;
    c->sb->pen = (SummaColorRgba8){.r = (uint8_t)clamp(v[0], 0.0, 255.0),
                                   .g = (uint8_t)clamp(v[1], 0.0, 255.0),
                                   .b = (uint8_t)clamp(v[2], 0.0, 255.0),
                                   .a = 255u};
    return true;
}

/* ── Music and speech ────────────────────────────────────────────────────── */

static void queue_audio(QbSandbox* sb, const QbSandboxAudioOp* op) {
    if (sb->audio_count == QB_SANDBOX_MAX_AUDIO_OPS)
        sb->status.truncated_audio = true;
    else
        sb->audio[sb->audio_count++] = *op;
}

/* Reads names such as c4 (middle C, 60), D#4, and bb3. */
static bool parse_pitch(const char* name, double* out) {
    static const int  semitones[] = {9, 11, 0, 2, 4, 5, 7}; /* a to g */
    static const char letters[]   = "abcdefg";
    const char* const letter      = name[0] ? strchr(letters, name[0] | 0x20) : nullptr;
    if (!letter)
        return false;
    const char* rest = name + 1;
    int         note = semitones[letter - letters];
    if (*rest == '#' || *rest == 'b')
        note += *rest++ == '#' ? 1 : -1;
    if (*rest < '0' || *rest > '9' || rest[1] != '\0')
        return false;
    *out = note + 12 * (*rest - '0' + 1);
    return true;
}

static bool kid_note(const Call* c) {
    const char* const name  = text_of(&c->argv[0]);
    double            pitch = 0.0;
    double            beats = 0.5;
    if (!(name ? parse_pitch(name, &pitch) : number(&c->argv[0], &pitch)))
        return false;
    if (c->argc > 1u && !number(&c->argv[1], &beats))
        return false;
    queue_audio(c->sb,
                &(const QbSandboxAudioOp){.kind         = QB_SANDBOX_AUDIO_NOTE,
                                          .name         = "marimba",
                                          .midi_note    = (int)clamp(pitch, 0.0, 127.0),
                                          .duration_sec = clamp(beats, 0.05, 4.0),
                                          .volume       = VOLUME});
    return true;
}

static bool kid_drum(const Call* c) {
    static const char* const drums[] = {"kick", "snare", "hihat", "bongo", "woodblock", "chime"};
    const char* const        name    = text_of(&c->argv[0]);
    for (size_t i = 0u; name && i < sizeof(drums) / sizeof(drums[0]); ++i) {
        if (strcasecmp(name, drums[i]) == 0) {
            QbSandboxAudioOp op = {.kind = QB_SANDBOX_AUDIO_DRUM, .volume = VOLUME};
            snprintf(op.name, sizeof(op.name), "%s", drums[i]);
            queue_audio(c->sb, &op);
            return true;
        }
    }
    return fail(c, "The drums are kick, snare, hihat, bongo, woodblock, and chime. Try it like this: (drum 'kick)");
}

static bool kid_say(const Call* c) {
    const KmHostValue* const v    = &c->argv[0];
    const char* const        text = text_of(v);
    QbSandboxAudioOp         op   = {.kind = QB_SANDBOX_AUDIO_SAY, .volume = VOLUME};
    if (text) {
        size_t len = strlen(text);
        if (len >= sizeof(op.text)) {
            len = sizeof(op.text) - 1u;
            while (len > 0u && ((unsigned char)text[len] & 0xc0u) == 0x80u) /* do not split a character */
                --len;
        }
        memcpy(op.text, text, len);
    } else if (v->kind == KM_HOST_INT) {
        snprintf(op.text, sizeof(op.text), "%" PRId64, v->as.integer);
    } else if (v->kind == KM_HOST_FLOAT) {
        snprintf(op.text, sizeof(op.text), "%g", v->as.floating);
    } else {
        return false;
    }
    queue_audio(c->sb, &op);
    return true;
}

/* ── Logic gates ─────────────────────────────────────────────────────────── */

static bool reset_gates(QbSandbox* sb) {
    const KmAppKernelVTable* const vt    = simplogic_kernel_vtable();
    SimplogicKernelState* const    fresh = vt->create(nullptr, nullptr);
    if (!fresh)
        return false;
    /* A new kernel holds an example half adder; loading an empty circuit is the only public way to remove it. */
    if (!vt->deserialize_dron(fresh, "{:version 1 :gates []}", nullptr, 0u) ||
        simplogic_kernel_gate_count(fresh) != 0u) {
        vt->destroy(fresh);
        return false;
    }
    vt->destroy(sb->gates);
    sb->gates      = fresh;
    sb->gate_count = 0u;
    sb->ticks      = 0;
    return true;
}

/* Counts one circuit change against this program's budget. */
static bool spend_logic_op(const Call* c) {
    return ++c->sb->logic_ops <= QB_SANDBOX_MAX_LOGIC_OPS ||
           fail(c,
                "That is a lot of gate work! One program can change or tick gates %d times",
                QB_SANDBOX_MAX_LOGIC_OPS);
}

static bool kid_gate_reset(const Call* c) {
    return spend_logic_op(c) && (reset_gates(c->sb) || fail(c, "There is not enough memory for gates"));
}

static bool kid_gate_add(const Call* c) {
    /* Checked here because the kernel turns any unknown kind into AND. */
    static const struct {
        const char* name;
        const char* kind;
    } kinds[] = {
        {"INPUT", "INPUT"},
        {"IN", "INPUT"},
        {"CLOCK", "CLOCK"},
        {"CLK", "CLOCK"},
        {"AND", "AND"},
        {"OR", "OR"},
        {"NOT", "NOT"},
        {"XOR", "XOR"},
        {"NAND", "NAND"},
        {"LED", "LED"},
        {"DFF", "DFF"},
        {"OUTPUT", "LED"},
        {"OUT", "LED"},
    };
    const char* const name = text_of(&c->argv[0]);
    double            x    = 0.0;
    double            y    = 0.0;
    if (!name || !number(&c->argv[1], &x) || !number(&c->argv[2], &y))
        return false;
    const char* kind = nullptr;
    for (size_t i = 0u; !kind && i < sizeof(kinds) / sizeof(kinds[0]); ++i) {
        if (strcasecmp(name, kinds[i].name) == 0)
            kind = kinds[i].kind;
    }
    if (!kind)
        return fail(c, "There is no %.40s gate. Try INPUT, CLOCK, AND, OR, NOT, XOR, NAND, DFF, or LED", name);
    if (!spend_logic_op(c))
        return false;

    QbSandbox* const sb = c->sb;
    const float      gx = (float)clamp(x, -MAX_COORD, MAX_COORD);
    const float      gy = (float)clamp(y, -MAX_COORD, MAX_COORD);
    const int32_t    id = sb->gate_count < MAX_GATES ? simplogic_kernel_add_gate(sb->gates, kind, gx, gy) : -1;
    if (id < 0)
        return fail(c, "The board is full: it holds %zu gates. Use (gate-reset!) to empty it", MAX_GATES);
    QbSandboxGateSnapshot* const snap = &sb->snapshots[sb->gate_count++];
    *snap                             = (QbSandboxGateSnapshot){.id = id, .x = gx, .y = gy};
    snprintf(snap->kind, sizeof(snap->kind), "%s", kind);
    *c->out = km_host_int(id);
    return true;
}

static bool kid_gate_wire(const Call* c) {
    int32_t from = -1;
    int32_t to   = -1;
    double  slot = 0.0;
    if (!gate_id(&c->argv[0], &from) || !gate_id(&c->argv[1], &to) || !number(&c->argv[2], &slot))
        return false;
    if (!spend_logic_op(c))
        return false;
    *c->out = km_host_bool((slot == 0.0 || slot == 1.0) &&
                           simplogic_kernel_connect(c->sb->gates, from, to, slot == 1.0 ? 1u : 0u));
    return true;
}

static bool kid_gate_set(const Call* c) {
    int32_t id = -1;
    double  n  = 0.0;
    if (!gate_id(&c->argv[0], &id) || !(c->argv[1].kind == KM_HOST_BOOL || number(&c->argv[1], &n)))
        return false;
    if (!spend_logic_op(c))
        return false;
    const bool on = c->argv[1].kind == KM_HOST_BOOL ? c->argv[1].as.boolean : n != 0.0;
    *c->out       = km_host_bool(simplogic_kernel_set_input(c->sb->gates, id, on));
    return true;
}

static bool kid_gate_tick(const Call* c) {
    double n = 1.0;
    if (c->argc > 0u && !number(&c->argv[0], &n))
        return false;
    if (!spend_logic_op(c))
        return false;
    const int count = (int)clamp(n, 1.0, 64.0);
    for (int i = 0; i < count; ++i)
        simplogic_kernel_step(c->sb->gates);
    c->sb->ticks += count;
    *c->out = km_host_int(c->sb->ticks);
    return true;
}

static bool kid_gate_out(const Call* c) {
    int32_t id = -1;
    if (!gate_id(&c->argv[0], &id))
        return false;
    *c->out = km_host_bool(simplogic_kernel_gate_output(c->sb->gates, id));
    return true;
}

static bool kid_gate_count(const Call* c) {
    *c->out = km_host_int((int64_t)simplogic_kernel_gate_count(c->sb->gates));
    return true;
}

/* ── The kid's interpreter ───────────────────────────────────────────────── */

static const KidNative NATIVES[] = {
    /* The canonical turtle names, then their aliases. An alias shows the canonical usage. */
    {"forward", kid_forward, 1u, 1u, "(forward 50)"},
    {"backward", kid_backward, 1u, 1u, "(backward 50)"},
    {"turn-left", kid_left, 1u, 1u, "(turn-left 90)"},
    {"turn-right", kid_right, 1u, 1u, "(turn-right 90)"},
    {"pen-up", kid_pen_up, 0u, 0u, "(pen-up)"},
    {"pen-down", kid_pen_down, 0u, 0u, "(pen-down)"},
    {"fd", kid_forward, 1u, 1u, "(forward 50)"},
    {"bk", kid_backward, 1u, 1u, "(backward 50)"},
    {"lt", kid_left, 1u, 1u, "(turn-left 90)"},
    {"left", kid_left, 1u, 1u, "(turn-left 90)"},
    {"rt", kid_right, 1u, 1u, "(turn-right 90)"},
    {"right", kid_right, 1u, 1u, "(turn-right 90)"},
    {"pu", kid_pen_up, 0u, 0u, "(pen-up)"},
    {"pd", kid_pen_down, 0u, 0u, "(pen-down)"},
    {"color", kid_color, 1u, 3u, "(color \"teal\") or (color 255 136 0)"},
    {"home", kid_home, 0u, 0u, "(home)"},
    {"goto", kid_goto, 2u, 2u, "(goto 30 40)"},
    {"dot", kid_dot, 1u, 1u, "(dot 5)"},
    {"circle", kid_circle, 1u, 1u, "(circle 20)"},
    {"clear", kid_clear, 0u, 0u, "(clear)"},
    {"note", kid_note, 1u, 2u, "(note 'c4) or (note 60 1)"},
    {"drum", kid_drum, 1u, 1u, "(drum 'kick)"},
    {"say", kid_say, 1u, 1u, "(say \"hello\")"},
    {"gate-reset!", kid_gate_reset, 0u, 0u, "(gate-reset!)"},
    {"gate-add", kid_gate_add, 3u, 3u, "(gate-add \"AND\" 100 50)"},
    {"gate-wire", kid_gate_wire, 3u, 3u, "(gate-wire 0 2 1)"},
    {"gate-set", kid_gate_set, 2u, 2u, "(gate-set 0 #t)"},
    {"gate-tick", kid_gate_tick, 0u, 1u, "(gate-tick) or (gate-tick 4)"},
    {"gate-out", kid_gate_out, 1u, 1u, "(gate-out 2)"},
    {"gate-count", kid_gate_count, 0u, 0u, "(gate-count)"},
};
static constexpr size_t NATIVE_COUNT = sizeof(NATIVES) / sizeof(NATIVES[0]);
static_assert(NATIVE_COUNT <= MAX_NATIVES);

/* `import` does nothing because every standard name is already there, and a real one would bring back the
 * procedures in BLOCKED. Closing the input port keeps (read-line) from waiting on the computer's stdin. */
static const char PRELUDE[] =
    "(define (repeat n thunk)"
    "  (let loop ((i 0))"
    "    (if (and (< i n) (< i 512))"
    "        (begin (thunk) (loop (+ i 1)))"
    "        (cond ((> n 512) \"That is a lot! I repeated it 512 times, which is the most I can do.\")"
    "              ((< n 0) \"I can't repeat something less than 0 times, so I did nothing.\")))))"
    "(define-syntax import (syntax-rules () ((_ . sets) (if #f #f))))"
    "(define-syntax include (syntax-rules () ((_ . files) (load))))"
    "(define-syntax include-ci (syntax-rules () ((_ . files) (load))))"
    "(define-syntax define-library (syntax-rules () ((_ . body) (load))))"
    "(close-port (current-input-port))";

/* Everything here reaches outside the sandbox or can recover something that does. The km/ natives go too. */
static const char* const BLOCKED[] = {
    "%sandbox-env",
    "call-with-input-file",
    "call-with-output-file",
    "command-line",
    "delete-file",
    "environment",
    "file-exists?",
    "get-environment-variable",
    "get-environment-variables",
    "load",
    "null-environment",
    "open-binary-input-file",
    "open-binary-output-file",
    "open-input-file",
    "open-output-file",
    "scheme-report-environment",
    "with-input-from-file",
    "with-output-to-file",
};

static bool
call_native(size_t argc, const KmHostValue* argv, KmHostValue* out, char* err_buf, size_t err_cap, void* userdata) {
    const NativeSlot* const slot = userdata;
    const KidNative* const  def  = slot->def;
    const Call call = {.sb = slot->sb, .argc = argc, .argv = argv, .out = out, .err = err_buf, .err_cap = err_cap};
    if (argc >= def->min_args && argc <= def->max_args && def->fn(&call))
        return true;
    return err_buf[0] != '\0' ? false : fail(&call, "Try it like this: %s", def->usage);
}

static bool call_blocked([[maybe_unused]] size_t             argc,
                         [[maybe_unused]] const KmHostValue* argv,
                         [[maybe_unused]] KmHostValue*       out,
                         char*                               err_buf,
                         size_t                              err_cap,
                         [[maybe_unused]] void*              userdata) {
    snprintf(err_buf, err_cap, "Programs here can't use files or the rest of the computer");
    return false;
}

/* KmCartridge hides its environment, but any procedure made at the top level points to it. */
static bool take_env(size_t                        argc,
                     const KmHostValue*            argv,
                     [[maybe_unused]] KmHostValue* out,
                     [[maybe_unused]] char*        err_buf,
                     [[maybe_unused]] size_t       err_cap,
                     void*                         userdata) {
    if (argc != 1u || argv[0].kind != KM_HOST_PROC)
        return false;
    const SummaSchemeValue* const proc = argv[0].as.proc;
    if (proc->type != SummaSchemeProcedureType)
        return false;
    SummaSchemeEnvironment env = proc->value.procedure->closure;
    while (env && env->parent)
        env = env->parent;
    *(SummaSchemeEnvironment*)userdata = env;
    return env != nullptr;
}

/* Replaces the interpreter with a new one; on failure the old one stays. */
static bool reset_cart(QbSandbox* sb) {
    KmCartridge* const cart = km_cartridge_create(&sb->engine);
    if (!cart)
        return false;
    bool ok = true;
    for (size_t i = 0u; ok && i < NATIVE_COUNT; ++i) {
        sb->slots[i] = (NativeSlot){.sb = sb, .def = &NATIVES[i]};
        ok           = km_cartridge_define_native(cart, NATIVES[i].name, call_native, &sb->slots[i]);
    }
    SummaSchemeEnvironment env      = nullptr;
    char                   err[256] = {};
    ok                              = ok && km_cartridge_define_native(cart, "%sandbox-env", take_env, &env);
    ok                              = ok && km_cartridge_load_cstr(cart, PRELUDE, err, sizeof(err));
    ok = ok && km_cartridge_load_cstr(cart, "(%sandbox-env (lambda () 0))", err, sizeof(err));
    ok = ok && env;
    for (size_t i = 0u; ok && i < sizeof(BLOCKED) / sizeof(BLOCKED[0]); ++i)
        ok = km_cartridge_define_native(cart, BLOCKED[i], call_blocked, nullptr);
    /* Redefining a name keeps its place, so this visits each binding once. */
    for (size_t i = 0u; ok && i < env->bindings.length; ++i) {
        const char* const name = env->bindings.value[i].name->value;
        if (strncmp(name, "km/", 3u) == 0)
            ok = km_cartridge_define_native(cart, name, call_blocked, nullptr);
    }
    if (!ok) {
        if (err[0] != '\0')
            fprintf(stderr, "qb_sandbox: %s\n", err);
        km_cartridge_destroy(cart);
        return false;
    }
    km_cartridge_destroy(sb->cart);
    sb->cart = cart;
    sb->env  = env;
    return true;
}

/* ── Public API ──────────────────────────────────────────────────────────── */

const char* qb_sandbox_native_name(size_t index) {
    return index < NATIVE_COUNT ? NATIVES[index].name : nullptr;
}

bool qb_sandbox_create(QbSandbox** out) {
    if (!out)
        return false;
    *out                = nullptr;
    QbSandbox* const sb = calloc(1u, sizeof(*sb));
    if (!sb)
        return false;
    if (!km_engine_init(&sb->engine, 640u, 480u, 1u)) {
        free(sb);
        return false;
    }
    if (!qb_sandbox_reset(sb)) {
        qb_sandbox_destroy(sb);
        return false;
    }
    *out = sb;
    return true;
}

void qb_sandbox_destroy(QbSandbox* sb) {
    if (!sb)
        return;
    km_cartridge_destroy(sb->cart);
    simplogic_kernel_vtable()->destroy(sb->gates);
    km_engine_free(&sb->engine);
    free(sb);
}

bool qb_sandbox_reset(QbSandbox* sb) {
    if (!sb || !reset_cart(sb) || !reset_gates(sb))
        return false;
    sb->pen         = INK;
    sb->draw_count  = 0u;
    sb->audio_count = 0u;
    sb->status      = (QbSandboxStatus){.ok = true, .turtle_heading_deg = HEADING_UP, .pen_down = true};
    return true;
}

static void
count_step(SummaSchemeDebugContext* dbg, [[maybe_unused]] const SummaSchemeDebugEvent* event, void* userdata) {
    QbSandbox* const sb = userdata;
    if (++sb->steps > MAX_STEPS)
        summa_scheme_debug_request_abort(dbg);
}

/* Reads back what a program printed; what does not fit is dropped. */
static void read_output(FILE* f, char* buf, size_t cap) {
    buf[0] = '\0';
    if (!f)
        return;
    rewind(f);
    buf[fread(buf, 1u, cap - 1u, f)] = '\0';
    fclose(f);
}

bool qb_sandbox_eval(QbSandbox* sb, const char* source, bool clear_audio_first) {
    if (!sb)
        return false;
    if (clear_audio_first)
        qb_sandbox_clear_audio_ops(sb);
    QbSandboxStatus* const st = &sb->status;
    st->ok                    = false;
    st->result[0]             = '\0';
    st->stdout_text[0]        = '\0';
    st->stderr_text[0]        = '\0';
    st->error_text[0]         = '\0';
    sb->logic_ops             = 0u;
    sb->steps                 = 0u;

    /* km_cartridge_eval_capture cannot stop a program that never ends, so this does the same work through the
     * evaluator's debugger, whose events can.
     * ponytail: one huge native call, such as (make-string 1000000000), is a single event and is not bounded;
     * run the sandbox in its own process if kids run into that. */
    SummaSchemeDebugContext* const dbg = source ? summa_scheme_debug_context_make(nullptr) : nullptr;
    if (!dbg) {
        snprintf(
            st->error_text, sizeof(st->error_text), "%s", source ? "Out of memory" : "There is no program to run");
        return false;
    }
    summa_scheme_debug_set_event_callback(dbg, count_step, sb);

    FILE* const out_file = tmpfile();
    FILE* const err_file = tmpfile();
    summa_scheme_set_output(out_file);
    summa_scheme_set_error_output(err_file);
    SummaSchemeValue       value = {};
    const SummaSchemeError error = summa_scheme_eval_cstr_debug(sb->env, source, "program", dbg, &value);
    summa_scheme_set_output(nullptr);
    summa_scheme_set_error_output(nullptr);
    summa_scheme_clear_exit(); /* (exit) ends the program, not QuietBook */
    read_output(out_file, st->stdout_text, sizeof(st->stdout_text));
    read_output(err_file, st->stderr_text, sizeof(st->stderr_text));

    st->ok = !error.had && !summa_scheme_debug_was_aborted(dbg);
    if (st->ok)
        (void)summa_scheme_format_value(&value, st->result, sizeof(st->result), false);
    else if (summa_scheme_debug_was_aborted(dbg))
        snprintf(st->error_text, sizeof(st->error_text), "This program ran for too long, so I stopped it");
    else
        snprintf(st->error_text, sizeof(st->error_text), "%s", error.message);
    summa_scheme_value_free(&value);
    summa_scheme_debug_context_free(dbg);

    for (size_t i = 0u; i < sb->gate_count; ++i)
        sb->snapshots[i].value = simplogic_kernel_gate_output(sb->gates, sb->snapshots[i].id);
    return st->ok;
}

const QbSandboxStatus* qb_sandbox_status(const QbSandbox* sb) {
    return sb ? &sb->status : nullptr;
}

const QbTurtleOp* qb_sandbox_turtle_ops(const QbSandbox* sb, size_t* out_count) {
    if (out_count)
        *out_count = sb ? sb->draw_count : 0u;
    return sb ? sb->draw : nullptr;
}

const QbSandboxAudioOp* qb_sandbox_audio_ops(const QbSandbox* sb, size_t* out_count) {
    if (out_count)
        *out_count = sb ? sb->audio_count : 0u;
    return sb ? sb->audio : nullptr;
}

void qb_sandbox_clear_audio_ops(QbSandbox* sb) {
    if (!sb)
        return;
    sb->audio_count            = 0u;
    sb->status.truncated_audio = false;
}

const QbSandboxGateSnapshot* qb_sandbox_logic_gates(const QbSandbox* sb, size_t* out_count) {
    if (out_count)
        *out_count = sb ? sb->gate_count : 0u;
    return sb ? sb->snapshots : nullptr;
}
