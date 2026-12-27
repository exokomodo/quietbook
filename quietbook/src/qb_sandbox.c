#define _POSIX_C_SOURCE 200809L
#include <inttypes.h>
#include <komodo/km_cartridge.h>
#include <komodo/km_engine.h>
#include <math.h>
#include <quietbook/qb_sandbox.h>
#include <quietbook/qb_sfx.h>
#include <simplogic/simplogic_kernel.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <summa/color/color.h>
#include <summa/scheme/scheme.h>

static constexpr uint64_t MAX_EVENTS =
    3'000'000u; /* evaluator events per eval; at most about a second in a release build */
static constexpr size_t MAX_NATIVES = 40u;
static constexpr size_t MAX_FORMS   = 4096u; /* nested; the evaluator gives up at about 2000 */
static constexpr size_t MAX_PASSES  = 512u;  /* nested repeats that are counted */
/* Drawn before the program, during its trace, and after its trace is full. See kid_clear. */
static constexpr size_t MAX_KEPT_DRAW = 2u * QB_SANDBOX_MAX_DRAW_OPS + QB_SANDBOX_MAX_STEPS;
static constexpr size_t MAX_GATES     = 128u;     /* the kernel's own limit */
static constexpr double MAX_MOVE      = 2000.0;   /* per command, and the largest radius */
static constexpr double MAX_COORD     = 100000.0; /* keeps every coordinate exact enough for a float */
static constexpr double HEADING_UP    = -90.0;
static constexpr float  PEN_WIDTH     = 3.0f;
static constexpr float  VOLUME        = 0.7f;
static constexpr double PI            = 3.14159265358979323846;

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
    SummaSchemeEnvironment env;   /* the cartridge's global environment; the cartridge owns it */
    SummaSchemeSourceTable spans; /* where each form of the last program is */
    SimplogicKernelState*  gates;
    NativeSlot             slots[MAX_NATIVES];

    SummaColorRgba8       pen;
    size_t                draw_first; /* draw[draw_first..draw_count) is on the page; earlier ones were cleared */
    size_t                draw_count;
    size_t                draw_before; /* draw_count when the last program began */
    size_t                audio_count;
    size_t                gate_count;
    size_t                logic_ops; /* this eval */
    uint64_t              events;    /* this eval */
    int64_t               ticks;     /* since the last gate-reset! */
    QbSandboxStatus       status;
    size_t                step_count;
    size_t                form_count;    /* forms being evaluated now */
    size_t                pass_count;    /* repeats being done now */
    bool                  native_failed; /* and nothing has happened since */
    char*                 source;        /* the last program, for its columns */
    SummaList_t           kept;          /* the last program's top-level forms; see keep_form */
    size_t                printed;       /* length of what the last program itself printed */
    bool                  defined_draw;  /* the last program did */
    bool                  exited;        /* (exit) was the last thing it did */
    bool                  mute;          /* drops sounds */
    QbTurtlePose          turtle_before; /* where the turtle was when the last program began */
    QbTurtleOp            draw[MAX_KEPT_DRAW];
    QbSandboxAudioOp      audio[QB_SANDBOX_MAX_AUDIO_OPS];
    QbSandboxGateSnapshot snapshots[MAX_GATES];
    QbSandboxStep         trace[QB_SANDBOX_MAX_STEPS + 1u];            /* the last one is for a step that fails */
    size_t                trace_draw_first[QB_SANDBOX_MAX_STEPS + 1u]; /* draw_first after each step */
    SummaSchemeSourceSpan forms[MAX_FORMS];      /* outermost first; start_line is 0 for a form with no span */
    size_t                form_steps[MAX_FORMS]; /* the number of the step that each form is, from 1, or 0 */
    struct {
        uint32_t pass, passes;
    } passes[MAX_PASSES]; /* outermost first */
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
    if (sb->draw_count - sb->draw_first == QB_SANDBOX_MAX_DRAW_OPS) {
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

/* What was drawn stays in the buffer, so that playback can show it until this step. Each traced step draws at most
 * one op. Once the trace is full, nothing can ask for the ops after it, so those are dropped. */
static bool kid_clear(const Call* c) {
    QbSandbox* const sb = c->sb;
    if (sb->status.truncated_trace)
        sb->draw_count = sb->trace[QB_SANDBOX_MAX_STEPS - 1u].draw_end;
    sb->draw_first            = sb->draw_count;
    sb->status.truncated_draw = false;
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
    if (sb->mute)
        return;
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

/* Finds a name on one of the lists in qb_sfx.h, whatever its capitals. */
static const char* find_sound(const char* wanted, const char* (*name_at)(size_t index)) {
    const char* name = nullptr;
    for (size_t i = 0u; wanted && (name = name_at(i)); ++i) {
        if (strcasecmp(wanted, name) == 0)
            return name;
    }
    return nullptr;
}

static bool unknown_sound(const Call* c, const char* what, const char* wanted, const char* (*name_at)(size_t index)) {
    char   names[256] = {};
    size_t used       = 0u;
    for (size_t i = 0u; name_at(i) && used < sizeof(names); ++i) {
        const char* const joint = i == 0u ? "" : name_at(i + 1u) ? ", " : ", or ";
        used += (size_t)snprintf(names + used, sizeof(names) - used, "%s%s", joint, name_at(i));
    }
    return fail(c, "I don't know the %s %.20s. Try %s", what, wanted, names);
}

static bool kid_note(const Call* c) {
    const char* const name       = text_of(&c->argv[0]);
    const char*       instrument = "marimba";
    double            pitch      = 0.0;
    double            beats      = 0.5;
    if (!(name ? parse_pitch(name, &pitch) : number(&c->argv[0], &pitch)))
        return false;
    if (c->argc > 1u && !number(&c->argv[1], &beats))
        return false;
    if (c->argc > 2u) {
        const char* const wanted = text_of(&c->argv[2]);
        if (!wanted)
            return false;
        instrument = find_sound(wanted, qb_sfx_instrument_name);
        if (!instrument)
            return unknown_sound(c, "instrument", wanted, qb_sfx_instrument_name);
    }
    QbSandboxAudioOp op = {.kind         = QB_SANDBOX_AUDIO_NOTE,
                           .midi_note    = (int)clamp(pitch, 0.0, 127.0),
                           .duration_sec = clamp(beats, 0.05, 4.0),
                           .volume       = VOLUME};
    snprintf(op.name, sizeof(op.name), "%s", instrument);
    queue_audio(c->sb, &op);
    return true;
}

static bool kid_drum(const Call* c) {
    const char* const wanted = text_of(&c->argv[0]);
    if (!wanted)
        return false;
    const char* const name = find_sound(wanted, qb_sfx_drum_name);
    if (!name)
        return unknown_sound(c, "drum", wanted, qb_sfx_drum_name);
    QbSandboxAudioOp op = {.kind = QB_SANDBOX_AUDIO_DRUM, .volume = VOLUME};
    snprintf(op.name, sizeof(op.name), "%s", name);
    queue_audio(c->sb, &op);
    return true;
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

/* ── Chance ──────────────────────────────────────────────────────────────── */

/* Whole numbers this large are still exact, and so is the distance between any two. */
static bool whole_number(const KmHostValue* v, int64_t* out) {
    double n = 0.0;
    if (!number(v, &n) || floor(n) != n || fabs(n) > 1e9)
        return false;
    *out = (int64_t)n;
    return true;
}

/* Either end can come up, and the ends can be in either order. */
static bool kid_random_between(const Call* c) {
    int64_t a = 0;
    int64_t b = 0;
    if (!whole_number(&c->argv[0], &a) || !whole_number(&c->argv[1], &b))
        return false;
    const int64_t  low  = a < b ? a : b;
    const uint64_t span = (uint64_t)(a < b ? b - a : a - b) + 1u;
    *c->out             = km_host_int(low + (int64_t)(km_rng_u32(&c->sb->engine.rng) % span));
    return true;
}

/* ── Repeats ─────────────────────────────────────────────────────────────── */

/* (%pass i times) says that `repeat` begins pass i, counted from 0, and (%pass) that it is done. */
static bool note_pass([[maybe_unused]] size_t       argc,
                      const KmHostValue*            argv,
                      [[maybe_unused]] KmHostValue* out,
                      [[maybe_unused]] char*        err_buf,
                      [[maybe_unused]] size_t       err_cap,
                      void*                         userdata) {
    QbSandbox* const sb    = userdata;
    double           i     = 0.0;
    double           times = 0.0;
    if (argc != 2u || !number(&argv[0], &i) || !number(&argv[1], &times)) {
        sb->pass_count -= sb->pass_count > 0u;
        return true;
    }
    sb->pass_count += i <= 0.0;
    if (sb->pass_count > 0u && sb->pass_count <= MAX_PASSES) {
        sb->passes[sb->pass_count - 1u].pass   = (uint32_t)i + 1u;
        sb->passes[sb->pass_count - 1u].passes = (uint32_t)ceil(clamp(times, 0.0, 512.0));
    }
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
    {"note", kid_note, 1u, 3u, "(note 'c4) or (note 'c4 1 'flute)"},
    {"drum", kid_drum, 1u, 1u, "(drum 'kick)"},
    {"say", kid_say, 1u, 1u, "(say \"hello\")"},
    {"random-between", kid_random_between, 2u, 2u, "(random-between 1 10)"},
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

/* `repeat` keeps the real %pass, which BLOCKED then hides.
 * `import` does nothing because every standard name is already there, and a real one would bring back the
 * procedures in BLOCKED. Closing the input port keeps (read-line) from waiting on the computer's stdin. */
static const char PRELUDE[] =
    "(define repeat"
    "  (let ((note %pass))"
    "    (define (repeat n thunk)"
    "      (let loop ((i 0))"
    "        (cond ((and (< i n) (< i 512)) (note i n) (thunk) (loop (+ i 1)))"
    "              (else"
    "               (if (> i 0) (note))"
    "               (cond ((> n 512) \"That is a lot! I repeated it 512 times, which is the most I can do.\")"
    "                     ((< n 0) \"I can't repeat something less than 0 times, so I did nothing.\"))))))"
    "    repeat))"
    "(define-syntax import (syntax-rules () ((_ . sets) (if #f #f))))"
    "(define-syntax include (syntax-rules () ((_ . files) (load))))"
    "(define-syntax include-ci (syntax-rules () ((_ . files) (load))))"
    "(define-syntax define-library (syntax-rules () ((_ . body) (load))))"
    "(close-port (current-input-port))";

/* Everything here reaches outside the sandbox or can recover something that does. The km/ natives go too. */
static const char* const BLOCKED[] = {
    "%pass",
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

/* ── The trace ───────────────────────────────────────────────────────────── */

static QbTurtlePose pose_now(const QbSandbox* sb) {
    const QbSandboxStatus* const st = &sb->status;
    return (QbTurtlePose){.x = st->turtle_x, .y = st->turtle_y, .heading_deg = st->turtle_heading_deg};
}

/* The reader counts columns in bytes. This gives the column in characters of a byte in the program. */
static uint32_t column_of(const QbSandbox* sb, uint32_t byte) {
    uint32_t column = 1u;
    for (uint32_t i = byte; i > 0u && sb->source[i - 1u] != '\n' && sb->source[i - 1u] != '\r'; --i)
        column += ((unsigned char)sb->source[i - 1u] & 0xC0u) != 0x80u;
    return column;
}

/* Fills in the next place in the trace with a step that has made nothing yet. */
static QbSandboxStep* put_step(QbSandbox* sb, const SummaSchemeSourceSpan* span) {
    sb->trace_draw_first[sb->step_count] = sb->draw_first;

    QbSandboxStep* const step     = &sb->trace[sb->step_count++];
    const bool           has_span = span->start_line > 0u;
    const size_t         pass     = sb->pass_count < MAX_PASSES ? sb->pass_count : MAX_PASSES;

    *step = (QbSandboxStep){
        .has_span    = has_span,
        .start_line  = span->start_line,
        .start_col   = has_span ? column_of(sb, span->byte_start) : 0u,
        .end_line    = span->end_line,
        .end_col     = has_span ? column_of(sb, span->byte_end) : 0u,
        .draw_start  = sb->draw_count,
        .draw_end    = sb->draw_count,
        .audio_start = sb->audio_count,
        .audio_end   = sb->audio_count,
        .logic_start = sb->logic_ops,
        .logic_end   = sb->logic_ops,
        .pass        = pass > 0u ? sb->passes[pass - 1u].pass : 0u,
        .passes      = pass > 0u ? sb->passes[pass - 1u].passes : 0u,
        .turtle      = pose_now(sb),
    };
    return step;
}

/* Adds a step that has made nothing yet, or returns null if the trace is full. */
static QbSandboxStep* add_step(QbSandbox* sb, const SummaSchemeSourceSpan* span) {
    if (sb->step_count == QB_SANDBOX_MAX_STEPS) {
        sb->status.truncated_trace = true;
        return nullptr;
    }
    return put_step(sb, span);
}

/* The innermost form that is in this program's text. The call itself may be in the prelude, or in a procedure that
 * an earlier program defined. */
static const SummaSchemeSourceSpan* current_span(const QbSandbox* sb) {
    static const SummaSchemeSourceSpan none = {};
    for (size_t i = sb->form_count; i > 0u; --i) {
        if (sb->forms[i - 1u].start_line > 0u)
            return &sb->forms[i - 1u];
    }
    return &none;
}

/* Ends the trace of a program that failed with the form that did not work, unless that is the last step already. */
static void add_failing_step(QbSandbox* sb) {
    const size_t depth = sb->form_count;
    if (sb->step_count == 0u || !sb->native_failed) {
        if (depth == 0u || sb->form_steps[depth - 1u] == 0u || sb->form_steps[depth - 1u] != sb->step_count)
            (void)put_step(sb, current_span(sb));
    }
}

/* The first word of a form such as (define x 1), or an empty string. */
static const char* head_of(const SummaSchemeValue* form) {
    if (form->type != SummaSchemePairType || !form->value.pair || form->value.pair->car.type != SummaSchemeSymbolType)
        return "";
    return form->value.pair->car.value.symbol.value->value;
}

static bool is_step_form(const SummaSchemeValue* form) {
    static const char* const names[] = {"define", "set!", "if", "cond", "case", "when", "unless"};
    const char* const        head    = head_of(form);
    for (size_t i = 0u; i < sizeof(names) / sizeof(names[0]); ++i) {
        if (strcmp(head, names[i]) == 0)
            return true;
    }
    return false;
}

/* The evaluator reports no form for a definition at the start of a procedure's body, so this looks for them.
 * ponytail: it misses those at the start of a let body, until Summa reports them. */
static void trace_inner_defines(QbSandbox* sb, const SummaSchemeDebugContext* dbg) {
    SummaSchemeDebugFrame frame = {};
    if (summa_scheme_debug_get_stack(dbg, &frame, 1u) == 0u || !frame.proc || !frame.proc->body)
        return;
    const SummaList body = frame.proc->body;
    for (size_t i = 0u; i < body->length && strcmp(head_of(&body->value[i]), "define") == 0; ++i) {
        SummaSchemeSourceSpan span = {};
        if (summa_scheme_source_table_get(sb->spans, body->value[i].value.pair, &span))
            (void)add_step(sb, &span);
    }
}

/* The answer that a branch label from the evaluator stands for. */
static QbSandboxAnswer answer_of(const char* label) {
    static const char* const yes[] = {"if:then", "when:taken", "unless:skipped"};
    static const char* const no[]  = {"if:else", "if:none", "when:skipped", "unless:taken", "cond:else", "cond:none"};
    for (size_t i = 0u; i < sizeof(yes) / sizeof(yes[0]); ++i) {
        if (strcmp(label, yes[i]) == 0)
            return QB_SANDBOX_ANSWER_YES;
    }
    for (size_t i = 0u; i < sizeof(no) / sizeof(no[0]); ++i) {
        if (strcmp(label, no[i]) == 0)
            return QB_SANDBOX_ANSWER_NO;
    }
    return strncmp(label, "cond:#", 6u) == 0 ? QB_SANDBOX_ANSWER_YES : QB_SANDBOX_ANSWER_NONE;
}

/* Whether the form is (define draw ...) or (define (draw ...) ...). */
static bool is_draw_definition(const SummaSchemeValue* form) {
    if (strcmp(head_of(form), "define") != 0 || form->value.pair->cdr.type != SummaSchemePairType)
        return false;
    const SummaSchemeValue* const name = &form->value.pair->cdr.value.pair->car;
    return strcmp(name->type == SummaSchemeSymbolType ? name->value.symbol.value->value : head_of(name), "draw") == 0;
}

/* `spans` finds a form by its address. Until the next program, the ones in this program must not be freed, or a form
 * that a later call to `draw` makes could take an address and be mistaken for the form that was there. */
static void keep_form(QbSandbox* sb, const SummaSchemeValue* form) {
    SummaSchemeValue copy = {};
    if (!summa_scheme_value_copy(&copy, form).had)
        summa_list_push(&sb->kept, &copy);
}

/* Forgets where things are in the last program. */
static void drop_source(QbSandbox* sb) {
    for (size_t i = 0u; i < sb->kept.length; ++i)
        summa_scheme_value_free(&sb->kept.value[i]);
    summa_list_dispose(&sb->kept);
    sb->kept = (SummaList_t){};
    summa_scheme_source_table_free(sb->spans);
    sb->spans = nullptr;
    free(sb->source);
    sb->source = nullptr;
}

static void on_event(SummaSchemeDebugContext* dbg, const SummaSchemeDebugEvent* event, void* userdata) {
    QbSandbox* const sb = userdata;
    if (++sb->events > MAX_EVENTS)
        summa_scheme_debug_request_abort(dbg);
    sb->native_failed = false;
    switch (event->kind) {
    case SUMMA_SCHEME_DBG_BEFORE_FORM:
        if (event->depth == 0u)
            sb->pass_count = 0u; /* the last form may have left a repeat early */
        if (event->depth == 0u && event->form->type == SummaSchemePairType)
            keep_form(sb, event->form);
        sb->defined_draw = sb->defined_draw || is_draw_definition(event->form);
        sb->form_count   = event->depth < MAX_FORMS ? event->depth + 1u : MAX_FORMS;
        if (event->depth < MAX_FORMS)
            sb->forms[event->depth] = event->has_span ? event->span : (SummaSchemeSourceSpan){};
        /* The prelude has no spans, and neither do procedures from an earlier program. */
        const bool added = event->has_span && is_step_form(event->form) && add_step(sb, &event->span);
        if (event->depth < MAX_FORMS)
            sb->form_steps[event->depth] = added ? sb->step_count : 0u;
        break;
    case SUMMA_SCHEME_DBG_BRANCH: /* one level inside its form */
        if (event->label && event->depth > 0u && event->depth <= MAX_FORMS && sb->form_steps[event->depth - 1u] > 0u)
            sb->trace[sb->form_steps[event->depth - 1u] - 1u].answer = answer_of(event->label);
        break;
    case SUMMA_SCHEME_DBG_AFTER_FORM:
        sb->form_count = event->depth < MAX_FORMS ? event->depth : MAX_FORMS;
        break;
    case SUMMA_SCHEME_DBG_CALL:
    case SUMMA_SCHEME_DBG_TAIL_CALL:
        trace_inner_defines(sb, dbg);
        break;
    default:
        break;
    }
}

/* ── Setting up the interpreter ──────────────────────────────────────────── */

static bool
call_native(size_t argc, const KmHostValue* argv, KmHostValue* out, char* err_buf, size_t err_cap, void* userdata) {
    const NativeSlot* const slot = userdata;
    const KidNative* const  def  = slot->def;
    QbSandbox* const        sb   = slot->sb;
    const Call call = {.sb = sb, .argc = argc, .argv = argv, .out = out, .err = err_buf, .err_cap = err_cap};

    QbSandboxStep* const step = add_step(sb, current_span(sb));
    const bool           ok   = argc >= def->min_args && argc <= def->max_args && def->fn(&call);
    if (step) {
        step->draw_end                            = sb->draw_count;
        step->audio_end                           = sb->audio_count;
        step->logic_end                           = sb->logic_ops;
        step->turtle                              = pose_now(sb);
        sb->trace_draw_first[sb->step_count - 1u] = sb->draw_first;
    }
    if (ok)
        return true;
    sb->native_failed = step != nullptr;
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
    ok                              = ok && km_cartridge_define_native(cart, "%pass", note_pass, sb);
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

bool qb_sandbox_create(QbSandbox** out, uint64_t seed) {
    if (!out)
        return false;
    *out                = nullptr;
    QbSandbox* const sb = calloc(1u, sizeof(*sb));
    if (!sb)
        return false;
    if (!km_engine_init(&sb->engine, 640u, 480u, seed)) {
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
    drop_source(sb);
    km_cartridge_destroy(sb->cart);
    simplogic_kernel_vtable()->destroy(sb->gates);
    km_engine_free(&sb->engine);
    free(sb);
}

bool qb_sandbox_reset(QbSandbox* sb) {
    if (!sb)
        return false;
    drop_source(sb); /* before the interpreter that its forms are from */
    sb->defined_draw = false;
    if (!reset_cart(sb) || !reset_gates(sb))
        return false;
    sb->pen         = INK;
    sb->draw_first  = 0u;
    sb->draw_count  = 0u;
    sb->draw_before = 0u;
    sb->audio_count = 0u;
    sb->step_count  = 0u;
    sb->status      = (QbSandboxStatus){.ok = true, .turtle_heading_deg = HEADING_UP, .pen_down = true};

    sb->turtle_before = pose_now(sb);
    return true;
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

/* Forgets the steps of what ran last, so that something else can run. */
static void begin_run(QbSandbox* sb) {
    QbSandboxStatus* const st = &sb->status;
    st->ok                    = false;
    st->error_text[0]         = '\0';
    st->truncated_trace       = false;
    sb->logic_ops             = 0u;
    sb->events                = 0u;
    sb->step_count            = 0u;
    sb->form_count            = 0u;
    sb->pass_count            = 0u;
    sb->native_failed         = false;
    sb->turtle_before         = pose_now(sb);
}

/* Runs the program or, if `program` is null, calls (draw).
 * km_cartridge_eval_capture cannot stop a program that never ends, so this does the same work through the
 * evaluator's debugger, whose events can.
 * ponytail: one huge native call, such as (make-string 1000000000), is a single event and is not bounded;
 * run the sandbox in its own process if kids run into that. */
static bool run(QbSandbox* sb, const char* program) {
    QbSandboxStatus* const         st  = &sb->status;
    SummaSchemeDebugContext* const dbg = sb->spans ? summa_scheme_debug_context_make(sb->spans) : nullptr;
    if (!dbg) {
        snprintf(st->error_text, sizeof(st->error_text), "Out of memory");
        return false;
    }
    summa_scheme_debug_set_event_callback(dbg, on_event, sb);

    FILE* const out_file = tmpfile();
    FILE* const err_file = tmpfile();
    summa_scheme_set_output(out_file);
    summa_scheme_set_error_output(err_file);
    SummaSchemeValue value = {};
    SummaSchemeError error = {};
    if (program) {
        error = summa_scheme_eval_cstr_debug(sb->env, program, "program", dbg, &value);
    } else {
        SummaSchemeValue call = {};
        error                 = summa_scheme_read(sb->env, "(draw)", nullptr, &call);
        /* The call is nowhere in the program, whatever was at its address before. */
        if (!error.had &&
            summa_scheme_source_table_put(sb->spans, call.value.pair, (SummaSchemeSourceSpan){}, nullptr))
            error = summa_scheme_evaluate_debug(sb->env, call, dbg, &value);
        summa_scheme_value_free(&call);
    }
    summa_scheme_set_output(nullptr);
    summa_scheme_set_error_output(nullptr);
    sb->exited = summa_scheme_did_exit(nullptr);
    summa_scheme_clear_exit(); /* (exit) ends the program, not QuietBook */
    read_output(out_file, st->stdout_text + sb->printed, sizeof(st->stdout_text) - sb->printed);
    read_output(err_file, st->stderr_text, sizeof(st->stderr_text));

    st->ok = !error.had && !summa_scheme_debug_was_aborted(dbg);
    if (st->ok && program)
        (void)summa_scheme_format_value(&value, st->result, sizeof(st->result), false);
    else if (summa_scheme_debug_was_aborted(dbg))
        snprintf(st->error_text, sizeof(st->error_text), "This program ran for too long, so I stopped it");
    else if (error.had)
        snprintf(st->error_text, sizeof(st->error_text), "%s", error.message);
    if (!st->ok)
        add_failing_step(sb);
    summa_scheme_value_free(&value);
    summa_scheme_debug_context_free(dbg);

    for (size_t i = 0u; i < sb->gate_count; ++i)
        sb->snapshots[i].value = simplogic_kernel_gate_output(sb->gates, sb->snapshots[i].id);
    return st->ok;
}

bool qb_sandbox_eval(QbSandbox* sb, const char* source, bool clear_audio_first) {
    if (!sb)
        return false;
    if (clear_audio_first)
        qb_sandbox_clear_audio_ops(sb);
    begin_run(sb);
    QbSandboxStatus* const st = &sb->status;
    st->result[0]             = '\0';
    st->stdout_text[0]        = '\0';
    st->stderr_text[0]        = '\0';
    sb->printed               = 0u;
    sb->defined_draw          = false;
    /* The last program's steps are gone, so nothing can ask for what it cleared. */
    sb->draw_count -= sb->draw_first;
    memmove(sb->draw, sb->draw + sb->draw_first, sb->draw_count * sizeof(sb->draw[0]));
    sb->draw_first  = 0u;
    sb->draw_before = sb->draw_count;

    drop_source(sb);
    if (!source) {
        snprintf(st->error_text, sizeof(st->error_text), "There is no program to run");
        return false;
    }
    sb->source = strdup(source);
    sb->spans  = sb->source ? summa_scheme_source_table_make() : nullptr;
    summa_list_init_with_capacity(&sb->kept, 8u);
    const bool ok = run(sb, sb->source);
    sb->printed   = strlen(st->stdout_text);
    return ok;
}

bool qb_sandbox_has_draw(const QbSandbox* sb) {
    SummaSchemeSymbolName name = summa_scheme_symbol_intern("draw");
    SummaSchemeBinding    draw = {};
    if (!sb || sb->exited || summa_scheme_environment_get_name(sb->env, name, &draw).had ||
        draw.value.type != SummaSchemeProcedureType)
        return false;
    const struct SummaSchemeProcedure_t* const proc = draw.value.value.procedure;
    return !proc->native && (!proc->bindings || proc->bindings->length == 0u) && !proc->rest_param;
}

bool qb_sandbox_defined_draw(const QbSandbox* sb) {
    return sb && sb->defined_draw;
}

bool qb_sandbox_call_draw(QbSandbox* sb, bool mute) {
    if (!sb)
        return false;
    if (!mute)
        qb_sandbox_clear_audio_ops(sb);
    QbSandboxStatus* const st = &sb->status;
    st->turtle_x              = 0.0;
    st->turtle_y              = 0.0;
    st->turtle_heading_deg    = HEADING_UP;
    st->pen_down              = true;
    st->truncated_draw        = false;
    sb->pen                   = INK;
    sb->draw_first            = 0u;
    sb->draw_count            = 0u;
    sb->draw_before           = 0u;
    begin_run(sb);
    sb->mute      = mute;
    const bool ok = run(sb, nullptr);
    sb->mute      = false;
    return ok;
}

const QbSandboxStatus* qb_sandbox_status(const QbSandbox* sb) {
    return sb ? &sb->status : nullptr;
}

const QbTurtleOp* qb_sandbox_turtle_ops(const QbSandbox* sb, size_t* out_count) {
    if (out_count)
        *out_count = sb ? sb->draw_count - sb->draw_first : 0u;
    return sb ? sb->draw + sb->draw_first : nullptr;
}

const QbTurtleOp* qb_sandbox_turtle_ops_at(const QbSandbox* sb, size_t steps, size_t* out_count) {
    const size_t n     = sb && steps > sb->step_count ? sb->step_count : steps;
    const size_t first = sb && n > 0u ? sb->trace_draw_first[n - 1u] : 0u;
    if (out_count)
        *out_count = !sb ? 0u : n > 0u ? sb->trace[n - 1u].draw_end - first : sb->draw_before;
    return sb ? sb->draw + first : nullptr;
}

QbTurtlePose qb_sandbox_turtle_at(const QbSandbox* sb, size_t steps) {
    if (!sb)
        return (QbTurtlePose){.heading_deg = HEADING_UP};
    return steps >= sb->step_count ? pose_now(sb) : steps > 0u ? sb->trace[steps - 1u].turtle : sb->turtle_before;
}

const QbSandboxStep* qb_sandbox_steps(const QbSandbox* sb, size_t* out_count) {
    if (out_count)
        *out_count = sb ? sb->step_count : 0u;
    return sb ? sb->trace : nullptr;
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
