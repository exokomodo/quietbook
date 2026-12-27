#define _POSIX_C_SOURCE 200809L
#define SUMMA_TEST_IMPLEMENTATION
#include <math.h>
#include <quietbook/qb_sandbox.h>
#include <quietbook/qb_sfx.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <summa/test/test.h>
#include <unistd.h>

typedef QbSandbox* SandboxPtr;

static SandboxPtr sandbox_make(void) {
    QbSandbox* sb = nullptr;
    SUMMA_TEST_ASSERT(qb_sandbox_create(&sb, 7u));
    return sb;
}

/* Evaluates `source`, requires success, and checks the printed result unless `want` is null. */
static void expect(QbSandbox* sb, const char* source, const char* want) {
    const bool ok = qb_sandbox_eval(sb, source, false);
    if (!ok)
        fprintf(stderr, "%s\n  -> %s\n", source, qb_sandbox_status(sb)->error_text);
    SUMMA_TEST_ASSERT_MSG(ok, source);
    SUMMA_TEST_ASSERT(qb_sandbox_status(sb)->ok == ok);
    SUMMA_TEST_ASSERT_EQ_STR("", qb_sandbox_status(sb)->error_text);
    if (want)
        SUMMA_TEST_ASSERT_EQ_STR(want, qb_sandbox_status(sb)->result);
}

/* Evaluates `source` and requires an error mentioning `needle`, then checks that the sandbox still works. */
static void expect_error(QbSandbox* sb, const char* source, const char* needle) {
    SUMMA_TEST_ASSERT_MSG(!qb_sandbox_eval(sb, source, false), source);
    const QbSandboxStatus* const status = qb_sandbox_status(sb);
    SUMMA_TEST_ASSERT(!status->ok);
    SUMMA_TEST_ASSERT(status->error_text[0] != '\0');
    if (!strstr(status->error_text, needle))
        fprintf(stderr, "%s\n  -> %s\n", source, status->error_text);
    SUMMA_TEST_ASSERT_MSG(strstr(status->error_text, needle) != nullptr, source);
    expect(sb, "(+ 2 3)", "5");
}

static size_t turtle_count(const QbSandbox* sb) {
    size_t n = 0u;
    (void)qb_sandbox_turtle_ops(sb, &n);
    return n;
}

static size_t audio_count(const QbSandbox* sb) {
    size_t n = 0u;
    (void)qb_sandbox_audio_ops(sb, &n);
    return n;
}

static size_t gate_count(const QbSandbox* sb) {
    size_t n = 0u;
    (void)qb_sandbox_logic_gates(sb, &n);
    return n;
}

static bool near(double a, double b) {
    return fabs(a - b) < 1e-3;
}

static void test_scheme_programs(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        expect(sb, "(define (fact n) (if (< n 2) 1 (* n (fact (- n 1))))) (fact 6)", "720");
        expect(sb, "(fact 5)", "120"); /* definitions last until a reset */
        expect(sb, "", nullptr);
        expect(sb, "; only a comment\n", nullptr);
        expect(sb, "(import (scheme base) (scheme write))\n(display \"hi\") (+ 40 2)", "42");
        SUMMA_TEST_ASSERT_EQ_STR("hi", qb_sandbox_status(sb)->stdout_text);
        expect(sb, "(write 'oops (current-error-port))", nullptr);
        SUMMA_TEST_ASSERT_EQ_STR("", qb_sandbox_status(sb)->stdout_text);
        SUMMA_TEST_ASSERT_EQ_STR("oops", qb_sandbox_status(sb)->stderr_text);
        expect(sb, "(exit 3) (car '())", nullptr); /* exit only ends the kid's program */
        expect(sb, "(+ 1 1)", "2");
    }
}

static void test_turtle(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        const QbSandboxStatus* const st = qb_sandbox_status(sb);
        SUMMA_TEST_ASSERT(near(st->turtle_heading_deg, -90.0) && st->pen_down);

        expect(sb, "(define side 50) (repeat 4 (lambda () (fd side) (rt 90)))", nullptr);
        size_t                  n   = 0u;
        const QbTurtleOp* const ops = qb_sandbox_turtle_ops(sb, &n);
        SUMMA_TEST_ASSERT(n == 4u);
        for (size_t i = 0u; i < n; ++i)
            SUMMA_TEST_ASSERT(ops[i].kind == QB_TURTLE_LINE && ops[i].a == 255u && ops[i].thickness > 0.0f);
        /* Up first, then right: clockwise on a screen whose y grows downward. */
        SUMMA_TEST_ASSERT(near(ops[0].x1, 0.0) && near(ops[0].y1, -50.0));
        SUMMA_TEST_ASSERT(near(ops[1].x1, 50.0) && near(ops[1].y1, -50.0));
        SUMMA_TEST_ASSERT(near(st->turtle_x, 0.0) && near(st->turtle_y, 0.0));
        SUMMA_TEST_ASSERT(near(st->turtle_heading_deg, -90.0));

        /* The drawing grows across runs until it is cleared. */
        expect(sb, "(pu) (goto 10 20) (pen-down) (goto 30 40) (dot 5) (circle 7)", nullptr);
        SUMMA_TEST_ASSERT(turtle_count(sb) == 7u);
        SUMMA_TEST_ASSERT(ops[4].kind == QB_TURTLE_LINE && near(ops[4].x0, 10.0) && near(ops[4].y1, 40.0));
        SUMMA_TEST_ASSERT(ops[5].kind == QB_TURTLE_DOT && near(ops[5].x0, 30.0) && near(ops[5].radius, 5.0));
        SUMMA_TEST_ASSERT(ops[6].kind == QB_TURTLE_CIRCLE && near(ops[6].y0, 40.0) && near(ops[6].radius, 7.0));

        expect(sb, "(clear)", nullptr);
        SUMMA_TEST_ASSERT(turtle_count(sb) == 0u);
        expect(sb, "(pen-up) (home) (forward 99999) (left 45)", nullptr);
        SUMMA_TEST_ASSERT(turtle_count(sb) == 0u && near(st->turtle_y, -2000.0));
        SUMMA_TEST_ASSERT(near(st->turtle_heading_deg, -135.0) && !st->pen_down);
        expect(sb, "(home) (bk 10) (backward 10)", nullptr);
        SUMMA_TEST_ASSERT(near(st->turtle_y, 20.0));

        expect_error(sb, "(fd 'far)", "(forward 50)");
        expect_error(sb, "(fd)", "(forward 50)");
        expect_error(sb, "(fd (* 1e300 1e300))", "(forward 50)");
        expect(sb, "(goto 1e300 -1e300) (rt 1e300) (fd 10)", nullptr);
        SUMMA_TEST_ASSERT(isfinite(st->turtle_x) && isfinite(st->turtle_y) && isfinite(st->turtle_heading_deg));
    }
}

/* An alias and its canonical name leave the same turtle and drawing, and both show the canonical usage. */
static void test_turtle_aliases(void) {
    static const struct {
        const char* alias;
        const char* name;
        const char* arg;
        const char* usage;
    } CASES[] = {
        {"fd", "forward", "30", "(forward 50)"},
        {"bk", "backward", "30", "(backward 50)"},
        {"lt", "turn-left", "35", "(turn-left 90)"},
        {"left", "turn-left", "35", "(turn-left 90)"},
        {"rt", "turn-right", "35", "(turn-right 90)"},
        {"right", "turn-right", "35", "(turn-right 90)"},
        {"pu", "pen-up", "", "(pen-up)"},
        {"pd", "pen-down", "", "(pen-down)"},
    };
    for (size_t i = 0u; i < sizeof(CASES) / sizeof(CASES[0]); ++i) {
        SUMMA_TEST_SCOPED_VALUE(SandboxPtr, a, sandbox_make(), qb_sandbox_destroy) {
            SUMMA_TEST_SCOPED_VALUE(SandboxPtr, b, sandbox_make(), qb_sandbox_destroy) {
                const char* const names[] = {CASES[i].alias, CASES[i].name};
                QbSandbox* const  sbs[]   = {a, b};
                for (size_t k = 0u; k < 2u; ++k) {
                    char source[128];
                    /* pen-down is only visible after a pen-up. */
                    snprintf(source,
                             sizeof(source),
                             "%s (goto 3 4) (%s %s) (goto 50 60) (dot 5)",
                             strcmp(CASES[i].name, "pen-down") == 0 ? "(pen-up)" : "",
                             names[k],
                             CASES[i].arg);
                    expect(sbs[k], source, nullptr);
                }
                const QbSandboxStatus* const sa = qb_sandbox_status(a);
                const QbSandboxStatus* const st = qb_sandbox_status(b);
                SUMMA_TEST_ASSERT(sa->turtle_x == st->turtle_x && sa->turtle_y == st->turtle_y);
                SUMMA_TEST_ASSERT(sa->turtle_heading_deg == st->turtle_heading_deg && sa->pen_down == st->pen_down);
                size_t                  na = 0u;
                size_t                  nb = 0u;
                const QbTurtleOp* const oa = qb_sandbox_turtle_ops(a, &na);
                const QbTurtleOp* const ob = qb_sandbox_turtle_ops(b, &nb);
                SUMMA_TEST_ASSERT(na == nb && na > 0u);
                for (size_t n = 0u; n < na; ++n) {
                    SUMMA_TEST_ASSERT(oa[n].kind == ob[n].kind && oa[n].radius == ob[n].radius);
                    SUMMA_TEST_ASSERT(oa[n].x0 == ob[n].x0 && oa[n].y0 == ob[n].y0);
                    SUMMA_TEST_ASSERT(oa[n].x1 == ob[n].x1 && oa[n].y1 == ob[n].y1);
                }
                for (size_t k = 0u; k < 2u; ++k) {
                    char source[64];
                    snprintf(source, sizeof(source), "(%s 1 2 3)", names[k]);
                    expect_error(sbs[k], source, CASES[i].usage);
                }
            }
        }
    }
    /* The turns go the way their names say. */
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        expect(sb, "(turn-right 30)", nullptr);
        SUMMA_TEST_ASSERT(near(qb_sandbox_status(sb)->turtle_heading_deg, -60.0));
        expect(sb, "(turn-left 45)", nullptr);
        SUMMA_TEST_ASSERT(near(qb_sandbox_status(sb)->turtle_heading_deg, -105.0));
    }
}

static void test_random_between(void) {
    static const char program[] =
        "(define (rolls n) (if (= n 0) '() (cons (random-between 1 6) (rolls (- n 1))))) (rolls 40)";
    char first[2048];
    char second[2048];
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        expect(sb, program, nullptr);
        snprintf(first, sizeof(first), "%s", qb_sandbox_status(sb)->result);
        for (char side = '1'; side <= '6'; ++side)
            SUMMA_TEST_ASSERT(strchr(first, side) != nullptr);
        SUMMA_TEST_ASSERT(strpbrk(first, "0789") == nullptr);
        SUMMA_TEST_ASSERT(qb_sandbox_reset(sb));
        expect(sb, program, nullptr);
        snprintf(second, sizeof(second), "%s", qb_sandbox_status(sb)->result);
        SUMMA_TEST_ASSERT_MSG(strcmp(first, second) != 0, "a second run is a surprise");
        expect(sb, "(random-between 5 5)", "5");
        expect(sb, "(random-between -3.0 -3)", "-3");
        expect(sb, "(let ((n (random-between 9 8))) (or (= n 8) (= n 9)))", "#t");
        expect_error(sb, "(random-between 1)", "(random-between 1 10)");
        expect_error(sb, "(random-between 1 2.5)", "(random-between 1 10)");
        expect_error(sb, "(random-between 'a 2)", "(random-between 1 10)");
        expect_error(sb, "(random-between 0 1e300)", "(random-between 1 10)");
    }
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, same, sandbox_make(), qb_sandbox_destroy) {
        expect(same, program, first);
        SUMMA_TEST_ASSERT(qb_sandbox_reset(same));
        expect(same, program, second);
    }
    QbSandbox* other = nullptr;
    SUMMA_TEST_ASSERT(qb_sandbox_create(&other, 8u));
    SUMMA_TEST_ASSERT(qb_sandbox_eval(other, program, false));
    SUMMA_TEST_ASSERT(strcmp(first, qb_sandbox_status(other)->result) != 0);
    qb_sandbox_destroy(other);
}

static void test_limits(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        expect(sb, "(do ((i 0 (+ i 1))) ((= i 10000)) (fd 1))", nullptr);
        SUMMA_TEST_ASSERT(turtle_count(sb) == QB_SANDBOX_MAX_DRAW_OPS);
        SUMMA_TEST_ASSERT(qb_sandbox_status(sb)->truncated_draw);
        expect(sb, "(clear) (fd 1)", nullptr);
        SUMMA_TEST_ASSERT(turtle_count(sb) == 1u && !qb_sandbox_status(sb)->truncated_draw);

        expect(sb, "(define n 0) (define (tick) (set! n (+ n 1))) (define said (repeat 1000 tick)) n", "512");
        expect(sb, "(string? said)", "#t");
        expect(sb, "(set! n 0) (string? (repeat 3 tick))", "#f");
        expect(sb, "n", "3");
        expect(sb, "(set! n 0) (repeat -2 tick) n", "0");

        expect(sb, "(repeat 100 (lambda () (drum 'kick)))", nullptr);
        SUMMA_TEST_ASSERT(audio_count(sb) == QB_SANDBOX_MAX_AUDIO_OPS);
        SUMMA_TEST_ASSERT(qb_sandbox_status(sb)->truncated_audio);

        expect_error(sb, "(repeat 300 (lambda () (gate-tick)))", "gate");
        expect(sb, "(gate-tick)", nullptr); /* the budget is per run */

        /* A program that never ends must not freeze the computer. */
        expect_error(sb, "(let loop () (loop))", "too long");
        expect_error(sb, "(define (f x) (f (+ x 1))) (f 0)", "too long");
        expect_error(sb, "(let loop () (guard (e (#t 0)) (loop)) (loop))", "");
        expect_error(sb, "(define (deep n) (+ 1 (deep n))) (deep 0)", "");
        expect(sb, "(define (fib n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))) (fib 20)", "6765");
        expect_error(sb, "(fib 40)", "too long");
    }
}

static void test_music_and_speech(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        expect(sb, "(note 'c4 0.5) (drum 'bongo) (say \"hello\")", nullptr);
        size_t                        n   = 0u;
        const QbSandboxAudioOp* const ops = qb_sandbox_audio_ops(sb, &n);
        SUMMA_TEST_ASSERT(n == 3u && !qb_sandbox_status(sb)->truncated_audio);
        SUMMA_TEST_ASSERT(ops[0].kind == QB_SANDBOX_AUDIO_NOTE && ops[0].midi_note == 60);
        SUMMA_TEST_ASSERT(near(ops[0].duration_sec, 0.5) && ops[0].volume > 0.0f);
        SUMMA_TEST_ASSERT_EQ_STR("marimba", ops[0].name);
        SUMMA_TEST_ASSERT(ops[1].kind == QB_SANDBOX_AUDIO_DRUM);
        SUMMA_TEST_ASSERT_EQ_STR("bongo", ops[1].name);
        SUMMA_TEST_ASSERT(ops[2].kind == QB_SANDBOX_AUDIO_SAY);
        SUMMA_TEST_ASSERT_EQ_STR("hello", ops[2].text);

        SUMMA_TEST_ASSERT(qb_sandbox_eval(sb, "(note 62) (note \"D#4\" 100) (note \"a5\" 0) (note 'bb3)", true));
        (void)qb_sandbox_audio_ops(sb, &n);
        SUMMA_TEST_ASSERT(n == 4u);
        SUMMA_TEST_ASSERT(ops[0].midi_note == 62 && near(ops[0].duration_sec, 0.5));
        SUMMA_TEST_ASSERT(ops[1].midi_note == 63 && near(ops[1].duration_sec, 4.0));
        SUMMA_TEST_ASSERT(ops[2].midi_note == 81 && near(ops[2].duration_sec, 0.05));
        SUMMA_TEST_ASSERT(ops[3].midi_note == 58);

        SUMMA_TEST_ASSERT(qb_sandbox_eval(sb, "(say 42) (say 'cat) (say 2.5) (say (make-string 400 #\\é))", true));
        SUMMA_TEST_ASSERT(audio_count(sb) == 4u);
        SUMMA_TEST_ASSERT_EQ_STR("42", ops[0].text);
        SUMMA_TEST_ASSERT_EQ_STR("cat", ops[1].text);
        SUMMA_TEST_ASSERT_EQ_STR("2.5", ops[2].text);
        SUMMA_TEST_ASSERT(strlen(ops[3].text) == 254u); /* never half a character */

        /* Every instrument and drum on the shared list works by name. */
        SUMMA_TEST_ASSERT(qb_sandbox_eval(sb, "(note 'c4 1 'flute) (note 60 2 \"Steel-Drum\")", true));
        SUMMA_TEST_ASSERT(audio_count(sb) == 2u);
        SUMMA_TEST_ASSERT(ops[0].midi_note == 60 && near(ops[0].duration_sec, 1.0));
        SUMMA_TEST_ASSERT_EQ_STR("flute", ops[0].name);
        SUMMA_TEST_ASSERT_EQ_STR("steel-drum", ops[1].name);
        const size_t instruments  = qb_sfx_instrument_count();
        const size_t names        = instruments + qb_sfx_drum_count();
        char         source[2048] = {};
        size_t       used         = 0u;
        for (size_t i = 0u; i < names && used < sizeof(source); ++i) {
            const char* const name = i < instruments ? qb_sfx_instrument_name(i) : qb_sfx_drum_name(i - instruments);
            used += (size_t)snprintf(
                source + used, sizeof(source) - used, i < instruments ? "(note 'c4 1 '%s) " : "(drum '%s) ", name);
        }
        SUMMA_TEST_ASSERT_MSG(qb_sandbox_eval(sb, source, true), source);
        SUMMA_TEST_ASSERT(audio_count(sb) == names);
        for (size_t i = 0u; i < names; ++i)
            SUMMA_TEST_ASSERT_EQ_STR(i < instruments ? qb_sfx_instrument_name(i) : qb_sfx_drum_name(i - instruments),
                                     ops[i].name);

        qb_sandbox_clear_audio_ops(sb);
        SUMMA_TEST_ASSERT(audio_count(sb) == 0u);
        expect_error(sb, "(note 'c4 1 'kazoo)", "I don't know the instrument kazoo");
        expect_error(sb, "(note 'c4 1 'kazoo)", "steel-drum");
        expect_error(sb, "(note 'c4 1 7)", "(note 'c4 1 'flute)");
        expect_error(sb, "(note 'c4 'flute)", "(note 'c4 1 'flute)");
        expect_error(sb, "(drum 'kazoo)", "cowbell");
        expect_error(sb, "(note 'h4)", "(note 'c4)");
        expect_error(sb, "(note \"c\")", "(note 'c4)");
        expect_error(sb, "(drum 'kazoo)", "bongo");
        SUMMA_TEST_ASSERT(audio_count(sb) == 0u);
    }
}

static void test_logic_gates(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        expect(sb, "(gate-count)", "0"); /* not the kernel's example circuit */
        expect(sb,
               "(gate-reset!)"
               "(define a (gate-add \"INPUT\" 0 0)) (define b (gate-add 'input 0 100))"
               "(define sum (gate-add \"XOR\" 100 0)) (define carry (gate-add \"AND\" 100 100))"
               "(gate-wire a sum 0) (gate-wire b sum 1) (gate-wire a carry 0) (gate-wire b carry 1)"
               "(define (add x y) (gate-set a x) (gate-set b y) (gate-tick) (list (gate-out sum) (gate-out carry)))"
               "(list a b sum carry (gate-count))",
               "(0 1 2 3 4)");
        expect(sb, "(add #f #f)", "(#f #f)");
        expect(sb, "(add #f #t)", "(#t #f)");
        expect(sb, "(add #t #f)", "(#t #f)");
        expect(sb, "(add #t #t)", "(#f #t)");

        size_t                             n     = 0u;
        const QbSandboxGateSnapshot* const gates = qb_sandbox_logic_gates(sb, &n);
        SUMMA_TEST_ASSERT(n == 4u);
        SUMMA_TEST_ASSERT_EQ_STR("INPUT", gates[1].kind);
        SUMMA_TEST_ASSERT(gates[1].id == 1 && near(gates[1].y, 100.0) && gates[1].value);
        SUMMA_TEST_ASSERT_EQ_STR("AND", gates[3].kind);
        SUMMA_TEST_ASSERT(gates[3].value && !gates[2].value);

        expect(sb, "(list (gate-wire 0 99 0) (gate-wire 0 2 5) (gate-set -1 #t) (gate-out 1e10))", "(#f #f #f #f)");
        expect_error(sb, "(gate-add \"BANANA\" 0 0)", "BANANA");
        SUMMA_TEST_ASSERT(gate_count(sb) == 4u);

        expect(sb, "(gate-reset!) (gate-add 'output 0 0)", "0");
        SUMMA_TEST_ASSERT(gate_count(sb) == 1u);
        expect(sb, "(gate-reset!) (list (gate-tick) (gate-tick 3) (gate-tick 1000))", "(1 4 68)");
        expect_error(sb, "(let loop () (gate-add 'not 0 0) (loop))", "gate");
        SUMMA_TEST_ASSERT(gate_count(sb) <= 128u);
    }
}

static void check_color(QbSandbox* sb, const char* color, uint8_t r, uint8_t g, uint8_t b) {
    char source[128];
    snprintf(source, sizeof(source), "(clear) (color %s) (dot 1)", color);
    expect(sb, source, nullptr);
    size_t                  n  = 0u;
    const QbTurtleOp* const op = qb_sandbox_turtle_ops(sb, &n);
    SUMMA_TEST_ASSERT_MSG(n == 1u && op->r == r && op->g == g && op->b == b && op->a == 255u, color);
}

static void test_colors(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        check_color(sb, "\"#ff8800\"", 255u, 136u, 0u);
        check_color(sb, "'(10 20 30)", 10u, 20u, 30u);
        check_color(sb, "10 20 999", 10u, 20u, 255u);
        check_color(sb, "\"red\"", 255u, 0u, 0u);
        static const char* const names[] = {"teal",
                                            "terracotta",
                                            "plum",
                                            "ochre",
                                            "sage",
                                            "sky",
                                            "ink",
                                            "coral",
                                            "gold",
                                            "indigo",
                                            "rose",
                                            "olive",
                                            "paper"};
        for (size_t i = 0u; i < sizeof(names) / sizeof(names[0]); ++i) {
            char source[64];
            snprintf(source, sizeof(source), "(color \"%s\") (color '%s)", names[i], names[i]);
            expect(sb, source, nullptr);
        }
        expect_error(sb, "(color \"blurple-ish\")", "blurple-ish");
        expect_error(sb, "(color '(1 2))", "(color");
    }
}

static void test_error_recovery(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        expect_error(sb, "(+ 1", "");
        expect_error(sb, "nope", "nope");
        expect_error(sb, "(gate-add 'nope 0 0)", "nope");
        expect_error(sb, "(car '())", "");
        expect_error(sb, "(error \"custom trouble\")", "custom trouble");
        SUMMA_TEST_ASSERT(!qb_sandbox_eval(sb, nullptr, false));
        expect(sb, "(guard (e (#t 'caught)) (fd 'x))", "caught");
    }
}

static void test_reset(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        expect(sb, "(define x 1) (define (fd n) 'broken) (pu) (goto 5 6) (rt 30) (dot 1) (drum 'kick)", nullptr);
        expect(sb, "(color \"red\") (gate-add 'and 0 0) (display \"text\")", nullptr);
        SUMMA_TEST_ASSERT(qb_sandbox_reset(sb));
        const QbSandboxStatus* const st = qb_sandbox_status(sb);
        SUMMA_TEST_ASSERT(st->ok && st->pen_down && near(st->turtle_heading_deg, -90.0));
        SUMMA_TEST_ASSERT(near(st->turtle_x, 0.0) && near(st->turtle_y, 0.0));
        SUMMA_TEST_ASSERT_EQ_STR("", st->result);
        SUMMA_TEST_ASSERT_EQ_STR("", st->stdout_text);
        SUMMA_TEST_ASSERT(turtle_count(sb) == 0u && audio_count(sb) == 0u && gate_count(sb) == 0u);
        expect_error(sb, "x", "x");
        expect(sb, "(fd 10)", nullptr);
        size_t                  n  = 0u;
        const QbTurtleOp* const op = qb_sandbox_turtle_ops(sb, &n);
        SUMMA_TEST_ASSERT(n == 1u && op->r != 255u);
    }
}

/* Kid programs must not reach files, the environment, stdin, or the host's own drawing and audio. */
static void test_containment(void) {
    char        path[1024];
    const char* base = getenv("TEST_TMPDIR");
    snprintf(path, sizeof(path), "%s/qb_sandbox_%ld.scm", base ? base : "/tmp", (long)getpid());
    FILE* const f = fopen(path, "wb");
    SUMMA_TEST_ASSERT_NOT_NULL(f);
    if (!f)
        return;
    fputs("(define leaked 1)\n", f);
    fclose(f);

    static const struct {
        const char* source;
        const char* needle;
    } attempts[] = {
        {"(delete-file \"%s\")", "computer"},
        {"(open-output-file \"%s\")", "computer"},
        {"(open-input-file \"%s\")", "computer"},
        {"(call-with-output-file \"%s\" (lambda (p) (write 1 p)))", "computer"},
        {"(with-output-to-file \"%s\" (lambda () (write 1)))", "computer"},
        {"(file-exists? \"%s\")", "computer"},
        {"(load \"%s\")", "computer"},
        {"(include \"%s\")", "computer"},
        {"((lambda () (include \"%s\") leaked))", "computer"},
        {"(import (scheme file)) (delete-file \"%s\")", "computer"},
        {"(import (rename (scheme file) (delete-file df))) (df \"%s\")", "df"},
        {"(define-library (x) (import (scheme base) (scheme file)) (begin (delete-file \"%s\")))", "computer"},
        {"(eval '(delete-file \"%s\") (environment '(scheme file)))", "computer"},
        {"(eval '(delete-file \"%s\") (interaction-environment))", "computer"},
        {"(eval '(load \"%s\") (scheme-report-environment 5))", "computer"},
        {"(km/load-texture \"%s\")", "computer"},
        {"(get-environment-variable \"HOME%s\")", "computer"},
        {"(command-line) \"%s\"", "computer"},
        {"(km/host-call \"x\" \"%s\")", "computer"},
        {"(read-line) \"%s\"", "not an open input port"},
        {"(read-char (current-input-port)) \"%s\"", "not an open input port"},
    };
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        for (size_t i = 0u; i < sizeof(attempts) / sizeof(attempts[0]); ++i) {
            char source[2048];
            snprintf(source, sizeof(source), attempts[i].source, path);
            expect_error(sb, source, attempts[i].needle);
        }
        /* String ports are fine. */
        expect(sb, "(read-line (open-input-string \"hello\"))", "\"hello\"");
    }
    char        text[64] = {};
    FILE* const again    = fopen(path, "rb");
    SUMMA_TEST_ASSERT_NOT_NULL(again);
    if (again) {
        SUMMA_TEST_ASSERT_NOT_NULL(fgets(text, sizeof(text), again));
        fclose(again);
    }
    SUMMA_TEST_ASSERT_EQ_STR("(define leaked 1)\n", text);
    unlink(path);
}

/* ── The trace ───────────────────────────────────────────────────────────── */

static size_t step_count(const QbSandbox* sb) {
    size_t n = 0u;
    (void)qb_sandbox_steps(sb, &n);
    return n;
}

/* Runs `source` and requires steps with exactly these spans, written "line:col-line:col" and joined by spaces. */
static void expect_steps(QbSandbox* sb, const char* source, bool ok, const char* want) {
    SUMMA_TEST_ASSERT(qb_sandbox_eval(sb, source, true) == ok);
    size_t                     n        = 0u;
    const QbSandboxStep* const steps    = qb_sandbox_steps(sb, &n);
    char                       got[512] = {};
    size_t                     len      = 0u;
    for (size_t i = 0u; i < n && len < sizeof(got); ++i) {
        const QbSandboxStep* const s = &steps[i];

        char span[64] = "none";
        if (s->has_span)
            snprintf(span, sizeof(span), "%u:%u-%u:%u", s->start_line, s->start_col, s->end_line, s->end_col);
        len += (size_t)snprintf(got + len, sizeof(got) - len, "%s%s", i > 0u ? " " : "", span);
    }
    if (strcmp(want, got) != 0)
        fprintf(stderr, "%s\n  -> %s\n", source, got);
    SUMMA_TEST_ASSERT_EQ_STR(want, got);
}

static void expect_spans(QbSandbox* sb, const char* source, const char* want) {
    expect_steps(sb, source, true, want);
}

static void test_trace_order_and_spans(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        expect_spans(sb,
                     "(define side 10)\n"
                     "(repeat 2\n"
                     "  (lambda ()\n"
                     "    (repeat 2 (lambda () (forward side)))\n"
                     "    (if (> side 5)\n"
                     "        (note 60)\n"
                     "        (drum 'kick))))",
                     "1:1-1:17 "
                     "4:26-4:40 4:26-4:40 5:5-7:22 6:9-6:18 "
                     "4:26-4:40 4:26-4:40 5:5-7:22 6:9-6:18");

        /* Each step knows what it made. */
        size_t                     n     = 0u;
        const QbSandboxStep* const steps = qb_sandbox_steps(sb, &n);
        SUMMA_TEST_ASSERT(steps[0].draw_start == 0u && steps[0].draw_end == 0u);
        SUMMA_TEST_ASSERT(steps[1].draw_start == 0u && steps[1].draw_end == 1u);
        SUMMA_TEST_ASSERT(steps[2].draw_start == 1u && steps[2].draw_end == 2u);
        SUMMA_TEST_ASSERT(steps[3].draw_start == steps[3].draw_end && steps[3].audio_start == steps[3].audio_end);
        SUMMA_TEST_ASSERT(steps[4].audio_start == 0u && steps[4].audio_end == 1u);
        SUMMA_TEST_ASSERT(steps[8].audio_start == 1u && steps[8].audio_end == 2u);

        expect_spans(sb, "(gate-add \"IN\" 1 2) (gate-count)", "1:1-1:20 1:21-1:33");
        SUMMA_TEST_ASSERT(steps[0].logic_start == 0u && steps[0].logic_end == 1u);
        SUMMA_TEST_ASSERT(steps[1].logic_start == 1u && steps[1].logic_end == 1u);
    }
}

static void test_trace_forms(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        /* Nothing from the prelude, and nothing for plain arithmetic. */
        expect_spans(sb, "(import (scheme base)) (repeat 1000 (lambda () 1)) (+ 1 2)", "");
        expect_spans(sb, "(define x 1)\n(set! x 2)", "1:1-1:13 2:1-2:11");
        expect_spans(sb, "(cond (#f 1) (else 2))", "1:1-1:23");
        expect_spans(sb, "(case 1 ((1) 2))", "1:1-1:17");
        expect_spans(sb, "(when #t 1)\n(unless #t 1)", "1:1-1:12 2:1-2:14");
        /* An argument happens before the call that needs it. */
        expect_spans(sb, "(forward (begin (pen-up) 5))", "1:17-1:25 1:1-1:29");
        /* A definition at the start of a body counts too. */
        expect_spans(sb, "(define (f)\n  (define y 1)\n  (dot y))\n(f)", "1:1-3:11 2:3-2:15 3:3-3:10");
        /* With no call of its own on the page, a step belongs to the form that led to it. */
        expect_spans(sb, "(f)", "1:1-1:4");
        expect_spans(sb, "(repeat 2 pen-up)", "1:1-1:18 1:1-1:18");
        expect_spans(sb, "(for-each forward '(1 2))", "1:1-1:26 1:1-1:26");
        /* A program that stops keeps the steps it reached. */
        SUMMA_TEST_ASSERT(!qb_sandbox_eval(sb, "(dot 1) (dot 'big) (dot 2)", true));
        SUMMA_TEST_ASSERT(step_count(sb) == 2u);
        SUMMA_TEST_ASSERT(qb_sandbox_reset(sb) && step_count(sb) == 0u);
    }
}

/* Runs `source` and requires steps whose repeat passes and answers read like "1/2 yes", joined by commas. */
static void expect_passes(QbSandbox* sb, const char* source, const char* want) {
    static const char* const answers[] = {"", " yes", " no"};
    (void)qb_sandbox_eval(sb, source, true);
    size_t                     n        = 0u;
    const QbSandboxStep* const steps    = qb_sandbox_steps(sb, &n);
    char                       got[512] = {};
    size_t                     len      = 0u;
    for (size_t i = 0u; i < n && len < sizeof(got); ++i) {
        const QbSandboxStep* const s = &steps[i];
        len += (size_t)snprintf(
            got + len, sizeof(got) - len, "%s%u/%u%s", i > 0u ? "," : "", s->pass, s->passes, answers[s->answer]);
    }
    SUMMA_TEST_ASSERT_EQ_STR(want, got);
}

static void test_passes_and_answers(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        expect_passes(sb,
                      "(define x 0)"
                      "(repeat 2 (lambda ()"
                      "  (if (= x 0) (dot 1) (dot 2))"
                      "  (repeat 3 (lambda () (dot 3)))"
                      "  (set! x 1)))"
                      "(dot 4)",
                      "0/0,1/2 yes,1/2,1/3,2/3,3/3,1/2,2/2 no,2/2,1/3,2/3,3/3,2/2,0/0");
        /* A condition may itself take steps before its answer is known. */
        expect_passes(sb, "(if (begin (pen-up) #f) (dot 1))", "0/0 no,0/0");
        /* What was asked matters, and not whether the steps inside happened. */
        expect_passes(sb, "(when #t 1) (when #f 1) (unless #t 1) (unless #f 1)", "0/0 yes,0/0 no,0/0 yes,0/0 no");
        expect_passes(sb, "(cond (#f 1) (#t 2)) (cond (#f 1) (else 2)) (cond (#f 1))", "0/0 yes,0/0 no,0/0 no");
        expect_passes(sb, "(case 1 ((1) 2)) (repeat 1.5 (lambda () (dot 1)))", "0/0,1/2,2/2");
        /* Leaving a repeat early does not leave its pass behind. */
        expect_passes(sb, "(call/cc (lambda (out) (repeat 5 (lambda () (dot 1) (out 1))))) (dot 2)", "1/5,0/0");
        expect_error(sb, "(%pass 1 2)", "Programs here can't use files or the rest of the computer");
    }
}

static void test_the_failing_step_comes_last(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        expect_steps(sb, "(dot 1) (dot 'big) (dot 2)", false, "1:1-1:8 1:9-1:19");
        expect_steps(sb, "(dot 1)\n  (foo 2)", false, "1:1-1:8 2:3-2:10");
        expect_steps(sb, "(define x (car 5))", false, "1:1-1:19 1:11-1:18");
        expect_steps(sb, "(if nope 1 2)", false, "1:1-1:14");
        expect_steps(sb, "(define (f n) (car n))\n(repeat 2 (lambda () (f 1)))", false, "1:1-1:23 1:15-1:22");
        /* No form is to blame when the text cannot be read, or when all is well. */
        expect_steps(sb, "(dot 1) (dot", false, "none");
        expect_steps(sb, "(dot 1) (+ 1 2)", true, "1:1-1:8");
        /* It is there even after a trace that is full. */
        (void)qb_sandbox_eval(sb, "(let loop () (pen-up) (loop))", true);
        size_t                     n     = 0u;
        const QbSandboxStep* const steps = qb_sandbox_steps(sb, &n);
        SUMMA_TEST_ASSERT(n == QB_SANDBOX_MAX_STEPS + 1u && steps[n - 1u].has_span);
    }
}

static void test_spans_count_characters(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        expect_spans(sb, "(say \"\u00e9\u00e9\") (dot 1)\n(say \"\u00e9\")", "1:1-1:11 1:12-1:19 2:1-2:10");
    }
}

static void test_turtle_at_a_step(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        expect(sb, "(turn-right 90) (forward 10)", nullptr);
        expect(sb, "(forward 5) (turn-right 90) (home)", nullptr);
        QbTurtlePose pose = qb_sandbox_turtle_at(sb, 0u);
        SUMMA_TEST_ASSERT(near(pose.x, 10.0) && near(pose.heading_deg, 0.0));
        pose = qb_sandbox_turtle_at(sb, 1u);
        SUMMA_TEST_ASSERT(near(pose.x, 15.0) && near(pose.heading_deg, 0.0));
        pose = qb_sandbox_turtle_at(sb, 2u);
        SUMMA_TEST_ASSERT(near(pose.x, 15.0) && near(pose.heading_deg, 90.0));
        pose = qb_sandbox_turtle_at(sb, 99u);
        SUMMA_TEST_ASSERT(near(pose.x, 0.0) && near(pose.heading_deg, -90.0));
        /* Past the end of a full trace it is where the program left it. */
        expect(sb, "(do ((i 0 (+ i 1))) ((= i 5000)) (pen-up)) (goto 7 8)", nullptr);
        pose = qb_sandbox_turtle_at(sb, QB_SANDBOX_MAX_STEPS);
        SUMMA_TEST_ASSERT(near(pose.x, 7.0) && near(pose.y, 8.0));
    }
}

static size_t shown_after(const QbSandbox* sb, size_t steps, const QbTurtleOp** out) {
    size_t n = 0u;
    *out     = qb_sandbox_turtle_ops_at(sb, steps, &n);
    return n;
}

static void test_drawing_at_a_step(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        const QbTurtleOp* ops = nullptr;
        expect(sb, "(dot 1)", nullptr);
        expect(sb, "(dot 2) (clear) (dot 3) (dot 4)", nullptr);
        SUMMA_TEST_ASSERT(shown_after(sb, 0u, &ops) == 1u && near(ops[0].radius, 1.0));
        SUMMA_TEST_ASSERT(shown_after(sb, 1u, &ops) == 2u && near(ops[1].radius, 2.0));
        SUMMA_TEST_ASSERT(shown_after(sb, 2u, &ops) == 0u);
        SUMMA_TEST_ASSERT(shown_after(sb, 3u, &ops) == 1u && near(ops[0].radius, 3.0));
        SUMMA_TEST_ASSERT(shown_after(sb, 4u, &ops) == 2u && turtle_count(sb) == 2u);
        SUMMA_TEST_ASSERT(shown_after(sb, 99u, &ops) == 2u);
        expect(sb, "(dot 5)", nullptr);
        SUMMA_TEST_ASSERT(shown_after(sb, 0u, &ops) == 2u && near(ops[0].radius, 3.0));
    }
}

static void test_trace_limit(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        expect(sb, "(do ((i 0 (+ i 1))) ((= i 4096)) (pen-down))", nullptr);
        SUMMA_TEST_ASSERT(step_count(sb) == QB_SANDBOX_MAX_STEPS && !qb_sandbox_status(sb)->truncated_trace);
        expect(sb, "(do ((i 0 (+ i 1))) ((= i 4097)) (pen-down)) (dot 1) (note 60)", nullptr);
        SUMMA_TEST_ASSERT(step_count(sb) == QB_SANDBOX_MAX_STEPS && qb_sandbox_status(sb)->truncated_trace);
        SUMMA_TEST_ASSERT(turtle_count(sb) == 1u);

        /* The most drawing that can be kept: a full page, a full trace, and full pages after it. */
        expect(sb, "(clear) (do ((i 0 (+ i 1))) ((= i 5000)) (dot 1))", nullptr);
        expect(sb,
               "(define (fill n) (do ((i 0 (+ i 1))) ((= i n)) (dot 2)))"
               "(clear) (fill 5000) (clear) (fill 5000) (clear) (fill 5000) (clear) (fill 4096)",
               nullptr);
        SUMMA_TEST_ASSERT(turtle_count(sb) == QB_SANDBOX_MAX_DRAW_OPS && !qb_sandbox_status(sb)->truncated_draw);
        const QbTurtleOp* ops = nullptr;
        SUMMA_TEST_ASSERT(shown_after(sb, 0u, &ops) == QB_SANDBOX_MAX_DRAW_OPS && near(ops[4095].radius, 1.0));

        expect(sb, "(clear) (dot 1)", nullptr);
        SUMMA_TEST_ASSERT(!qb_sandbox_status(sb)->truncated_trace && turtle_count(sb) == 1u);
        expect_error(sb, "(let loop () (pen-up) (loop))", "This program ran for too long, so I stopped it");
    }
}

static void test_draw_calls(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        const QbSandboxStatus* const st = qb_sandbox_status(sb);
        expect(sb, "(define (draw size) size)", nullptr);
        SUMMA_TEST_ASSERT(!qb_sandbox_has_draw(sb));
        expect(sb, "(define (draw . sizes) sizes)", nullptr);
        SUMMA_TEST_ASSERT(!qb_sandbox_has_draw(sb));
        expect(sb, "(define draw 5)", nullptr);
        SUMMA_TEST_ASSERT(!qb_sandbox_has_draw(sb) && qb_sandbox_defined_draw(sb));
        expect(sb, "(define (draw) 1) (exit)", nullptr);
        SUMMA_TEST_ASSERT(!qb_sandbox_has_draw(sb));

        expect(sb,
               "(define n 0)\n(display \"once\")\n(forward 5) (color \"teal\") (pen-up)\n"
               "(define (draw)\n  (set! n (+ n 1))\n  (display n)\n  (dot n) (pen-up) (forward 9) (color \"rose\"))\n"
               "n",
               "0");
        SUMMA_TEST_ASSERT(qb_sandbox_has_draw(sb) && qb_sandbox_defined_draw(sb) && turtle_count(sb) == 1u);
        for (int i = 1; i <= 3; ++i) {
            SUMMA_TEST_ASSERT(qb_sandbox_call_draw(sb, false));
            size_t                  count = 0u;
            const QbTurtleOp* const ops   = qb_sandbox_turtle_ops(sb, &count);
            SUMMA_TEST_ASSERT(count == 1u && near(ops[0].radius, i) && near(ops[0].x0, 0.0) && near(ops[0].y0, 0.0));
            SUMMA_TEST_ASSERT(ops[0].r == 45u && ops[0].g == 48u); /* ink */
            char want[16];
            snprintf(want, sizeof(want), "once%d", i);
            SUMMA_TEST_ASSERT(strcmp(st->stdout_text, want) == 0 && strcmp(st->result, "0") == 0);
        }
        /* The steps are the call's own, and they say where in the program they are. */
        const QbSandboxStep* const steps = qb_sandbox_steps(sb, nullptr);
        SUMMA_TEST_ASSERT(step_count(sb) == 5u);
        SUMMA_TEST_ASSERT(steps[0].start_line == 5u && steps[0].start_col == 3u && steps[0].end_col == 19u);
        SUMMA_TEST_ASSERT(steps[1].start_line == 7u && steps[1].start_col == 3u);

        expect(sb, "(set! n 40)", nullptr);
        SUMMA_TEST_ASSERT(qb_sandbox_has_draw(sb) && !qb_sandbox_defined_draw(sb));
        SUMMA_TEST_ASSERT(qb_sandbox_reset(sb) && !qb_sandbox_has_draw(sb) && !qb_sandbox_defined_draw(sb));
    }
}

static void test_draw_calls_that_fail(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        const QbSandboxStatus* const st = qb_sandbox_status(sb);
        expect(sb, "(define (draw)\n  (dot 1)\n  (car 5))", nullptr);
        SUMMA_TEST_ASSERT(!qb_sandbox_call_draw(sb, false) && !st->ok && st->error_text[0] != '\0');
        const QbSandboxStep* const steps = qb_sandbox_steps(sb, nullptr);
        SUMMA_TEST_ASSERT(step_count(sb) == 2u && steps[1].start_line == 3u && steps[1].start_col == 3u);

        expect(sb, "(define (draw) (pen-up) (draw))", nullptr);
        SUMMA_TEST_ASSERT(!qb_sandbox_call_draw(sb, false) && strstr(st->error_text, "too long"));

        expect(sb, "(define (draw) (dot 1) (exit) (dot 2))", nullptr);
        SUMMA_TEST_ASSERT(qb_sandbox_call_draw(sb, false) && turtle_count(sb) == 1u && !qb_sandbox_has_draw(sb));
        expect(sb, "5", "5");
    }
}

/* The limit on events is for each call, and forms that macros made do not take the place of others. */
static void test_many_draw_calls(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        expect(sb,
               "(define-syntax twice (syntax-rules () ((_ x) (begin x x))))\n"
               "(define n 0)\n"
               "(define (draw)\n"
               "  (do ((i 0 (+ i 1))) ((= i 2000)) (set! n (+ n 1)))\n"
               "  (twice (dot 1)))",
               nullptr);
        for (int i = 0; i < 300; ++i)
            SUMMA_TEST_ASSERT(qb_sandbox_call_draw(sb, false));
        size_t                     count = 0u;
        const QbSandboxStep* const steps = qb_sandbox_steps(sb, &count);
        SUMMA_TEST_ASSERT(count == 2002u && turtle_count(sb) == 2u && steps[0].start_line == 4u);
        SUMMA_TEST_ASSERT(steps[2001].start_line == 5u);
        expect(sb, "n", "600000");
    }
}

static void test_muted_draw_calls(void) {
    SUMMA_TEST_SCOPED_VALUE(SandboxPtr, sb, sandbox_make(), qb_sandbox_destroy) {
        size_t sounds = 0u;
        expect(sb, "(note 60) (define (draw) (note 62) (note 64))", nullptr);
        SUMMA_TEST_ASSERT(qb_sandbox_call_draw(sb, true));
        (void)qb_sandbox_audio_ops(sb, &sounds);
        SUMMA_TEST_ASSERT(sounds == 1u && !qb_sandbox_status(sb)->truncated_audio);
        SUMMA_TEST_ASSERT(qb_sandbox_call_draw(sb, false));
        SUMMA_TEST_ASSERT(qb_sandbox_audio_ops(sb, &sounds)->midi_note == 62 && sounds == 2u);
    }
}

int main(int argc, char** argv) {
    summa_test_begin("qb_sandbox", argc, argv);
    SUMMA_TEST_RUN(test_scheme_programs);
    SUMMA_TEST_RUN(test_turtle);
    SUMMA_TEST_RUN(test_turtle_aliases);
    SUMMA_TEST_RUN(test_random_between);
    SUMMA_TEST_RUN(test_limits);
    SUMMA_TEST_RUN(test_music_and_speech);
    SUMMA_TEST_RUN(test_logic_gates);
    SUMMA_TEST_RUN(test_colors);
    SUMMA_TEST_RUN(test_error_recovery);
    SUMMA_TEST_RUN(test_reset);
    SUMMA_TEST_RUN(test_containment);
    SUMMA_TEST_RUN(test_trace_order_and_spans);
    SUMMA_TEST_RUN(test_trace_forms);
    SUMMA_TEST_RUN(test_passes_and_answers);
    SUMMA_TEST_RUN(test_the_failing_step_comes_last);
    SUMMA_TEST_RUN(test_spans_count_characters);
    SUMMA_TEST_RUN(test_turtle_at_a_step);
    SUMMA_TEST_RUN(test_drawing_at_a_step);
    SUMMA_TEST_RUN(test_trace_limit);
    SUMMA_TEST_RUN(test_draw_calls);
    SUMMA_TEST_RUN(test_draw_calls_that_fail);
    SUMMA_TEST_RUN(test_many_draw_calls);
    SUMMA_TEST_RUN(test_muted_draw_calls);
    return summa_test_end();
}
