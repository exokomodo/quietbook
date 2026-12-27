/* Drives the real cartridge with real key, mouse, and text input, one frame at a time. */
#define _POSIX_C_SOURCE 200809L
#define _DARWIN_C_SOURCE /* macOS hides mkdtemp in strict POSIX mode */
#define SUMMA_TEST_IMPLEMENTATION
#include <math.h>
#include <quietbook/qb_host.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <summa/test/test.h>
#include <unistd.h>

typedef QbHost* HostPtr;

static char g_root[512];     /* a new one for each test */
static char g_runfiles[512]; /* holds _main/ */

static void add_library_path(QbHost* host, const char* path) {
    char full[1024];
    snprintf(full, sizeof(full), "%s/%s", g_runfiles, path);
    if (access(full, R_OK) == 0)
        (void)km_cartridge_add_library_path(host->ui_cart, full);
}

static HostPtr shell_make(const char* room, bool littles) {
    QbHostConfig cfg = qb_host_config_default();
    cfg.headless     = true;
    cfg.kiosk        = true;
    cfg.littles      = littles;
    cfg.initial_room = room;
    cfg.data_dir     = g_root;
    cfg.usb_pack_dir = g_root;
    char    err[512] = {};
    char    path[1024];
    QbHost* host = nullptr;
    SUMMA_TEST_ASSERT_MSG(qb_host_create(&host, &cfg, err, sizeof(err)), err);
    add_library_path(host, "_main/quietbook/lib");
    add_library_path(host, "summa+/simplogic/lib");
    add_library_path(host, "_main/third_party/summa/simplogic/lib");
    snprintf(path, sizeof(path), "%s/_main/quietbook/cartridges/quietbook/main.scm", g_runfiles);
    SUMMA_TEST_ASSERT_MSG(km_cartridge_load_file(host->ui_cart, path, err, sizeof(err)), err);
    return host;
}

#define WITH_SHELL(name, room, littles) \
    SUMMA_TEST_SCOPED_VALUE(HostPtr, name, shell_make(room, littles), qb_host_destroy)

static void new_data_dir(void) {
    const char* const tmp = getenv("TEST_TMPDIR");
    snprintf(g_root, sizeof(g_root), "%.400s/qb_shell.XXXXXX", tmp ? tmp : "/tmp");
    SUMMA_TEST_ASSERT(mkdtemp(g_root) != nullptr);
}

/* ── Input ───────────────────────────────────────────────────────────────── */

static void frame(QbHost* host) {
    char err[512] = {};
    SUMMA_TEST_ASSERT_MSG(km_cartridge_step(host->ui_cart, 1.0f / 60.0f, false, err, sizeof(err)), err);
    qb_host_drain_sandbox(host, 1.0 / 60.0);
}

static void key_down(QbHost* host, int key) {
    host->engine.input.keys_pressed[key] = true;
    host->engine.input.keys_down[key]    = true;
}

static void text(QbHost* host, const char* typed) {
    KmInputState* const in = &host->engine.input;
    snprintf(in->text_input, sizeof(in->text_input), "%s", typed);
    in->text_len = strlen(in->text_input);
}

/* A printable key also types itself, as SDL reports it. */
static void press(QbHost* host, int key) {
    const char typed[2] = {(char)key, '\0'};
    key_down(host, key);
    if (key >= 32 && key < 127)
        text(host, typed);
    frame(host);
    host->engine.input.keys_down[key] = false;
    frame(host);
}

static void click(QbHost* host, float x, float y) {
    KmInputState* const in           = &host->engine.input;
    in->mouse_x                      = x;
    in->mouse_y                      = y;
    in->mouse_pressed[KM_MOUSE_LEFT] = true;
    in->mouse_down[KM_MOUSE_LEFT]    = true;
    frame(host);
    in->mouse_released[KM_MOUSE_LEFT] = true;
    in->mouse_down[KM_MOUSE_LEFT]     = false;
    frame(host);
    frame(host);
}

/* The last thing drawn that says exactly this, or null. The menus are drawn last. */
static const KmDrawCmd* find_text(const QbHost* host, const char* label) {
    const KmDrawList* const dl = &host->engine.draw;
    for (size_t i = dl->count; i > 0u; --i) {
        const KmDrawCmd* const cmd = &dl->cmds[i - 1u];
        if (cmd->kind == KM_CMD_TEXT && cmd->as.text.len == strlen(label) &&
            memcmp(dl->str_buf + cmd->as.text.offset, label, cmd->as.text.len) == 0)
            return cmd;
    }
    return nullptr;
}

static bool shows(const QbHost* host, const char* label) {
    return find_text(host, label) != nullptr;
}

static size_t count_circles(const QbHost* host) {
    size_t n = 0u;
    for (size_t i = 0u; i < host->engine.draw.count; ++i)
        n += host->engine.draw.cmds[i].kind == KM_CMD_CIRCLE;
    return n;
}

static void click_left_of(QbHost* host, const char* label, float distance) {
    const KmDrawCmd* const cmd = find_text(host, label);
    SUMMA_TEST_ASSERT_MSG(cmd != nullptr, label);
    if (cmd)
        click(host, cmd->as.text.x + 2.0f - distance, cmd->as.text.y + 2.0f);
}

static void click_text(QbHost* host, const char* label) {
    click_left_of(host, label, 0.0f);
}

/* Art's see-through tile at the brush. */
static bool shows_art_preview(const QbHost* host) {
    const KmDrawList* const dl = &host->engine.draw;
    for (size_t i = 0u; i < dl->count; ++i) {
        const KmDrawCmd* const cmd = &dl->cmds[i];
        if (cmd->kind == KM_CMD_RECT && cmd->color.a < 255 && cmd->as.rect.rect.w == 40.0f &&
            cmd->as.rect.rect.h == 40.0f)
            return true;
    }
    return false;
}

/* ── What the shell reports ──────────────────────────────────────────────── */

static bool state_has(const QbHost* host, const char* want) {
    char* const dron  = km_engine_snapshot_dron(&host->engine, true, nullptr);
    const bool  found = dron && strstr(dron, want);
    if (!found)
        fprintf(stderr, "wanted %s in %s\n", want, dron ? dron : "nothing");
    free(dron);
    return found;
}

#define IN_ROOM(host, name) SUMMA_TEST_ASSERT(state_has(host, ":room \"" name "\""))
#define SUMMARY(host, part) SUMMA_TEST_ASSERT(state_has(host, part))
#define SWITCHER(host) shows(host, "Where to?")
#define MENU(host) shows(host, "Parent Menu")

#define NO_SCREEN "No-Screen Music (screen goes dark, keys still play)"
#define MESSAGE(host)                                                             \
    (shows(host, "Screen resting") && shows(host, "The keys still play music") && \
     shows(host, "Parents: press F10 to turn the screen back on"))

/* ── Tests ───────────────────────────────────────────────────────────────── */

static void test_switcher(void) {
    new_data_dir();
    WITH_SHELL(host, "art", false) {
        frame(host);
        IN_ROOM(host, "art");
        SUMMARY(host, ":profile \"explorer\"");
        SUMMARY(host, ":littles #f");
        SUMMARY(host, ":write-enabled #f");
        SUMMARY(host, "marks=0");
        SUMMA_TEST_ASSERT(!SWITCHER(host));

        press(host, KM_KEY_ESCAPE);
        SUMMA_TEST_ASSERT(SWITCHER(host) && shows(host, "Logic") && !shows(host, "Write"));
        press(host, 'q'); /* must not paint */
        press(host, '7'); /* no such tile */
        SUMMARY(host, "marks=0");
        press(host, KM_KEY_ESCAPE);
        SUMMA_TEST_ASSERT(!SWITCHER(host));
        IN_ROOM(host, "art");
        press(host, 'q');
        SUMMARY(host, "marks=1");

        press(host, '`');
        SUMMA_TEST_ASSERT(SWITCHER(host));
        press(host, '3');
        SUMMA_TEST_ASSERT(!SWITCHER(host));
        IN_ROOM(host, "play");
        SUMMARY(host, "kind=empty"); /* the 3 was not typed */

        press(host, KM_KEY_ESCAPE); /* arrows start at this room */
        press(host, KM_KEY_RIGHT);
        press(host, KM_KEY_RIGHT);
        press(host, KM_KEY_ENTER);
        IN_ROOM(host, "scheme");
        press(host, KM_KEY_ESCAPE);
        press(host, KM_KEY_UP);
        press(host, KM_KEY_ENTER);
        IN_ROOM(host, "art");
        SUMMARY(host, "marks=1");

        press(host, '`');
        click_text(host, "Logic");
        IN_ROOM(host, "logic");
    }
}

/* Kids see "Code". The room keeps the name scheme inside, so that saved work still loads. */
static void test_the_scheme_room_is_called_code(void) {
    static const char* const names[] = {"code", "scheme"};
    new_data_dir();
    for (size_t i = 0; i < 2u; ++i) {
        WITH_SHELL(host, names[i], false) {
            frame(host);
            IN_ROOM(host, "scheme");
            SUMMA_TEST_ASSERT(shows(host, "Code") && !shows(host, "Scheme"));
            press(host, KM_KEY_ESCAPE);
            press(host, '1');
            IN_ROOM(host, "art");
            press(host, KM_KEY_ESCAPE);
            SUMMA_TEST_ASSERT(shows(host, "Code") && !shows(host, "Scheme"));
            click_text(host, "Code");
            IN_ROOM(host, "scheme");
        }
    }
    WITH_SHELL(host, "blocks", false) {
        frame(host);
        SUMMA_TEST_ASSERT(shows(host, "Open in Code (E)"));
    }
}

/* Only comments in the libraries that draw may say "Scheme". */
static void test_no_library_draws_scheme(void) {
    static const char* const libraries[] = {"shell",          "profiles",
                                            "theme",          "tooltip",
                                            "guide",          "guide-pages",
                                            "guide-gates",    "room_art",
                                            "room_music",     "instrument-pictures",
                                            "room_play",      "play-pictures",
                                            "play-words",     "room_blocks",
                                            "room_scheme",    "function-catalog",
                                            "playback",       "room_logic",
                                            "logic-programs", "room_write"};
    for (size_t i = 0; i < sizeof(libraries) / sizeof(libraries[0]); ++i) {
        char path[1024];
        char line[1024];
        snprintf(path, sizeof(path), "%s/_main/quietbook/lib/quietbook/%s.sld", g_runfiles, libraries[i]);
        FILE* const f = fopen(path, "r");
        SUMMA_TEST_ASSERT_MSG(f != nullptr, path);
        while (f && fgets(line, sizeof(line), f)) {
            if (line[strspn(line, " ")] != ';')
                SUMMA_TEST_ASSERT_MSG(!strstr(line, "Scheme"), line);
        }
        if (f)
            fclose(f);
    }
}

/* Keys repeat while they are held. Neither the repeats nor the letters they type may reach the new room. */
static void test_held_keys_stay_out_of_the_new_room(void) {
    new_data_dir();
    WITH_SHELL(host, "art", false) {
        press(host, KM_KEY_ESCAPE);
        key_down(host, '3');
        text(host, "3");
        frame(host);
        IN_ROOM(host, "play");
        for (int i = 0; i < 3; ++i) {
            text(host, "3");
            frame(host);
        }
        SUMMARY(host, "kind=empty");
        host->engine.input.keys_down['3'] = false;
        frame(host);
        press(host, '3');
        SUMMARY(host, "kind=math");

        host->engine.input.mods = KM_MOD_CTRL | KM_MOD_SHIFT;
        for (int i = 0; i < 4; ++i) {
            key_down(host, 'p');
            frame(host);
            SUMMA_TEST_ASSERT(MENU(host));
        }
        host->engine.input.mods           = 0u;
        host->engine.input.keys_down['p'] = false;
        frame(host);
    }
}

static void test_blocks_graduate(void) {
    new_data_dir();
    WITH_SHELL(host, "blocks", false) {
        frame(host);
        IN_ROOM(host, "blocks");
        key_down(host, 'e');
        text(host, "e");
        frame(host);
        IN_ROOM(host, "scheme");
        SUMMARY(host, "starter=From Blocks");
        text(host, "e"); /* still held */
        frame(host);
        char out[256] = {};
        SUMMA_TEST_ASSERT(km_cartridge_eval(host->ui_cart,
                                            "(begin (import (quietbook room-scheme) (quietbook room-blocks))"
                                            "  (equal? (room-scheme-code (shell-room-state shell 'scheme))"
                                            "          (room-blocks-code (shell-room-state shell 'blocks))))",
                                            out,
                                            sizeof(out),
                                            nullptr,
                                            0u));
        SUMMA_TEST_ASSERT_MSG(strcmp(out, "#t") == 0, out);
        host->engine.input.keys_down['e'] = false;
        frame(host);
        SUMMARY(host, "last-ok=#t");
    }
}

/* ── The function catalog ────────────────────────────────────────────────── */

static void expect_ui(QbHost* host, const char* source, const char* want) {
    char       out[256] = {};
    char       err[512] = {};
    const bool ok       = km_cartridge_eval(host->ui_cart, source, out, sizeof(out), err, sizeof(err));
    SUMMA_TEST_ASSERT_MSG(ok, err);
    if (strcmp(out, want) != 0)
        fprintf(stderr, "%s gave %s, not %s\n", source, out, want);
    SUMMA_TEST_ASSERT(strcmp(out, want) == 0);
}

static size_t catalog_size(QbHost* host) {
    char out[32] = {};
    SUMMA_TEST_ASSERT(km_cartridge_eval(host->ui_cart,
                                        "(begin (import (quietbook function-catalog) (quietbook host))"
                                        "  (length function-catalog))",
                                        out,
                                        sizeof(out),
                                        nullptr,
                                        0u));
    return strtoul(out, nullptr, 10);
}

static void test_catalog_has_every_native(void) {
    new_data_dir();
    WITH_SHELL(host, "art", false) {
        SUMMA_TEST_ASSERT(catalog_size(host) > 0u);
        /* Every name in the categories that hold only natives, aliases included, and the native among the numbers. */
        expect_ui(host,
                  "(begin (define native-names (apply append (map (lambda (e)"
                  "    (if (or (member (function-category e) '(\"Draw\" \"Sound\" \"Circuits\"))"
                  "            (string=? (function-name e) \"random-between\"))"
                  "        (cons (function-name e) (function-aliases e)) '())) function-catalog))) #t)",
                  "#t");
        size_t count = 0u;
        for (const char* name; (name = qb_sandbox_native_name(count)); ++count) {
            char source[128];
            snprintf(source, sizeof(source), "(if (member \"%s\" native-names) #t \"%s\")", name, name);
            expect_ui(host, source, "#t");
        }
        char want[32];
        snprintf(want, sizeof(want), "%zu", count);
        expect_ui(host, "(length native-names)", want);
    }
}

static void test_catalog_examples_run(void) {
    new_data_dir();
    WITH_SHELL(host, "art", false) {
        const size_t count = catalog_size(host);
        for (size_t i = 0u; i < count; ++i) {
            char source[128];
            snprintf(
                source, sizeof(source), "(qb/sandbox-run! (function-example (list-ref function-catalog %zu)) #t)", i);
            expect_ui(host, source, "#t");
            qb_host_drain_sandbox(host, 1.0 / 60.0);
            const QbSandboxStatus* const st = qb_sandbox_status(host->sandbox);
            if (!st->ok)
                fprintf(stderr, "example %zu: %s\n", i, st->error_text);
            SUMMA_TEST_ASSERT(st->ok && !st->truncated_draw && !st->truncated_audio);
        }
    }
}

/* ── One program in Blocks and Code ──────────────────────────────────────── */

#define CODE_TEXT "(room-scheme-code (shell-room-state shell 'scheme))"
#define CODE_CURSOR "(room-scheme-cursor (shell-room-state shell 'scheme))"
#define CODE_TITLE "(room-scheme-title (shell-room-state shell 'scheme))"
#define BLOCKS "(room-blocks-blocks (shell-room-state shell 'blocks))"
#define BLOCKS_PLAYER "(room-blocks-player (shell-room-state shell 'blocks))"
#define CODE_PLAYER "(room-scheme-player (shell-room-state shell 'scheme))"
#define BLOCKS_TEXT "(room-blocks-code (shell-room-state shell 'blocks))"

static void import_rooms(QbHost* host) {
    expect_ui(host,
              "(begin (import (quietbook room-scheme) (quietbook room-blocks) (quietbook blocks-compiler) (quietbook "
              "playback)"
              "               (quietbook host)) #t)",
              "#t");
}

static void type_code(QbHost* host, const char* code) {
    char source[512];
    snprintf(source,
             sizeof(source),
             "(begin (room-scheme-load-code! (shell-room-state shell 'scheme) \"Mine\" \"%s\") #t)",
             code);
    expect_ui(host, source, "#t");
    frame(host);
}

static void go_to(QbHost* host, int number) {
    press(host, KM_KEY_ESCAPE);
    press(host, number);
}

static void test_one_program_there_and_back(void) {
    new_data_dir();
    WITH_SHELL(host, "blocks", false) {
        frame(host);
        import_rooms(host);
        press(host, KM_KEY_DOWN);
        press(host, 'e');
        IN_ROOM(host, "scheme");
        expect_ui(host, "(equal? " CODE_TEXT " " BLOCKS_TEXT ")", "#t");
        expect_ui(host, CODE_CURSOR, "(1 . 0)"); /* at the selected block */

        /* Edit the text, comment and all. */
        text(host, "(dot   9) ; hi ");
        frame(host);
        press(host, KM_KEY_ENTER);
        press(host, KM_KEY_UP);
        press(host, KM_KEY_F4);
        IN_ROOM(host, "blocks");
        SUMMARY(host, "(selected-index . 1)");
        expect_ui(host,
                  BLOCKS,
                  "((clear) (dot 9) (comment \" hi \") (color \"teal\") (repeat 4 ((forward 80) (turn-right 90))))");
        expect_ui(host, "(equal? " CODE_TEXT " " BLOCKS_TEXT ")", "#t");

        /* Nothing changed, so the text is exactly the same. */
        expect_ui(host, "(define exact " CODE_TEXT ")", "exact");
        press(host, 'e');
        IN_ROOM(host, "scheme");
        expect_ui(host, "(equal? " CODE_TEXT " exact)", "#t");
        press(host, KM_KEY_F4);

        press(host, KM_KEY_RIGHT);
        press(host, 'e');
        IN_ROOM(host, "scheme");
        expect_ui(host,
                  CODE_TEXT,
                  "\"(clear)\n(dot 11)\n; hi \n(color \"teal\")\n"
                  "(repeat 4 (lambda ()\n  (forward 80)\n  (turn-right 90)))\n\"");
        SUMMARY(host, "starter=From Blocks");
        frame(host);
        SUMMARY(host, "last-ok=#t");
        SUMMA_TEST_ASSERT(!shows(host, "Before Blocks"));
    }
}

static void test_switching_rooms_carries_nothing(void) {
    new_data_dir();
    WITH_SHELL(host, "blocks", false) {
        frame(host);
        import_rooms(host);
        expect_ui(host, "(define before (cons " BLOCKS " " CODE_TEXT "))", "before");
        go_to(host, '5');
        go_to(host, '4');
        expect_ui(host, "(equal? before (cons " BLOCKS " " CODE_TEXT "))", "#t");
    }
}

static void test_code_that_cannot_be_read_stays(void) {
    new_data_dir();
    WITH_SHELL(host, "code", false) {
        frame(host);
        import_rooms(host);
        type_code(host, "(clear)\\n  (dot 1");
        press(host, KM_KEY_F4);
        IN_ROOM(host, "scheme");
        expect_ui(host, CODE_CURSOR, "(1 . 2)");
        SUMMA_TEST_ASSERT(shows(host, "This ( has no matching ).  See how to fix it (F1)"));
    }
}

static void test_unsaved_work_is_kept(void) {
    new_data_dir();
    WITH_SHELL(host, "blocks", false) {
        frame(host);
        import_rooms(host);
        press(host, KM_KEY_DELETE); /* now these are the kid's own blocks */
        expect_ui(host, "(define old-blocks " BLOCKS ")", "old-blocks");
        go_to(host, '5');
        text(host, "(dot 5)");
        frame(host);
        expect_ui(host, "(define old-code " CODE_TEXT ")", "old-code");
        press(host, KM_KEY_F4);
        IN_ROOM(host, "blocks");
        SUMMA_TEST_ASSERT(shows(host, "Press [ to see your other blocks"));
        press(host, '[');
        expect_ui(host, "(equal? " BLOCKS " old-blocks)", "#t");
        press(host, 'a');
        go_to(host, '5');
        text(host, "(dot 6)");
        frame(host);
        expect_ui(host, "(define old-code " CODE_TEXT ")", "old-code");
        go_to(host, '4');
        press(host, 'e');
        IN_ROOM(host, "scheme");
        SUMMARY(host, "starter=From Blocks");
        SUMMA_TEST_ASSERT(shows(host, "Your other code is in \"Before Blocks\" (F2)"));
        press(host, KM_KEY_F2);
        SUMMARY(host, "starter=Before Blocks");
        expect_ui(host, "(equal? " CODE_TEXT " old-code)", "#t");
    }
}

static void test_a_line_of_code_opens_there(void) {
    new_data_dir();
    WITH_SHELL(host, "blocks", false) {
        frame(host);
        import_rooms(host);
        SUMMA_TEST_ASSERT(shows(host, "Read only. Click a line to edit it in Code"));
        /* A line is drawn one word at a time, and the blocks do not say "lambda". */
        click_text(host, "lambda");
        IN_ROOM(host, "scheme");
        expect_ui(host, CODE_CURSOR, "(2 . 0)");
        click_text(host, "Open in Blocks (F4)");
        IN_ROOM(host, "blocks");
        SUMMARY(host, "(selected-index . 2)");
        press(host, KM_KEY_TAB);
        SUMMARY(host, "(right-view . canvas)");
        SUMMA_TEST_ASSERT(!shows(host, "lambda"));
        press(host, KM_KEY_TAB);
        SUMMARY(host, "(right-view . split)");
    }
}

/* What the last program did. */
#define WHAT_IT_DID                                                               \
    "(let ((r (qb/sandbox-result))) (list (map (lambda (key) (cdr (assq key r)))" \
    " '(ok? error result stdout turtle-x turtle-y turtle-heading))"               \
    " (qb/sandbox-turtle-ops) (qb/sandbox-logic-state)))"

static void test_every_code_starter_opens_in_blocks(void) {
    new_data_dir();
    WITH_SHELL(host, "code", false) {
        frame(host);
        import_rooms(host);
        expect_ui(host, "(begin (player-act! " BLOCKS_PLAYER " '(speed instant) #f) #t)", "#t");
        for (int i = 0; i < 6; ++i) {
            press(host, KM_KEY_F5);
            expect_ui(host, "(define did " WHAT_IT_DID ")", "did");
            expect_ui(host, "(car (car did))", "#t");
            expect_ui(host, "(define exact " CODE_TEXT ")", "exact");
            uint64_t seq = host->eval_seq;
            press(host, KM_KEY_F4);
            IN_ROOM(host, "blocks");
            SUMMA_TEST_ASSERT(host->eval_seq == seq + 1u); /* it runs there too */
            expect_ui(host, "(equal? did " WHAT_IT_DID ")", "#t");
            /* The same once the blocks are written out as new text. */
            expect_ui(host, "(qb/sandbox-run! (blocks->scheme-string " BLOCKS ") #t)", "#t");
            frame(host);
            SUMMA_TEST_ASSERT(host->eval_seq == seq + 2u);
            expect_ui(host, "(equal? did " WHAT_IT_DID ")", "#t");
            press(host, 'e');
            IN_ROOM(host, "scheme");
            expect_ui(host, "(equal? " CODE_TEXT " exact)", "#t");
            press(host, KM_KEY_F2);
        }
        SUMMARY(host, "starter=Bouncing Ball"); /* never the same twice; see test_draw_there_and_back */
        press(host, KM_KEY_F2);
        SUMMARY(host, "starter=Spiral"); /* all the way around, with nothing added */
    }
}

static void test_each_kid_has_a_program(void) {
    new_data_dir();
    WITH_SHELL(host, "code", false) {
        frame(host);
        import_rooms(host);
        type_code(host, "(dot 7) ; mine");
        press(host, KM_KEY_F4);
        IN_ROOM(host, "blocks");
        press(host, KM_KEY_F10);
        click_left_of(host, "Add", 200.0f);
        text(host, "Ada");
        frame(host);
        press(host, KM_KEY_ENTER);
        SUMMARY(host, ":profile \"ada\"");
        SUMMARY(host, "(starter-name . \\\"Square\\\")");
        press(host, KM_KEY_F10);
        frame(host);
        qb_host_drain_sandbox(host, 60.0); /* long enough for every step */
        expect_ui(host, "(length (qb/sandbox-turtle-ops))", "4");
        press(host, KM_KEY_DELETE);
        press(host, 'e');
        IN_ROOM(host, "scheme");
        expect_ui(host, "(define other (cons " BLOCKS " " CODE_TEXT "))", "other");

        press(host, KM_KEY_F10);
        click_text(host, "Explorer");
        expect_ui(host, CODE_TEXT, "\"(dot 7) ; mine\"");
        expect_ui(host, BLOCKS, "((dot 7) (comment \" mine\"))");
        press(host, KM_KEY_F10);
        go_to(host, '4');
        frame(host);
        expect_ui(host, "(length (qb/sandbox-turtle-ops))", "1"); /* not the other drawing */
        press(host, KM_KEY_F10);
        click_text(host, "Ada");
        expect_ui(host, "(equal? other (cons " BLOCKS " " CODE_TEXT "))", "#t");
        frame(host);
        qb_host_drain_sandbox(host, 60.0); /* long enough for every step */
        expect_ui(host, "(length (qb/sandbox-turtle-ops))", "4");
    }
}

static void test_functions_panel(void) {
    new_data_dir();
    WITH_SHELL(host, "code", false) {
        frame(host);
        const uint64_t first = host->eval_seq;
        click_text(host, "Functions (F3)");
        SUMMARY(host, "functions=Draw");
        SUMMA_TEST_ASSERT(shows(host, "Try it (Tab)") && shows(host, "Also: fd"));
        press(host, KM_KEY_TAB);
        SUMMA_TEST_ASSERT(host->eval_seq == first + 1u);
        SUMMARY(host, "last-ok=#t functions=Draw");

        press(host, KM_KEY_ESCAPE); /* closes the panel, and only then opens the switcher */
        SUMMA_TEST_ASSERT(!SWITCHER(host) && !shows(host, "Try it (Tab)"));
        press(host, KM_KEY_ESCAPE);
        SUMMA_TEST_ASSERT(SWITCHER(host));
        press(host, KM_KEY_ESCAPE);

        press(host, KM_KEY_F3);
        press(host, 'f');
        press(host, 'd');
        SUMMARY(host, "find=fd chosen=forward");
        press(host, KM_KEY_ENTER);
        SUMMA_TEST_ASSERT(shows(host, "steps"));
        SUMMA_TEST_ASSERT(host->eval_seq == first + 1u);
    }
}

static void test_suggestions(void) {
    new_data_dir();
    WITH_SHELL(host, "code", false) {
        frame(host);
        press(host, 'f');
        press(host, 'o');
        SUMMARY(host, "suggest=forward");
        SUMMA_TEST_ASSERT(shows(host, "(forward steps)"));
        press(host, KM_KEY_ESCAPE); /* closes the list, and only then opens the switcher */
        SUMMA_TEST_ASSERT(!SWITCHER(host) && !shows(host, "(forward steps)"));
        press(host, KM_KEY_ESCAPE);
        SUMMA_TEST_ASSERT(SWITCHER(host));
    }
}

static void test_blocks_field(void) {
    new_data_dir();
    WITH_SHELL(host, "blocks", false) {
        frame(host);
        press(host, KM_KEY_DOWN);
        press(host, KM_KEY_DOWN);
        press(host, KM_KEY_ENTER);
        SUMMARY(host, "(editing . \\\"4\\\")");
        press(host, '7');
        press(host, 'r');
        press(host, 'e');
        press(host, 'p');
        press(host, '`'); /* no room switcher while typing */
        IN_ROOM(host, "blocks");
        SUMMARY(host, "(editing . \\\"7\\\")");
        SUMMARY(host, "(focus-pane . stack)");
        SUMMA_TEST_ASSERT(!SWITCHER(host));
        press(host, KM_KEY_ESCAPE); /* closes the field, and only then opens the switcher */
        SUMMARY(host, "(editing . #f)");
        SUMMA_TEST_ASSERT(!SWITCHER(host));
        press(host, KM_KEY_ESCAPE);
        SUMMA_TEST_ASSERT(SWITCHER(host));
    }
}

static void test_logic_names(void) {
    new_data_dir();
    WITH_SHELL(host, "logic", false) {
        frame(host);
        click_text(host, "NOT A");
        click_text(host, "Name");
        SUMMARY(host, "(naming . \\\"NOT A\\\")");
        press(host, '2'); /* no other circuit */
        press(host, '`'); /* no room switcher while typing */
        press(host, 'n');
        IN_ROOM(host, "logic");
        SUMMARY(host, "(preset . 1)");
        SUMMARY(host, "(naming . \\\"2`n\\\")");
        SUMMA_TEST_ASSERT(!SWITCHER(host) && shows(host, "2`n"));
        press(host, KM_KEY_ESCAPE); /* closes the field, and only then opens the switcher */
        SUMMARY(host, "(naming . #f)");
        SUMMA_TEST_ASSERT(!SWITCHER(host));
        press(host, 'n'); /* the light is still selected, and the n is not typed */
        SUMMARY(host, "(naming . \\\"NOT A\\\")");
        press(host, 'x');
        press(host, KM_KEY_ENTER);
        SUMMARY(host, "(naming . #f)");
        SUMMA_TEST_ASSERT(shows(host, "x"));
        press(host, KM_KEY_ESCAPE);
        SUMMA_TEST_ASSERT(SWITCHER(host));
    }
}

static void test_logic_programs(void) {
    new_data_dir();
    WITH_SHELL(host, "logic", false) {
        press(host, '7');
        press(host, 'm');
        SUMMARY(host, "(program (mode . words)");
        press(host, '3'); /* a number, and no other circuit */
        SUMMARY(host, "(field . \\\"3\\\")");
        press(host, '`'); /* no room switcher while typing */
        press(host, KM_KEY_ESCAPE);
        SUMMARY(host, "(field . #f)");
        press(host, 'l');
        SUMMARY(host, "(mode . load)");
        press(host, KM_KEY_ESCAPE);
        SUMMARY(host, "(mode . words)");
        click_text(host, "Save");
        press(host, 'x');
        press(host, KM_KEY_ENTER);
        SUMMA_TEST_ASSERT(shows(host, "Saved x"));

        /* Another kid has other programs. */
        press(host, KM_KEY_F10);
        click_left_of(host, "Add", 200.0f); /* the name box */
        text(host, "Ada");
        frame(host);
        press(host, KM_KEY_ENTER);
        SUMMARY(host, ":profile \"ada\"");
        press(host, KM_KEY_ESCAPE);
        press(host, 'l');
        SUMMARY(host, "(mode . load)");
        SUMMA_TEST_ASSERT(shows(host, "Demo") && !shows(host, "yours"));
        press(host, KM_KEY_ESCAPE);
        press(host, KM_KEY_F10);
        click_text(host, "Explorer");
        press(host, KM_KEY_ESCAPE);
        press(host, 'l');
        SUMMA_TEST_ASSERT(shows(host, "x") && shows(host, "yours"));

        press(host, KM_KEY_ESCAPE);
        press(host, KM_KEY_ESCAPE);
        SUMMARY(host, "(program . #f)");
        SUMMA_TEST_ASSERT(!SWITCHER(host));
        press(host, KM_KEY_ESCAPE);
        SUMMA_TEST_ASSERT(SWITCHER(host));
    }
}

/* ── One step at a time ──────────────────────────────────────────────────── */

static void open_blocks(QbHost* host, const char* code) {
    char call[1024];
    snprintf(call,
             sizeof(call),
             "(let ((text \"%s\")) (room-blocks-open! (shell-room-state shell 'blocks) \"Test\" text"
             " (scheme-string->blocks text) 0) #t)",
             code);
    expect_ui(host, call, "#t");
    frame(host); /* asks for it and runs it */
}

/* Lets the program go on for a while, and then has the room look at it. */
static void play_on(QbHost* host, double seconds) {
    qb_host_drain_sandbox(host, seconds);
    SUMMA_TEST_ASSERT(
        km_cartridge_step(host->ui_cart, 1.0f / 60.0f, false, (char[256]){}, 256u)); /* takes the program no time */
}

#define AT_STEP(host, step, highlight)                            \
    do {                                                          \
        expect_ui(host, "(player-step " BLOCKS_PLAYER ")", step); \
        SUMMARY(host, "(highlight " highlight ")");               \
    } while (0)

static void test_speeds_and_buttons(void) {
    new_data_dir();
    WITH_SHELL(host, "blocks", false) {
        frame(host);
        import_rooms(host);
        SUMMARY(host, "(speed . medium)");
        open_blocks(host, "(dot 1) (dot 2) (dot 3)");
        play_on(host, 0.25);
        AT_STEP(host, "1", "0");
        SUMMA_TEST_ASSERT(shows(host, "Stop (F5)") && shows(host, "Step 1 of 3"));
        play_on(host, 0.05);
        AT_STEP(host, "2", "1");
        press(host, KM_KEY_F8); /* Instant, from here on */
        play_on(host, 0.0);
        AT_STEP(host, "3", ". #f");
        SUMMA_TEST_ASSERT(shows(host, "Run (F5)") && shows(host, "Done"));

        press(host, KM_KEY_F5);
        play_on(host, 0.0);
        AT_STEP(host, "3", ". #f");
        press(host, KM_KEY_F8);
        SUMMARY(host, "(speed . slow)");
        press(host, KM_KEY_F5);
        play_on(host, 0.7);
        AT_STEP(host, "1", "0");
        play_on(host, 0.1);
        AT_STEP(host, "2", "1");

        press(host, KM_KEY_F6);
        play_on(host, 9.0);
        AT_STEP(host, "2", "1");
        SUMMA_TEST_ASSERT(shows(host, "Paused at step 2 of 3"));
        click_text(host, "Go on (F6)");
        play_on(host, 0.8);
        AT_STEP(host, "3", "2");
        play_on(host, 0.8);
        AT_STEP(host, "3", ". #f");

        click_text(host, "Next Step (F7)"); /* from the start */
        play_on(host, 9.0);
        AT_STEP(host, "1", "0");
        expect_ui(host, "(length (qb/sandbox-turtle-ops))", "1");
        press(host, KM_KEY_F7);
        AT_STEP(host, "2", "1");
        click_text(host, "Stop (F5)");
        AT_STEP(host, "2", ". #f");
        SUMMA_TEST_ASSERT(shows(host, "Run (F5)") && shows(host, "Stopped"));

        press(host, KM_KEY_F5);
        play_on(host, 0.0);
        AT_STEP(host, "1", "0");
        press(host, KM_KEY_DELETE); /* an edit */
        SUMMARY(host, "(highlight . #f)");
        expect_ui(host, "(cdr (assq 'playing? (qb/sandbox-playback)))", "#f");
        SUMMA_TEST_ASSERT(shows(host, "Press R to run your blocks"));

        /* Each room keeps its own speed. */
        expect_ui(host, "(player-speed " CODE_PLAYER ")", "instant");
        go_to(host, '5');
        press(host, KM_KEY_F8);
        press(host, KM_KEY_F8);
        go_to(host, '4');
        SUMMARY(host, "(speed . slow)");
        expect_ui(host, "(player-speed " CODE_PLAYER ")", "medium");
    }
}

#define DRAWS "(cdr (assq 'draws (qb/sandbox-result)))"
#define PLAYING "(cdr (assq 'playing? (qb/sandbox-playback)))"

/* Lets a number of frames go by, and checks whether the program went on drawing. */
static void expect_drawing(QbHost* host, bool drawing) {
    expect_ui(host, PLAYING, drawing ? "#t" : "#f");
    expect_ui(host, "(define before " DRAWS ")", "before");
    for (int i = 0; i < 10; ++i)
        frame(host);
    expect_ui(host, "(equal? before " DRAWS ")", drawing ? "#f" : "#t");
}

static void test_draw_in_code(void) {
    new_data_dir();
    WITH_SHELL(host, "code", false) {
        frame(host);
        import_rooms(host);
        press(host, KM_KEY_F9);
        SUMMARY(host, "starter=My Program");
        expect_ui(host, CODE_CURSOR, "(6 . 15)");
        frame(host);
        frame(host);
        expect_drawing(host, true);
        SUMMA_TEST_ASSERT(shows(host, "Drawing again and again"));
        SUMMA_TEST_ASSERT(shows(host, "runs once") && shows(host, "again and again"));
        expect_ui(host, "(length (qb/sandbox-turtle-ops))", "1");
        press(host, KM_KEY_RIGHT); /* only looking around */
        expect_drawing(host, true);

        press(host, KM_KEY_F5);
        expect_drawing(host, false);
        SUMMA_TEST_ASSERT(shows(host, "Stopped.") && shows(host, "Run (F5)"));

        press(host, KM_KEY_F5);
        expect_drawing(host, true);
        press(host, ' '); /* an edit */
        expect_drawing(host, false);

        press(host, KM_KEY_F5);
        expect_drawing(host, true);
        press(host, KM_KEY_ESCAPE); /* the switcher is not another room yet */
        expect_drawing(host, true);
        press(host, '1');
        IN_ROOM(host, "art");
        expect_drawing(host, false);
        go_to(host, '5');
        expect_drawing(host, false);

        /* A line at the prompt changes the program while it goes on. */
        press(host, KM_KEY_F5);
        press(host, KM_KEY_TAB);
        text(host, "(set! size 0) (define (circle size) (dot 77))");
        frame(host);
        press(host, KM_KEY_ENTER);
        expect_drawing(host, true);
        expect_ui(host, "(list-ref (car (qb/sandbox-turtle-ops)) 5)", "77.0");
        press(host, KM_KEY_TAB);
        press(host, ' ');
        expect_drawing(host, false);

        /* The other kid does not see it go on. */
        press(host, KM_KEY_F5);
        press(host, KM_KEY_F10);
        click_left_of(host, "Add", 200.0f);
        text(host, "Ada");
        frame(host);
        press(host, KM_KEY_ENTER);
        SUMMARY(host, ":profile \"ada\"");
        expect_drawing(host, false);
    }
}

static void test_a_failing_draw_says_so_once(void) {
    new_data_dir();
    WITH_SHELL(host, "code", false) {
        frame(host);
        import_rooms(host);
        type_code(host, "(define n 0)\\n(define (draw)\\n  (set! n (+ n 1))\\n  (display n)\\n  (if (= n 3) (oops)))");
        for (int i = 0; i < 12; ++i)
            frame(host);
        expect_ui(host, "(list " DRAWS " " PLAYING ")", "(3 #f)");
        SUMMARY(host, "last-ok=#f");
        SUMMA_TEST_ASSERT(shows(host, "3") && shows(host, "Unbound variable: oops"));
        expect_ui(host, "(room-scheme-highlight (shell-room-state shell 'scheme))", "(5 15 5 21)");
        expect_drawing(host, false);
    }
}

static void test_draw_there_and_back(void) {
    new_data_dir();
    WITH_SHELL(host, "code", false) {
        frame(host);
        import_rooms(host);
        press(host, KM_KEY_F9);
        expect_ui(host, "(define exact " CODE_TEXT ")", "exact");
        press(host, KM_KEY_F4);
        IN_ROOM(host, "blocks");
        expect_ui(
            host, "(cdr (list-ref " BLOCKS " 3))", "(((set! size (form modulo (form + size 1) 100)) (circle size)))");
        SUMMA_TEST_ASSERT(shows(host, "again and again"));
        /* Blocks starts at Medium speed, so each call plays step by step, and the setup before them. */
        play_on(host, 0.3);
        AT_STEP(host, "2", "3");
        play_on(host, 0.3);
        AT_STEP(host, "1", "3 0 0");
        play_on(host, 0.3);
        AT_STEP(host, "2", "3 0 1");
        expect_ui(host, DRAWS, "1");
        play_on(host, 0.3);
        AT_STEP(host, "1", "3 0 0");
        expect_ui(host, DRAWS, "2");
        press(host, KM_KEY_F8);
        expect_drawing(host, true);
        SUMMARY(host, "(highlight . #f)");
        SUMMA_TEST_ASSERT(shows(host, "Drawing again and again"));

        press(host, 'e');
        IN_ROOM(host, "scheme");
        expect_ui(host, "(equal? " CODE_TEXT " exact)", "#t");
        expect_drawing(host, false);
        /* The same once the blocks are written out as new text. */
        expect_ui(host, "(equal? " BLOCKS " (scheme-string->blocks (blocks->scheme-string " BLOCKS ")))", "#t");

        go_to(host, '4');
        expect_drawing(host, false);
        press(host, 'r');
        expect_drawing(host, true);
        press(host, KM_KEY_DOWN);
        press(host, KM_KEY_DELETE);
        expect_drawing(host, false);
        press(host, 'r');
        expect_drawing(host, true);
        press(host, KM_KEY_F5);
        expect_drawing(host, false);
        SUMMA_TEST_ASSERT(shows(host, "Stopped"));
    }
}

static void test_animated_starters(void) {
    new_data_dir();
    WITH_SHELL(host, "blocks", false) {
        frame(host);
        import_rooms(host);
        press(host, KM_KEY_F8); /* Instant */
        for (int i = 0; i < 5; ++i)
            press(host, KM_KEY_F2);
        SUMMARY(host, "Merry-Go-Round");
        expect_drawing(host, true);
        expect_ui(host, "(length (qb/sandbox-turtle-ops))", "6");
        go_to(host, '5');
        for (int i = 0; i < 6; ++i)
            press(host, KM_KEY_F2);
        SUMMARY(host, "starter=Bouncing Ball");
        for (int i = 0; i < 200; ++i)
            frame(host);
        expect_drawing(host, true);
        SUMMARY(host, "last-ok=#t");
        expect_ui(host, "(<= 0 (list-ref (list-ref (reverse (qb/sandbox-turtle-ops)) 0) 2) 105)", "#t");
    }
}

static void test_a_failing_step_stays(void) {
    new_data_dir();
    WITH_SHELL(host, "blocks", false) {
        frame(host);
        import_rooms(host);
        open_blocks(host, "(dot 1) (dot \\\"big\\\") (dot 3)");
        play_on(host, 0.0);
        AT_STEP(host, "1", "0");
        SUMMA_TEST_ASSERT(!shows(host, "Good try! One piece needs a small"));
        play_on(host, 9.0);
        AT_STEP(host, "2", "1");
        SUMMA_TEST_ASSERT(shows(host, "Good try! One piece needs a small") && shows(host, "Run (F5)"));
    }
}

/* The block shows for as long as each of its three utterances lasts. */
static void test_highlight_keeps_time_with_speech(void) {
    static const char* const speeds[] = {"instant", "medium"};
    new_data_dir();
    WITH_SHELL(host, "blocks", false) {
        frame(host);
        import_rooms(host);
        for (size_t i = 0u; i < 2u; ++i) {
            char call[256];
            snprintf(call, sizeof(call), "(begin (player-act! " BLOCKS_PLAYER " '(speed %s) #f) #t)", speeds[i]);
            expect_ui(host, call, "#t");
            open_blocks(host, "(dot 9)");
            open_blocks(host, "(repeat 3 (lambda () (say \\\"hello\\\")))");
            for (int pass = 1; pass <= 3; ++pass) {
                static const char* const steps[] = {"1", "2", "3"};
                char                     want[16];
                snprintf(want, sizeof(want), "(%d 3)", pass);
                play_on(host, pass == 1 ? 0.0 : 0.11);
                AT_STEP(host, steps[pass - 1], "0 0 0");
                expect_ui(host, "(player-pass " BLOCKS_PLAYER ")", want);
                SUMMA_TEST_ASSERT(host->playback.next_sound == (size_t)pass);
                play_on(host, 0.5); /* headless, "hello" takes 0.6 seconds */
                AT_STEP(host, steps[pass - 1], "0 0 0");
            }
            play_on(host, 0.11);
            AT_STEP(host, "3", ". #f");
        }
    }
}

/* The two rooms share one sandbox, so Blocks runs again if Scheme used it. */
static void test_blocks_reruns_after_scheme(void) {
    new_data_dir();
    WITH_SHELL(host, "blocks", false) {
        frame(host);
        frame(host);
        const uint64_t first = host->eval_seq;
        press(host, KM_KEY_ESCAPE);
        press(host, '1');
        press(host, KM_KEY_ESCAPE);
        press(host, '4');
        SUMMA_TEST_ASSERT(host->eval_seq == first);
        press(host, KM_KEY_ESCAPE);
        press(host, '5');
        press(host, KM_KEY_F5);
        SUMMA_TEST_ASSERT(host->eval_seq == first + 1u);
        press(host, KM_KEY_ESCAPE);
        press(host, '4');
        SUMMA_TEST_ASSERT(host->eval_seq == first + 2u);
    }
}

static void test_littles(void) {
    new_data_dir();
    WITH_SHELL(host, "logic", true) {
        frame(host);
        IN_ROOM(host, "music");
        SUMMARY(host, ":littles #t");
        press(host, KM_KEY_ESCAPE);
        press(host, '`');
        SUMMA_TEST_ASSERT(!SWITCHER(host));

        press(host, KM_KEY_F10);
        SUMMA_TEST_ASSERT(MENU(host));
        click_text(host, "Art");
        IN_ROOM(host, "art");
        click_text(host, NO_SCREEN);
        click_text(host, "Music");
        IN_ROOM(host, "music");
        press(host, KM_KEY_F10);
        SUMMA_TEST_ASSERT(!MENU(host));
        SUMMARY(host, "no-screen? . #t");
        press(host, KM_KEY_TAB); /* a kid cannot turn the screen back on */
        SUMMARY(host, "no-screen? . #t");
        SUMMA_TEST_ASSERT(!shows(host, "Music") && shows(host, "Screen resting"));

        press(host, KM_KEY_F10);
        click_text(host, NO_SCREEN);
        click_text(host, "Littles Mode, locked to");
        press(host, KM_KEY_ESCAPE);
        SUMMARY(host, ":littles #f");
        SUMMARY(host, "no-screen? . #f");
        press(host, KM_KEY_ESCAPE);
        SUMMA_TEST_ASSERT(SWITCHER(host));
    }
    WITH_SHELL(host, "art", true) {
        frame(host);
        IN_ROOM(host, "art");
    }
}

static void test_littles_is_remembered(void) {
    new_data_dir();
    WITH_SHELL(host, "logic", false) {
        press(host, KM_KEY_F10);
        click_text(host, "Music"); /* choosing the room does not lock it yet */
        IN_ROOM(host, "logic");
        click_text(host, "Littles Mode, locked to");
        IN_ROOM(host, "music");
    }
    WITH_SHELL(host, "logic", false) {
        frame(host);
        SUMMARY(host, ":littles #t");
        IN_ROOM(host, "music");
    }
}

static void run_seconds(QbHost* host, int seconds) {
    for (int i = 0; i < seconds * 60; ++i)
        frame(host);
}

static void test_instrument_picker(void) {
    new_data_dir();
    WITH_SHELL(host, "music", false) {
        press(host, KM_KEY_F2);
        SUMMARY(host, "picker . \\\"marimba\\\"");
        SUMMA_TEST_ASSERT(shows(host, "Bells and mallets") && shows(host, "steel-drum"));
        press(host, KM_KEY_ESCAPE); /* closes the picker, and only then opens the switcher */
        SUMMARY(host, "picker . #f");
        SUMMA_TEST_ASSERT(!SWITCHER(host) && !shows(host, "steel-drum"));
        press(host, KM_KEY_ESCAPE);
        SUMMA_TEST_ASSERT(SWITCHER(host));
        press(host, KM_KEY_ESCAPE);

        press(host, KM_KEY_F2);
        click_text(host, "trumpet");
        SUMMARY(host, "instrument . \\\"trumpet\\\"");
        SUMMARY(host, "picker . #f");
    }
    WITH_SHELL(host, "music", true) { /* Littles Mode has no switcher, and Esc still closes the picker */
        press(host, KM_KEY_F2);
        SUMMARY(host, "picker . \\\"marimba\\\"");
        press(host, KM_KEY_ESCAPE);
        SUMMARY(host, "picker . #f");
        SUMMA_TEST_ASSERT(!SWITCHER(host));
    }
}

static void test_no_screen_music(void) {
    new_data_dir();
    WITH_SHELL(host, "music", false) {
        press(host, KM_KEY_TAB);
        SUMMARY(host, "no-screen? . #f");
        SUMMA_TEST_ASSERT(shows(host, "F2: instruments  Space: record  Esc: rooms"));

        press(host, KM_KEY_F10);
        click_text(host, NO_SCREEN);
        SUMMARY(host, "no-screen? . #t");
        run_seconds(host, 6); /* a slow grown-up still sees the message */
        press(host, KM_KEY_F10);
        SUMMA_TEST_ASSERT(MESSAGE(host));
        run_seconds(host, 6);
        SUMMA_TEST_ASSERT(!shows(host, "Screen resting"));
        SUMMA_TEST_ASSERT(count_circles(host) > 0u); /* the moon */
        press(host, 'z');
        SUMMA_TEST_ASSERT(!shows(host, "Screen resting"));
        press(host, KM_KEY_TAB);
        SUMMA_TEST_ASSERT(MESSAGE(host));
        run_seconds(host, 6);
        click(host, 40.0f, 300.0f);
        SUMMA_TEST_ASSERT(MESSAGE(host));
    }
    WITH_SHELL(host, "music", false) { /* the setting was saved */
        frame(host);
        SUMMARY(host, "no-screen? . #t");
        SUMMA_TEST_ASSERT(MESSAGE(host));
        press(host, KM_KEY_F10);
        click_text(host, NO_SCREEN);
        press(host, KM_KEY_F10);
        SUMMARY(host, "no-screen? . #f");
        SUMMA_TEST_ASSERT(shows(host, "Music") && !shows(host, "Screen resting"));
    }
    WITH_SHELL(host, "music", false) {
        frame(host);
        SUMMARY(host, "no-screen? . #f");
    }
}

static void test_write_room_setting(void) {
    new_data_dir();
    WITH_SHELL(host, "art", false) {
        press(host, 'q');
        press(host, KM_KEY_F10);
        press(host, 'q'); /* must not paint */
        SUMMARY(host, "marks=1");
        click_text(host, "Write Room");
        SUMMARY(host, ":write-enabled #t");
        press(host, KM_KEY_F10);
        press(host, KM_KEY_ESCAPE);
        press(host, '7');
        IN_ROOM(host, "write");
        press(host, KM_KEY_F10);
        click_text(host, "Write Room");
        SUMMARY(host, ":write-enabled #f");
        IN_ROOM(host, "art");
    }
}

static void test_kids(void) {
    new_data_dir();
    WITH_SHELL(host, "write", false) {
        press(host, 'h');
        press(host, 'i');
        SUMMARY(host, "chars=2 dirty=#t");
        press(host, KM_KEY_F10);
        press(host, KM_KEY_ENTER);
        SUMMARY(host, ":profile \"explorer\""); /* no name yet */
        click_left_of(host, "Add", 200.0f);     /* the name box */
        text(host, "Ada `1`");
        frame(host);
        press(host, KM_KEY_ENTER);
        SUMMARY(host, ":profile \"ada-1\"");
        SUMMARY(host, "chars=0"); /* a new notebook */
        click_text(host, "Explorer");
        SUMMARY(host, ":profile \"explorer\"");
        SUMMARY(host, "chars=2 dirty=#f"); /* saved when the kid changed */
        click_text(host, "Ada `1`");
    }
    WITH_SHELL(host, "art", false) {
        frame(host);
        SUMMARY(host, ":profile \"ada-1\"");

        /* A painting is saved under the kid's name, so it must not follow a change of kid. */
        press(host, 'q');
        press(host, KM_KEY_F10);
        click_text(host, "Explorer");
        SUMMARY(host, "marks=0");
        click_text(host, "Ada `1`");
        SUMMARY(host, "marks=1");
    }
}

static void write_pack(const char* content) {
    char path[600];
    snprintf(path, sizeof(path), "%s/quietbook-pack.dron", g_root);
    FILE* const f = fopen(path, "wb");
    SUMMA_TEST_ASSERT(f && fputs(content, f) >= 0 && fclose(f) == 0);
}

static void test_usb_pack(void) {
    new_data_dir();
    WITH_SHELL(host, "play", false) {
        press(host, KM_KEY_F10);
        click_text(host, "Reload USB Pack");
        SUMMA_TEST_ASSERT(shows(host, "No USB pack found"));
        write_pack("((words (\"Grandma\" \"flower\") (\"Rex\" \"dog\") 7))");
        click_text(host, "Reload USB Pack");
        SUMMA_TEST_ASSERT(shows(host, "Added 2 family words"));
        SUMMARY(host, "custom=2");
        write_pack("((words (");
        click_text(host, "Reload USB Pack");
        SUMMA_TEST_ASSERT(shows(host, "Could not read the USB pack"));
        SUMMARY(host, "custom=2");
    }
    write_pack("((\"Momo\" \"cat\"))");
    WITH_SHELL(host, "play", false) {
        frame(host);
        SUMMARY(host, "custom=1");
    }
}

#define SUGGESTIONS "(room-play-suggestions (shell-room-state shell 'play))"

/* The seed chooses the words on the start screen, and there are others each time the room opens. */
static void test_play_suggests_words(void) {
    new_data_dir();
    WITH_SHELL(host, "play", false) {
        expect_ui(host, "(begin (import (quietbook room-play)) (define first " SUGGESTIONS ") (length first))", "3");
        press(host, '`');
        press(host, '1');
        IN_ROOM(host, "art");
        press(host, '`');
        press(host, '3');
        IN_ROOM(host, "play");
        expect_ui(host, "(length " SUGGESTIONS ")", "3");
        expect_ui(host, "(map (lambda (entry) (assoc (car entry) first)) " SUGGESTIONS ")", "(#f #f #f)");
    }
}

static void test_sticky_shift_badge(void) {
    new_data_dir();
    WITH_SHELL(host, "play", false) {
        frame(host);
        SUMMA_TEST_ASSERT(!shows(host, "SHIFT"));
        host->engine.input.mods = KM_MOD_SHIFT;
        frame(host);
        host->engine.input.mods = 0u;
        frame(host);
        SUMMA_TEST_ASSERT(shows(host, "SHIFT"));
        press(host, 'a');
        SUMMA_TEST_ASSERT(!shows(host, "SHIFT"));
        SUMMARY(host, "input=\\\"A\\\"");
    }
}

static void test_quit_saves_the_story(void) {
    new_data_dir();
    WITH_SHELL(host, "write", false) {
        press(host, 'h');
        press(host, KM_KEY_F10);
        SUMMA_TEST_ASSERT(!host->engine.quit_requested);
        click_text(host, "Quit QuietBook");
        SUMMA_TEST_ASSERT(host->engine.quit_requested);
    }
    WITH_SHELL(host, "write", false) {
        frame(host);
        SUMMARY(host, "chars=1");
    }
}

static void test_menu_closes(void) {
    new_data_dir();
    WITH_SHELL(host, "art", false) {
        press(host, KM_KEY_ESCAPE);
        press(host, KM_KEY_F10); /* replaces the switcher */
        SUMMA_TEST_ASSERT(MENU(host) && !SWITCHER(host));
        click_text(host, "Close Menu");
        SUMMA_TEST_ASSERT(!MENU(host) && !SWITCHER(host));
        SUMMARY(host, "marks=0");
    }
}

static void test_menus_hide_the_art_preview(void) {
    new_data_dir();
    WITH_SHELL(host, "art", false) {
        frame(host);
        SUMMA_TEST_ASSERT(shows_art_preview(host));
        press(host, KM_KEY_ESCAPE);
        SUMMA_TEST_ASSERT(SWITCHER(host) && !shows_art_preview(host));
        press(host, KM_KEY_ESCAPE);
        SUMMA_TEST_ASSERT(shows_art_preview(host));
        press(host, KM_KEY_F10);
        SUMMA_TEST_ASSERT(MENU(host) && !shows_art_preview(host));
        press(host, KM_KEY_F10);
        SUMMA_TEST_ASSERT(shows_art_preview(host));
    }
}

/* ── Tips ────────────────────────────────────────────────────────────────── */

static void point_at(QbHost* host, float x, float y) {
    host->engine.input.mouse_x = x;
    host->engine.input.mouse_y = y;
    frame(host);
}

static void frames(QbHost* host, int n) {
    for (int i = 0; i < n; ++i)
        frame(host);
}

/* The rectangles of the tips for what is on screen now. */
static size_t get_tips(QbHost* host, KmRect* tips, size_t cap) {
    static const char* const source =
        "(begin (import (quietbook tooltip) (scheme inexact))"
        "  (apply string-append (map (lambda (n) (string-append (number->string (exact (round (* 100 n)))) \" \"))"
        "                            (apply append (map tip-rect (shell-tips shell))))))";
    char out[4096] = {};
    char err[512]  = {};
    SUMMA_TEST_ASSERT_MSG(km_cartridge_eval(host->ui_cart, source, out, sizeof(out), err, sizeof(err)), err);
    const char* at = out + (out[0] == '"');
    size_t      n  = 0u;
    int         x, y, w, h, used;
    while (n < cap && sscanf(at, "%d %d %d %d%n", &x, &y, &w, &h, &used) == 4) {
        tips[n++] = (KmRect){(float)x / 100.0f, (float)y / 100.0f, (float)w / 100.0f, (float)h / 100.0f};
        at += used;
    }
    return n;
}

static bool has_tip(const KmRect* tips, size_t n, float x, float y) {
    for (size_t i = 0u; i < n; ++i) {
        if (km_rect_contains(tips[i], x, y))
            return true;
    }
    return false;
}

static void test_tips_wait_and_hide(void) {
    new_data_dir();
    WITH_SHELL(host, "art", false) {
        frames(host, 60);
        point_at(host, 320.0f, 780.0f);
        frames(host, 20);
        SUMMA_TEST_ASSERT(!shows(host, "Go back in time."));
        frames(host, 15);
        SUMMA_TEST_ASSERT(shows(host, "Go back in time."));
        press(host, 'q');
        SUMMA_TEST_ASSERT(!shows(host, "Go back in time."));
        frames(host, 60);
        SUMMA_TEST_ASSERT(!shows(host, "Go back in time."));

        /* The switcher has its own tips, and covers those of the room. */
        press(host, KM_KEY_ESCAPE);
        point_at(host, 100.0f, 780.0f);
        point_at(host, 320.0f, 780.0f);
        frames(host, 35);
        SUMMA_TEST_ASSERT(!shows(host, "Go back in time."));
        const KmDrawCmd* const logic = find_text(host, "Logic");
        SUMMA_TEST_ASSERT(logic != nullptr);
        if (logic)
            point_at(host, logic->as.text.x, logic->as.text.y);
        frames(host, 35);
        SUMMA_TEST_ASSERT(shows(host, "Join switches and lights"));
        press(host, KM_KEY_F10);
        SUMMA_TEST_ASSERT(!shows(host, "Join switches and lights"));
        const KmDrawCmd* const close = find_text(host, "Close Menu");
        SUMMA_TEST_ASSERT(close != nullptr);
        if (close)
            point_at(host, close->as.text.x, close->as.text.y);
        frames(host, 35);
        SUMMA_TEST_ASSERT(shows(host, "Go back to the room."));
    }
}

static void test_holding_f1_labels_everything(void) {
    new_data_dir();
    WITH_SHELL(host, "art", false) {
        press(host, KM_KEY_F1); /* a short press opens the guide, and another one closes it */
        SUMMA_TEST_ASSERT(!shows(host, "Forward"));
        frame(host);
        SUMMARY(host, ":guide \"art\"");
        press(host, KM_KEY_F1);
        frame(host);
        SUMMARY(host, ":guide #f");
        key_down(host, KM_KEY_F1);
        frames(host, 20);
        SUMMA_TEST_ASSERT(!shows(host, "Forward"));
        frames(host, 15);
        SUMMA_TEST_ASSERT(shows(host, "Forward") && shows(host, "Back") && shows(host, "Space"));
        SUMMARY(host, "marks=0");
        host->engine.input.keys_down[KM_KEY_F1] = false;
        frame(host);
        frame(host);
        SUMMA_TEST_ASSERT(!shows(host, "Forward"));
        SUMMARY(host, ":guide #f");
        press(host, KM_KEY_F10);
        key_down(host, KM_KEY_F1);
        frames(host, 35);
        SUMMA_TEST_ASSERT(shows(host, "Quit") && shows(host, "No screen") && !shows(host, "Forward"));
    }
}

/* A dark screen stays dark, but the menu over it still explains itself. */
static void test_no_tips_in_no_screen_music(void) {
    KmRect tips[32];
    new_data_dir();
    WITH_SHELL(host, "music", false) {
        press(host, KM_KEY_F10);
        click_text(host, NO_SCREEN);
        SUMMA_TEST_ASSERT(get_tips(host, tips, 32u) > 0u);
        press(host, KM_KEY_F10);
        SUMMA_TEST_ASSERT(get_tips(host, tips, 32u) == 0u);
    }
}

/* The controls say what is happening now and what a click will do. */
static void test_music_controls_explain_themselves(void) {
    new_data_dir();
    WITH_SHELL(host, "music", false) {
        frame(host);
        SUMMA_TEST_ASSERT(shows(host, "Speed 100") && !shows(host, "100 BPM"));
        click_text(host, "Not recording. Click to start");
        SUMMA_TEST_ASSERT(shows(host, "Recording. Click to stop"));
        click_text(host, "Recording. Click to stop");
        SUMMA_TEST_ASSERT(shows(host, "Not recording. Click to start"));
        const KmDrawCmd* const clear = find_text(host, "Clear");
        SUMMA_TEST_ASSERT(clear != nullptr);
        if (clear)
            point_at(host, clear->as.text.x, clear->as.text.y);
        frames(host, 35);
        SUMMA_TEST_ASSERT(shows(host, "Backspace"));
    }
}

static void test_every_room_tile_has_a_tip(void) {
    KmRect tips[32];
    new_data_dir();
    WITH_SHELL(host, "art", false) {
        for (int pass = 0; pass < 2; ++pass) { /* without the Write room, and with it */
            press(host, KM_KEY_ESCAPE);
            const size_t n = get_tips(host, tips, 32u);
            SUMMA_TEST_ASSERT(n == 7u + (size_t)pass); /* the last one is the guide */
            for (float y = 5.0f; y < 800.0f; y += 40.0f) {
                for (float x = 5.0f; x < 1280.0f; x += 40.0f) {
                    if (has_tip(tips, n, x, y))
                        continue;
                    host->engine.input.mouse_pressed[KM_MOUSE_LEFT] = true;
                    point_at(host, x, y);
                    SUMMA_TEST_ASSERT(SWITCHER(host));
                }
            }
            press(host, KM_KEY_ESCAPE);
            for (size_t i = 0u; i < n; ++i) {
                press(host, KM_KEY_ESCAPE);
                click(host, tips[i].x + tips[i].w / 2.0f, tips[i].y + tips[i].h / 2.0f);
                SUMMA_TEST_ASSERT(!SWITCHER(host));
            }
            SUMMA_TEST_ASSERT(state_has(host, ":guide \""));
            press(host, KM_KEY_ESCAPE);
            SUMMARY(host, ":guide #f");
            press(host, KM_KEY_F10);
            click_text(host, "Write Room");
            press(host, KM_KEY_F10);
        }
    }
}

/* The UI library knows which widget is under the pointer, if any. It ignores widgets outside of the panel, which is at
   most 760 by 470. */
static void expect_tips_on_every_widget(QbHost* host) {
    KmRect       tips[32];
    const size_t n      = get_tips(host, tips, 32u);
    const float  width  = (float)host->engine.width;
    const float  height = (float)host->engine.height;
    const float  left   = fmaxf(0.0f, (width - 760.0f) / 2.0f);
    const float  top    = fmaxf(0.0f, (height - 470.0f) / 2.0f);
    for (float y = top + 1.0f; y < height - top; y += 16.0f) {
        for (float x = left + 1.0f; x < width - left; x += 7.0f) { /* the scroll bar is 8 wide */
            point_at(host, x, y);
            if ((host->engine.ui.hot_id != 0u) != has_tip(tips, n, x, y)) {
                fprintf(stderr, "a widget or a tip is alone at %g,%g\n", (double)x, (double)y);
                SUMMA_TEST_ASSERT(false);
                return;
            }
        }
    }
}

static void test_every_parent_menu_control_has_a_tip(void) {
    new_data_dir();
    WITH_SHELL(host, "art", false) {
        press(host, KM_KEY_F10);
        expect_tips_on_every_widget(host);
        for (char kid = 'a'; kid < 'i'; ++kid) { /* enough to scroll */
            const char name[2] = {kid, '\0'};
            click_left_of(host, "Add", 200.0f);
            text(host, name);
            frame(host);
            press(host, KM_KEY_ENTER);
        }
        expect_tips_on_every_widget(host);
        const KmDrawCmd* const first = find_text(host, "Explorer");
        SUMMA_TEST_ASSERT(first != nullptr);
        if (first)
            point_at(host, first->as.text.x, first->as.text.y);
        host->engine.input.scroll_y = -1.0f;
        frame(host);
        expect_tips_on_every_widget(host);
        km_engine_resize(&host->engine, 640u, 400u); /* the end of the menu does not fit */
        frame(host);
        expect_tips_on_every_widget(host);
    }
}

/* ── The guide ───────────────────────────────────────────────────────────── */

#define GUIDE "(shell-guide shell)"
#define AT_PAGE(host, id) SUMMA_TEST_ASSERT(state_has(host, ":guide \"" id "\""))
#define NO_GUIDE(host) SUMMA_TEST_ASSERT(state_has(host, ":guide #f"))

static void ui(QbHost* host, const char* source, char* out, size_t cap) {
    char err[512] = {};
    SUMMA_TEST_ASSERT_MSG(km_cartridge_eval(host->ui_cart, source, out, cap, err, sizeof(err)), err);
}

static void import_guide(QbHost* host) {
    expect_ui(host,
              "(begin (import (quietbook guide) (quietbook guide-pages) (quietbook room-art) (quietbook room-music)"
              "  (quietbook room-play) (quietbook room-blocks) (quietbook room-scheme) (quietbook room-logic)"
              "  (quietbook room-write) (quietbook host) (quietbook guide-gates) (quietbook playback)"
              "  (quietbook function-catalog) (quietbook blocks-compiler) (simplogic kernel))"
              "  (define (kid-work) (map (lambda (name summary) (summary (shell-room-state shell name)))"
              "    '(art music play blocks scheme logic write)"
              "    (list room-art-state-summary room-music-state-summary room-play-state-summary"
              "      room-blocks-state-summary room-scheme-state-summary room-logic-state-summary"
              "      room-write-state-summary)))"
              "  (define (kid-files) (map qb/storage-list '(\"explorer\" \"shared\")))"
              "  (define (same-as-before?) (and (equal? work (kid-work)) (equal? files (kid-files))))"
              "  (define work #f) (define files #f)"
              "  (define examples (let loop ((pages guide-pages)) (cond ((null? pages) '())"
              "    ((page-part (car pages) 'example) (cons (page-id (car pages)) (loop (cdr pages))))"
              "    (else (loop (cdr pages)))))) #t)",
              "#t");
    /* Where things are in the example, on its own screen. */
    expect_ui(
        host,
        "(begin"
        "  (define (example) (guide-state " GUIDE "))"
        "  (define (center t)"
        "    (list (inexact (+ (car t) (/ (caddr t) 2))) (inexact (+ (cadr t) (/ (cadddr t) 2)))))"
        "  (define (starts? items start) (or (null? start) (and (pair? items) (equal? (car items) (car start))"
        "    (starts? (cdr items) (cdr start)))))"
        "  (define (target targets . action) (let loop ((rest targets))"
        "    (cond ((null? rest) (list action 'not 'in (map cddddr targets)))"
        "      ((starts? (cddddr (car rest)) action) (center (car rest))) (else (loop (cdr rest))))))"
        "  (define (cddddr items) (cdr (cdddr items)))"
        "  (define (blocks-target . action) (apply target (room-blocks-targets (example)) action))"
        "  (define (code-target . action) (apply target (room-scheme-targets) action))"
        "  (define (logic-target . action) (apply target (room-logic-targets (example)) action))"
        "  (define (part name) (let loop ((nodes (circuit-nodes (room-logic-circuit (example)))))"
        "    (if (string=? (node-label (car nodes)) name) (car nodes) (loop (cdr nodes)))))"
        "  (define (on-canvas x y) (let ((at (room-logic-world->screen (example) x y))) (list (car at) (cdr at))))"
        "  (define (body name) (let ((n (part name))) (on-canvas (+ (node-x n) 40) (+ (node-y n) 20))))"
        "  (define (gate? n) (memq (node-kind n) '(AND OR NAND NOR XOR XNOR)))"
        "  (define (output name) (let ((n (part name)))"
        "    (on-canvas (+ (node-x n) 80) (+ (node-y n) (if (gate? n) 40 20)))))"
        "  (define (input name pin) (let ((n (part name)))"
        "    (on-canvas (node-x n) (+ (node-y n) 20 (* 40 pin)))))"
        "  #t)",
        "#t");
}

static void remember_work(QbHost* host) {
    expect_ui(host, "(begin (set! work (kid-work)) (set! files (kid-files)) #t)", "#t");
}

static void tap_f1(QbHost* host) {
    press(host, KM_KEY_F1);
    frame(host);
}

static void test_guide_from_every_room(void) {
    static const char* const names[] = {"art", "music", "play", "blocks", "scheme", "logic", "write"};
    for (size_t i = 0u; i < sizeof(names) / sizeof(names[0]); ++i) {
        char want[64];
        snprintf(want, sizeof(want), ":guide \"%s\"", names[i]);
        new_data_dir();
        WITH_SHELL(host, names[i], false) {
            import_guide(host);
            press(host, 'd'); /* some work to keep */
            frames(host, 5);
            NO_GUIDE(host);
            for (int way = 0; way < 4; ++way) {
                remember_work(host);
                if (way % 2 == 0)
                    tap_f1(host);
                else
                    click(host, 1252.0f, 24.0f); /* the "?" */
                SUMMA_TEST_ASSERT_MSG(state_has(host, want), names[i]);
                frames(host, 40);
                expect_ui(host, "(same-as-before?)", "#t");
                if (way == 0) {
                    key_down(host, KM_KEY_ESCAPE);
                    frame(host);
                } else if (way == 1) {
                    key_down(host, KM_KEY_F1);
                    frame(host);
                    host->engine.input.keys_down[KM_KEY_F1] = false;
                    frame(host);
                    frame(host);
                } else {
                    const KmDrawCmd* const close = find_text(host, "Close");
                    SUMMA_TEST_ASSERT(close != nullptr);
                    host->engine.input.mouse_x                      = close ? close->as.text.x : 0.0f;
                    host->engine.input.mouse_y                      = close ? close->as.text.y : 0.0f;
                    host->engine.input.mouse_pressed[KM_MOUSE_LEFT] = true;
                    frame(host);
                }
                NO_GUIDE(host); /* the room has not run again yet */
                expect_ui(host, "(same-as-before?)", "#t");
                frame(host);
                host->engine.input.keys_down[KM_KEY_ESCAPE] = false;
                frame(host);
                SUMMA_TEST_ASSERT(!SWITCHER(host)); /* the Esc was for the guide */
            }
        }
    }
}

static void example_mouse(QbHost* host, float x, float y, bool down) {
    char  out[128] = {};
    float left = 0.0f, top = 0.0f, w = 0.0f, h = 0.0f;
    ui(host, "(guide-example-rect " GUIDE ")", out, sizeof(out));
    SUMMA_TEST_ASSERT_MSG(sscanf(out, "(%f %f %f %f)", &left, &top, &w, &h) == 4, out);
    KmInputState* const in = &host->engine.input;
    x                      = left + x * w;
    y                      = top + y * h;
    in->mouse_dx           = x - in->mouse_x;
    in->mouse_dy           = y - in->mouse_y;
    in->mouse_x            = x;
    in->mouse_y            = y;
    if (down && !in->mouse_down[KM_MOUSE_LEFT])
        in->mouse_pressed[KM_MOUSE_LEFT] = true;
    if (!down && in->mouse_down[KM_MOUSE_LEFT])
        in->mouse_released[KM_MOUSE_LEFT] = true;
    in->mouse_down[KM_MOUSE_LEFT] = down;
    frame(host);
}

static void type_keys(QbHost* host, const char* keys) {
    for (; *keys; ++keys)
        press(host, *keys);
}

/* A place in the example, which `at` gives as (x y), in parts of its size. */
static void example_place(QbHost* host, const char* at, float* x, float* y) {
    char source[512] = {};
    char out[4096]   = {};
    snprintf(source,
             sizeof(source),
             "(let* ((size (guide-example-size " GUIDE ")) (w (car size)) (h (cdr size)))"
             " (qb/view-begin! 0 0 w h w h #f)"
             " (let ((at %s)) (qb/view-end!) (list (/ (car at) w) (/ (cadr at) h))))",
             at);
    ui(host, source, out, sizeof(out));
    SUMMA_TEST_ASSERT_MSG(sscanf(out, "(%f %f)", x, y) == 2, out);
}

/* The mouse goes to `from`, and then with the button down to `to`. */
static void example_drag(QbHost* host, const char* from, const char* to) {
    float x = 0.0f, y = 0.0f, to_x = 0.0f, to_y = 0.0f;
    example_place(host, from, &x, &y);
    example_place(host, to, &to_x, &to_y);
    example_mouse(host, x, y, false);
    example_mouse(host, x, y, true);
    example_mouse(host, to_x, to_y, true);
    example_mouse(host, to_x, to_y, true);
    example_mouse(host, to_x, to_y, false);
}

static void example_click(QbHost* host, const char* at) {
    example_drag(host, at, at);
}

/* Rubs out some letters before the cursor, types others, and clicks Run. */
static void fix_code(QbHost* host, int letters, const char* typed) {
    for (int i = 0; i < letters; ++i)
        press(host, KM_KEY_BACKSPACE);
    type_keys(host, typed);
    example_click(host, "(code-target 'run)");
}

static void press_times(QbHost* host, int key, int times) {
    for (int i = 0; i < times; ++i)
        press(host, key);
}

static void press_ctrl(QbHost* host, int key) {
    host->engine.input.mods = KM_MOD_CTRL;
    key_down(host, key);
    frame(host);
    host->engine.input.keys_down[key] = false;
    host->engine.input.mods           = 0u;
    frame(host);
}

/* Does what the page asks for, as a kid would. */
static void complete_example(QbHost* host, const char* id) {
    if (strcmp(id, "rooms") == 0) {
        press(host, '2');
    } else if (strcmp(id, "tips") == 0) {
        example_mouse(host, 0.5f, 0.5f, false);
        example_mouse(host, 0.31f, 0.965f, false);
        frames(host, 40);
    } else if (strcmp(id, "art-keys") == 0) {
        type_keys(host, "qsc");
    } else if (strcmp(id, "art-shapes") == 0) {
        type_keys(host, "   ");
    } else if (strcmp(id, "art-mix") == 0) {
        key_down(host, 'q');
        frame(host);
        press(host, 's');
        host->engine.input.keys_down['q'] = false;
        frame(host);
    } else if (strcmp(id, "art-mouse") == 0) {
        for (int i = 0; i < 12; ++i)
            example_mouse(host, 0.3f + 0.02f * (float)i, 0.5f, true);
        example_mouse(host, 0.6f, 0.5f, false);
    } else if (strcmp(id, "art-type") == 0) {
        press(host, KM_KEY_TAB);
        type_keys(host, "hi");
    } else if (strcmp(id, "art-turtle") == 0) {
        press(host, KM_KEY_F2);
        type_keys(host, "forward 90");
        press(host, KM_KEY_ENTER);
    } else if (strcmp(id, "art-time") == 0) {
        type_keys(host, "[[[[[");
    } else if (strcmp(id, "music-notes") == 0) {
        type_keys(host, "p");
    } else if (strcmp(id, "music-drums") == 0) {
        type_keys(host, "4");
    } else if (strcmp(id, "music-change") == 0) {
        press(host, KM_KEY_F2);
        click_text(host, "trumpet");
    } else if (strcmp(id, "music-loop") == 0) {
        type_keys(host, " asd");
    } else if (strcmp(id, "music-speed") == 0) {
        type_keys(host, "]]");
    } else if (strcmp(id, "play-words") == 0) {
        type_keys(host, "cat");
    } else if (strcmp(id, "play-say") == 0) {
        press(host, KM_KEY_ENTER);
    } else if (strcmp(id, "play-sums") == 0) {
        type_keys(host, "2+3");
    } else if (strcmp(id, "play-patterns") == 0) {
        type_keys(host, "2 4 6");
    } else if (strcmp(id, "blocks-add") == 0) {
        type_keys(host, "aaa");
    } else if (strcmp(id, "blocks-move") == 0) {
        host->engine.input.mods = KM_MOD_SHIFT;
        press(host, KM_KEY_DOWN);
        host->engine.input.mods = 0u;
    } else if (strcmp(id, "blocks-numbers") == 0) {
        example_click(host, "(blocks-target 'slot 0)");
        type_keys(host, "100");
        press(host, KM_KEY_ENTER);
        press(host, 'r');
    } else if (strcmp(id, "blocks-repeat") == 0) {
        example_click(host, "(blocks-target 'slot 0)");
        type_keys(host, "4");
        press(host, KM_KEY_ENTER);
        press(host, 'r');
    } else if (strcmp(id, "blocks-if") == 0) {
        example_click(host, "(blocks-target 'slot 0 '(1 2))");
        type_keys(host, "9");
        press(host, KM_KEY_ENTER);
        press(host, 'r');
    } else if (strcmp(id, "blocks-questions") == 0) {
        example_drag(host, "(blocks-target 'palette '>)", "(blocks-target 'slot 0)");
    } else if (strcmp(id, "blocks-steps") == 0 || strcmp(id, "mistakes") == 0) {
        press_times(host, KM_KEY_F7, 3);
    } else if (strcmp(id, "blocks-mistakes") == 0) {
        example_click(host, "(blocks-target 'slot 0)");
        example_click(host, "(blocks-target 'choose 1)");
        press(host, 'r');
    } else if (strcmp(id, "blocks-code") == 0) {
        press(host, 'e');
    } else if (strcmp(id, "code-lines") == 0) {
        fix_code(host, 2, "90");
    } else if (strcmp(id, "code-parens") == 0) {
        fix_code(host, 0, ")");
    } else if (strcmp(id, "code-quotes") == 0) {
        fix_code(host, 0, "\"");
    } else if (strcmp(id, "code-draw") == 0) {
        fix_code(host, 4, "draw");
    } else if (strcmp(id, "code-variables") == 0) {
        fix_code(host, 2, "50");
    } else if (strcmp(id, "code-functions") == 0) {
        fix_code(host, 0, "(box 60)");
    } else if (strcmp(id, "code-suggestions") == 0) {
        type_keys(host, "(forw");
        press(host, KM_KEY_TAB);
    } else if (strcmp(id, "code-library") == 0) {
        example_click(host, "(code-target 'functions)");
        press(host, KM_KEY_ENTER);
    } else if (strcmp(id, "code-squiggles") == 0) {
        fix_code(host, 3, "ard");
    } else if (strcmp(id, "code-blocks") == 0) {
        example_click(host, "(code-target 'blocks)");
    } else if (strcmp(id, "functions") == 0) {
        type_keys(host, "circle");
    } else if (strncmp(id, "functions-", 10u) == 0) {
        press(host, KM_KEY_TAB);
    } else if (strcmp(id, "mistakes-number") == 0) {
        fix_code(host, 2, "90");
    } else if (strcmp(id, "mistakes-order") == 0) {
        fix_code(host, 0, "(color \"coral\")");
    } else if (strcmp(id, "mistakes-name") == 0) {
        fix_code(host, 1, "er");
    } else if (strcmp(id, "logic-switches") == 0) {
        example_click(host, "(body \"SWITCH\")");
    } else if (strcmp(id, "logic-wires") == 0) {
        example_drag(host, "(output \"SWITCH\")", "(input \"LIGHT\" 0)");
    } else if (strcmp(id, "logic-lights") == 0) {
        example_click(host, "(logic-target 'palette 'OUTPUT)");
        example_click(host, "'(450.0 450.0)");
    } else if (strcmp(id, "logic-tidy") == 0) {
        press(host, 't');
    } else if (strcmp(id, "logic-names") == 0) {
        example_click(host, "(body \"LIGHT\")");
        press(host, 'n');
        press_ctrl(host, 'a');
        type_keys(host, "Lamp");
        press(host, KM_KEY_ENTER);
    } else if (strcmp(id, "logic-clock") == 0) {
        press(host, 'p');
    } else if (strcmp(id, "logic-waves") == 0) {
        type_keys(host, "wp");
    } else if (strcmp(id, "logic-computer") == 0) {
        type_keys(host, "8");
        press(host, KM_KEY_ENTER);
        press(host, 'p');
    } else if (strcmp(id, "gates") == 0) {
        example_click(host, "(body \"SWITCH A\")");
        example_click(host, "(body \"SWITCH B\")");
    } else if (strncmp(id, "gate-", 5u) == 0) {
        for (int i = strcmp(id, "gate-not") == 0 ? 1 : 3; i >= 0; --i) {
            char row[64];
            snprintf(row, sizeof(row), "(center (gate-table-row-rect %d))", i);
            example_click(host, row);
        }
    } else if (strcmp(id, "adder") == 0) {
        example_click(host, "(logic-target 'palette 'XOR)");
        example_click(host, "'(450.0 450.0)");
    } else if (strcmp(id, "adder-sum") == 0) {
        example_drag(host, "(output \"A\")", "(input \"XOR\" 0)");
        example_drag(host, "(output \"B\")", "(input \"XOR\" 1)");
        example_drag(host, "(output \"XOR\")", "(input \"SUM\" 0)");
    } else if (strcmp(id, "adder-carry") == 0) {
        example_drag(host, "(output \"B\")", "(input \"AND\" 0)"); /* either way around */
        example_drag(host, "(output \"A\")", "(input \"AND\" 1)");
        example_drag(host, "(output \"AND\")", "(input \"CARRY\" 0)");
    } else if (strcmp(id, "adder-try") == 0) {
        example_click(host, "(body \"A\")");
        example_click(host, "(body \"B\")");
    } else if (strcmp(id, "write-words") == 0) {
        type_keys(host, "a red fox");
    } else if (strcmp(id, "write-save") == 0) {
        press_ctrl(host, 's');
    } else if (strcmp(id, "write-print") == 0) {
        press_ctrl(host, 'p');
    } else {
        SUMMA_TEST_ASSERT_MSG(false, id);
    }
    /* A program or a clock takes a while. */
    char met[8] = {};
    for (int i = 0; i < 600 && strcmp(met, "#t") != 0; ++i) {
        frame(host);
        ui(host, "(guide-goal-met? " GUIDE ")", met, sizeof(met));
    }
}

/* The first Esc can be for a list in the example. */
static void leave_guide(QbHost* host) {
    char open[8] = {};
    for (int i = 0; i < 2; ++i) {
        ui(host, "(guide-open? " GUIDE ")", open, sizeof(open));
        if (strcmp(open, "#t") == 0)
            press(host, KM_KEY_ESCAPE);
    }
    NO_GUIDE(host);
}

/* Every fourth live example, so that the four tests can run at the same time. */
static void try_live_examples(size_t first) {
    new_data_dir();
    WITH_SHELL(host, "art", false) {
        import_guide(host);
        type_keys(host, "qwe");
        remember_work(host);
        char out[64] = {};
        ui(host, "(length examples)", out, sizeof(out));
        const size_t count = strtoul(out, nullptr, 10);
        SUMMA_TEST_ASSERT(count >= 67u);
        for (size_t i = first; i < count; i += 4u) {
            char id[64]      = {};
            char source[192] = {};
            tap_f1(host);
            snprintf(source, sizeof(source), "(list-ref examples %zu)", i);
            ui(host, source, id, sizeof(id));
            snprintf(source, sizeof(source), "(begin (guide-open! " GUIDE " '%s #f '(art music play)) #t)", id);
            expect_ui(host, source, "#t");
            frames(host, 90); /* what runs by itself does not meet the goal */
            SUMMA_TEST_ASSERT_MSG(!shows(host, "You did it! Keep playing if you like."), id);
            SUMMA_TEST_ASSERT(!shows(host, "You did it! Keep playing if you like."));
            complete_example(host, id);
            frame(host);
            SUMMA_TEST_ASSERT_MSG(shows(host, "You did it! Keep playing if you like."), id);

            press_ctrl(host, 's'); /* cannot save over a kid's work */
            click_text(host, "Start over");
            expect_ui(host, "(guide-goal-met? " GUIDE ")", "#f");
            complete_example(host, id);
            expect_ui(host, "(guide-goal-met? " GUIDE ")", "#t");
            press(host, KM_KEY_F4);
            expect_ui(host, "(guide-goal-met? " GUIDE ")", "#f");
            leave_guide(host);
            expect_ui(host, "(equal? (car work) (car (kid-work)))", "#t"); /* Art ran again, and is the same */
            expect_ui(host, "(same-as-before?)", "#t");
        }
        press(host, 'q');
        SUMMARY(host, "marks=4");
    }
}

static void test_live_examples_1(void) {
    try_live_examples(0u);
}

static void test_live_examples_2(void) {
    try_live_examples(1u);
}

static void test_live_examples_3(void) {
    try_live_examples(2u);
}

static void test_live_examples_4(void) {
    try_live_examples(3u);
}

static void test_guide_pages_fit(void) {
    static const uint32_t sizes[][2] = {{1280u, 800u}, {1024u, 768u}};
    new_data_dir();
    WITH_SHELL(host, "art", false) {
        import_guide(host);
        for (size_t i = 0u; i < 2u; ++i) {
            km_engine_resize(&host->engine, sizes[i][0], sizes[i][1]);
            expect_ui(host, "(guide-problems " GUIDE ")", "()");
            char out[16] = {};
            ui(host, "(length guide-pages)", out, sizeof(out));
            const size_t count = strtoul(out, nullptr, 10);
            tap_f1(host);
            expect_ui(host, "(begin (guide-open! " GUIDE " 'around #f '()) #t)", "#t");
            for (size_t page = 0u; page < count; ++page) {
                frame(host);
                /* Every word that a page itself says is on the screen, and so are those in its picture. */
                const KmDrawList* const dl   = &host->engine.draw;
                KmRect                  clip = {0.0f, 0.0f, (float)sizes[i][0], (float)sizes[i][1]};
                bool                    in   = true;
                for (size_t c = 0u; c < dl->count; ++c) {
                    const KmDrawCmd* const cmd = &dl->cmds[c];
                    if (cmd->kind == KM_CMD_CLIP)
                        in = !cmd->as.clip.enabled;
                    if (cmd->kind != KM_CMD_TEXT || !in)
                        continue;
                    const float w = 6.0f * cmd->as.text.scale * (float)cmd->as.text.len;
                    SUMMA_TEST_ASSERT_MSG(cmd->as.text.x >= clip.x && cmd->as.text.x + w <= clip.w + 6.0f &&
                                              cmd->as.text.y + 7.0f * cmd->as.text.scale <= clip.h,
                                          dl->str_buf + cmd->as.text.offset);
                }
                SUMMA_TEST_ASSERT(shows(host, "Next") == (page + 1u < count));
                press(host, KM_KEY_PGDN);
            }
            press(host, KM_KEY_PGUP);
            AT_PAGE(host, "parents-dark");
            press(host, KM_KEY_ESCAPE);
        }
    }
}

static void test_guide_search(void) {
    new_data_dir();
    WITH_SHELL(host, "art", false) {
        import_guide(host);
        expect_ui(host, "(map page-id (guide-find " GUIDE " \"Mix COL\"))", "(art-mix)");
        tap_f1(host);
        press(host, KM_KEY_F3);
        type_keys(host, "trumpet");
        SUMMA_TEST_ASSERT(shows(host, "Instruments") && !shows(host, "Getting around"));
        press(host, KM_KEY_ENTER);
        AT_PAGE(host, "music-change");
        SUMMA_TEST_ASSERT(shows(host, "Getting around")); /* the contents are back */

        click_text(host, "Find (F3)");
        type_keys(host, "drum");
        expect_ui(host, "(> (length (guide-find " GUIDE " \"drum\")) 1)", "#t");
        press(host, KM_KEY_DOWN);
        press(host, KM_KEY_ENTER);
        expect_ui(host, "(eq? (guide-page-id " GUIDE ") (page-id (cadr (guide-find " GUIDE " \"drum\"))))", "#t");

        press(host, KM_KEY_F3);
        type_keys(host, "zebrax");
        SUMMA_TEST_ASSERT(shows(host, "No page has that."));
        press(host, KM_KEY_ENTER);
        press(host, KM_KEY_BACKSPACE);
        press(host, KM_KEY_F3); /* gives up */
        SUMMA_TEST_ASSERT(shows(host, "Getting around"));
        press(host, KM_KEY_F3);
        type_keys(host, "turtle");
        click_text(host, "The turtle");
        AT_PAGE(host, "art-turtle");
        SUMMARY(host, "marks=0");
    }
}

static void test_guide_has_every_function_and_gate(void) {
    new_data_dir();
    WITH_SHELL(host, "art", false) {
        import_guide(host);
        /* The names that a search does not find on the page of their category. */
        expect_ui(host,
                  "(let loop ((entries function-catalog) (lost '()))"
                  "  (define (found? words) (let ((page (page-with (car entries)))) (memq page (guide-find " GUIDE
                  " words))))"
                  "  (define (page-with entry) (let next ((pages guide-pages))"
                  "    (cond ((null? pages) #f)"
                  "      ((equal? (page-part (car pages) 'functions) (list 'functions (function-category entry)))"
                  "       (car pages)) (else (next (cdr pages))))))"
                  "  (cond ((null? entries) lost)"
                  "    ((let every ((names (cons (function-name (car entries)) (function-aliases (car entries)))))"
                  "       (or (null? names) (and (found? (car names)) (every (cdr names)))))"
                  "     (loop (cdr entries) lost))"
                  "    (else (loop (cdr entries) (cons (function-name (car entries)) lost)))))",
                  "()");
        expect_ui(host,
                  "(map (lambda (id) (and (page-part (find-page id) 'example) #t))"
                  "  '(gate-not gate-and gate-or gate-xor gate-nand gate-nor gate-xnor))",
                  "(#t #t #t #t #t #t #t)");
        expect_ui(host,
                  "(let loop ((links error-pages) (lost '())) (cond ((null? links) lost)"
                  "  ((find-page (cdr (car links))) (loop (cdr links) lost))"
                  "  (else (loop (cdr links) (cons (car links) lost)))))",
                  "()");
    }
}

#define SEE_HOW "See how to fix it (F1)"

static void run_code(QbHost* host, const char* code) {
    char call[512];
    snprintf(call,
             sizeof(call),
             "(begin (room-scheme-load-code! (shell-room-state shell 'scheme) \"Test\" \"%s\" 0) #t)",
             code);
    expect_ui(host, call, "#t");
    press(host, KM_KEY_F5);
    frames(host, 60);
}

static void test_a_mistake_opens_its_page(void) {
    static const struct {
        const char* code;
        const char* page; /* as the state has it */
    } mistakes[] = {
        {"(dot 40", ":guide \"code-parens\""},
        {"(dot 40))", ":guide \"code-parens\""},
        {"(display \\\"hi)", ":guide \"code-quotes\""},
        {"(forwerd 60)", ":guide \"code-squiggles\""},
        {"(forward)", ":guide \"functions\""},
        {"(/ 1 0)", ":guide \"functions-numbers\""},
        {"(color \\\"bloo\\\")", ":guide \"blocks-mistakes\""},
        {"(car (list))", ":guide \"mistakes\""},
    };
    new_data_dir();
    WITH_SHELL(host, "scheme", false) {
        import_guide(host);
        for (size_t i = 0u; i < sizeof(mistakes) / sizeof(mistakes[0]); ++i) {
            run_code(host, mistakes[i].code);
            SUMMA_TEST_ASSERT_MSG(shows(host, SEE_HOW), mistakes[i].code);
            remember_work(host);
            click_text(host, SEE_HOW);
            SUMMA_TEST_ASSERT_MSG(state_has(host, mistakes[i].page), mistakes[i].code);
            leave_guide(host);
            expect_ui(host, "(same-as-before?)", "#t");
            tap_f1(host);
            SUMMA_TEST_ASSERT_MSG(state_has(host, mistakes[i].page), mistakes[i].code);
            leave_guide(host);
        }

        /* A program that Blocks cannot read says so, and leads to the same page. */
        run_code(host, "(dot 40)");
        SUMMA_TEST_ASSERT(!shows(host, SEE_HOW));
        tap_f1(host);
        AT_PAGE(host, "scheme");
        leave_guide(host);
        expect_ui(
            host, "(begin (room-scheme-load-code! (shell-room-state shell 'scheme) \"Test\" \"(dot 40\" 0) #t)", "#t");
        click_text(host, "Open in Blocks (F4)");
        IN_ROOM(host, "scheme");
        tap_f1(host);
        AT_PAGE(host, "code-parens");
    }
    WITH_SHELL(host, "blocks", false) {
        import_guide(host);
        open_blocks(host, "(color \\\"bloo\\\")");
        frames(host, 60);
        click_text(host, SEE_HOW);
        AT_PAGE(host, "blocks-mistakes");
        leave_guide(host);
        tap_f1(host);
        AT_PAGE(host, "blocks-mistakes");
        leave_guide(host);
        open_blocks(host, "(dot 40)");
        frames(host, 60);
        tap_f1(host);
        AT_PAGE(host, "blocks");
    }
}

/* The rooms on the pages run programs and show circuits of their own. */
static void test_guide_leaves_programs_and_circuits(void) {
    new_data_dir();
    WITH_SHELL(host, "blocks", false) {
        import_guide(host);
        open_blocks(host, "(circle 33)");
        frames(host, 60);
        const uint64_t seq = host->eval_seq;
        expect_ui(host, "(list-ref (car (qb/sandbox-turtle-ops)) 5)", "33.0");
        tap_f1(host);
        expect_ui(host, "(begin (guide-open! " GUIDE " 'blocks-repeat #f '()) #t)", "#t");
        frames(host, 30);
        complete_example(host, "blocks-repeat");
        expect_ui(host, "(guide-goal-met? " GUIDE ")", "#t");
        leave_guide(host);
        frames(host, 5);
        SUMMA_TEST_ASSERT(host->eval_seq == seq);
        expect_ui(host, "(list-ref (car (qb/sandbox-turtle-ops)) 5)", "33.0");
    }
    WITH_SHELL(host, "logic", false) {
        import_guide(host);
        press(host, '2');
        frame(host);
        const size_t before = host->engine.draw.count;
        tap_f1(host);
        expect_ui(host, "(begin (guide-open! " GUIDE " 'gate-and #f '()) #t)", "#t");
        frames(host, 5);
        leave_guide(host);
        frames(host, 2);
        SUMMA_TEST_ASSERT(host->engine.draw.count == before);
    }
}

static void test_guide_moves_around(void) {
    new_data_dir();
    WITH_SHELL(host, "play", false) {
        import_guide(host);
        tap_f1(host);
        AT_PAGE(host, "play");
        press(host, KM_KEY_PGDN);
        AT_PAGE(host, "play-words");
        press(host, KM_KEY_LEFT); /* belongs to the example */
        AT_PAGE(host, "play-words");
        click_text(host, "Back");
        AT_PAGE(host, "play");
        press(host, KM_KEY_LEFT);
        AT_PAGE(host, "music-speed");
        click_text(host, "For parents");
        AT_PAGE(host, "parents");
        click_text(host, "Family words");
        AT_PAGE(host, "parents-words");
        click_text(host, "Look at: Play");
        AT_PAGE(host, "play");
        SUMMA_TEST_ASSERT(host->engine.input.text_len == 0u);
        press(host, KM_KEY_F5); /* reads it, which must do no harm */
        AT_PAGE(host, "play");

        click_text(host, "Logic");
        AT_PAGE(host, "logic");
        press(host, KM_KEY_F6);
        NO_GUIDE(host);
        IN_ROOM(host, "logic");
        tap_f1(host);
        click_text(host, "Write"); /* a room that is not turned on */
        AT_PAGE(host, "write");
        SUMMA_TEST_ASSERT(!shows(host, "Try it in the room"));
        press(host, KM_KEY_F6);
        AT_PAGE(host, "write");

        /* Esc closes the instruments of the example first, as in the room. */
        click_text(host, "Music");
        click_text(host, "Instruments");
        press(host, KM_KEY_F2);
        SUMMA_TEST_ASSERT(shows(host, "steel-drum"));
        press(host, KM_KEY_ESCAPE);
        AT_PAGE(host, "music-change");
        SUMMA_TEST_ASSERT(!shows(host, "steel-drum"));
        press(host, KM_KEY_ESCAPE);
        NO_GUIDE(host);
    }
}

static void test_guide_in_the_menus(void) {
    new_data_dir();
    WITH_SHELL(host, "art", false) {
        press(host, KM_KEY_ESCAPE);
        click_text(host, "Guide");
        AT_PAGE(host, "art");
        press(host, KM_KEY_ESCAPE);
        NO_GUIDE(host);
        SUMMA_TEST_ASSERT(!SWITCHER(host));

        press(host, KM_KEY_F10);
        click_text(host, "Guide");
        AT_PAGE(host, "parents");
        SUMMA_TEST_ASSERT(shows(host, "For parents: the Parent Menu"));
        click(host, 700.0f, 400.0f); /* a picture of the menu does nothing */
        type_keys(host, "ab");
        press(host, KM_KEY_ENTER);
        press(host, KM_KEY_ESCAPE);
        NO_GUIDE(host);
        SUMMA_TEST_ASSERT(MENU(host));
        SUMMARY(host, ":profile \"explorer\"");
        press(host, KM_KEY_F10);
        SUMMA_TEST_ASSERT(!MENU(host));

        tap_f1(host);
        press(host, KM_KEY_F10);
        NO_GUIDE(host);
        SUMMA_TEST_ASSERT(MENU(host));
        SUMMARY(host, "marks=0");
    }
}

static void test_guide_in_littles_mode(void) {
    static const char* const names[] = {"music", "art"};
    new_data_dir();
    for (size_t i = 0u; i < 2u; ++i) {
        WITH_SHELL(host, names[i], true) {
            import_guide(host);
            frame(host);
            click(host, 1252.0f, 24.0f);
            SUMMA_TEST_ASSERT(state_has(host, i == 0u ? ":guide \"music\"" : ":guide \"art\""));
            SUMMA_TEST_ASSERT(!shows(host, "Getting around") && !shows(host, "Blocks") && !shows(host, "For parents"));
            press(host, KM_KEY_PGUP); /* there is nothing before it */
            SUMMA_TEST_ASSERT(state_has(host, i == 0u ? ":guide \"music\"" : ":guide \"art\""));
            for (int n = 0; n < 20; ++n)
                press(host, KM_KEY_PGDN);
            SUMMA_TEST_ASSERT(state_has(host, i == 0u ? ":guide \"music-speed\"" : ":guide \"art-time\""));
            expect_ui(host, "(guide-find " GUIDE " \"butterfly family\")", "()");
            press(host, KM_KEY_F6);
            NO_GUIDE(host);
            SUMMA_TEST_ASSERT(state_has(host, i == 0u ? ":room \"music\"" : ":room \"art\""));
        }
    }
}

/* A grown-up made the screen dark, so F1 does not light it up. */
static void test_guide_and_no_screen_music(void) {
    new_data_dir();
    WITH_SHELL(host, "music", false) {
        press(host, KM_KEY_F10);
        click_text(host, NO_SCREEN);
        press(host, KM_KEY_F10);
        tap_f1(host);
        NO_GUIDE(host);
        click(host, 1252.0f, 24.0f);
        NO_GUIDE(host);
        SUMMA_TEST_ASSERT(MESSAGE(host));
        press(host, KM_KEY_F10);
        tap_f1(host);
        AT_PAGE(host, "parents");
    }
}

static void test_guide_pauses_everything(void) {
    new_data_dir();
    WITH_SHELL(host, "blocks", false) {
        frames(host, 30); /* Blocks runs its program when it opens */
        SUMMA_TEST_ASSERT(host->playback.playing && !host->playback.paused);
        tap_f1(host);
        const size_t step = host->playback.step;
        frames(host, 180);
        SUMMA_TEST_ASSERT(host->playback.step == step && host->playback.paused);
        press(host, KM_KEY_ESCAPE);
        SUMMA_TEST_ASSERT(!host->playback.paused);
        frames(host, 60);
        SUMMA_TEST_ASSERT(host->playback.step > step);

        press(host, KM_KEY_F6); /* one that the kid paused stays paused */
        SUMMA_TEST_ASSERT(host->playback.paused);
        tap_f1(host);
        press(host, KM_KEY_ESCAPE);
        SUMMA_TEST_ASSERT(host->playback.paused);
    }
    WITH_SHELL(host, "music", false) {
        import_guide(host);
        type_keys(host, " asd");
        tap_f1(host);
        remember_work(host);
        frames(host, 180);
        expect_ui(host, "(same-as-before?)", "#t"); /* the loop stands still */
        press(host, KM_KEY_ESCAPE);
        frames(host, 60);
        expect_ui(host, "(same-as-before?)", "#f");
    }
}

static void test_guide_keys_stay_out_of_the_room(void) {
    new_data_dir();
    WITH_SHELL(host, "art", false) {
        import_guide(host);
        type_keys(host, "qw");
        remember_work(host);
        tap_f1(host);
        type_keys(host, "abc [ ");
        press(host, KM_KEY_TAB);
        press(host, KM_KEY_F2);
        host->engine.input.mods = KM_MOD_SHIFT; /* would arm Sticky Shift */
        frame(host);
        host->engine.input.mods = 0u;
        frame(host);
        for (float x = 20.0f; x < 1280.0f; x += 180.0f)
            click(host, x, 560.0f);
        expect_ui(host, "(same-as-before?)", "#t");
        if (state_has(host, ":guide \""))
            press(host, KM_KEY_ESCAPE);
        SUMMA_TEST_ASSERT(!shows(host, "SHIFT"));
        SUMMARY(host, "marks=2");

        tap_f1(host);
        key_down(host, KM_KEY_ESCAPE);
        frames(host, 3);
        NO_GUIDE(host);
        SUMMA_TEST_ASSERT(!SWITCHER(host)); /* while Esc is held */
        host->engine.input.keys_down[KM_KEY_ESCAPE] = false;
        frame(host);
        press(host, KM_KEY_ESCAPE);
        SUMMA_TEST_ASSERT(SWITCHER(host));
    }
}

/* Bazel runs parts of this suite at the same time, and tells each one which part it is. */
static bool in_shard(void) {
    static unsigned long next   = 0u;
    const char* const    total  = getenv("TEST_TOTAL_SHARDS");
    const char* const    index  = getenv("TEST_SHARD_INDEX");
    const unsigned long  shards = total ? strtoul(total, nullptr, 10) : 0u;
    const unsigned long  test   = next++;
    return shards == 0u || !index || test % shards == strtoul(index, nullptr, 10);
}

#define RUN_IN_SHARD(test)        \
    do {                          \
        if (in_shard())           \
            SUMMA_TEST_RUN(test); \
    } while (0)

int main(int argc, char** argv) {
    const char* const runfiles = getenv("TEST_SRCDIR");
    snprintf(g_runfiles, sizeof(g_runfiles), "%s", runfiles ? runfiles : ".");
    const char* const status  = getenv("TEST_SHARD_STATUS_FILE"); /* says that this file knows about shards */
    FILE* const       touched = status ? fopen(status, "w") : nullptr;
    if (touched)
        fclose(touched);
    summa_test_begin("qb_shell", argc, argv);
    RUN_IN_SHARD(test_switcher);
    RUN_IN_SHARD(test_the_scheme_room_is_called_code);
    RUN_IN_SHARD(test_no_library_draws_scheme);
    RUN_IN_SHARD(test_held_keys_stay_out_of_the_new_room);
    RUN_IN_SHARD(test_blocks_graduate);
    RUN_IN_SHARD(test_blocks_reruns_after_scheme);
    RUN_IN_SHARD(test_speeds_and_buttons);
    RUN_IN_SHARD(test_draw_in_code);
    RUN_IN_SHARD(test_a_failing_draw_says_so_once);
    RUN_IN_SHARD(test_draw_there_and_back);
    RUN_IN_SHARD(test_animated_starters);
    RUN_IN_SHARD(test_a_failing_step_stays);
    RUN_IN_SHARD(test_highlight_keeps_time_with_speech);
    RUN_IN_SHARD(test_catalog_has_every_native);
    RUN_IN_SHARD(test_catalog_examples_run);
    RUN_IN_SHARD(test_one_program_there_and_back);
    RUN_IN_SHARD(test_switching_rooms_carries_nothing);
    RUN_IN_SHARD(test_code_that_cannot_be_read_stays);
    RUN_IN_SHARD(test_unsaved_work_is_kept);
    RUN_IN_SHARD(test_a_line_of_code_opens_there);
    RUN_IN_SHARD(test_every_code_starter_opens_in_blocks);
    RUN_IN_SHARD(test_each_kid_has_a_program);
    RUN_IN_SHARD(test_functions_panel);
    RUN_IN_SHARD(test_suggestions);
    RUN_IN_SHARD(test_blocks_field);
    RUN_IN_SHARD(test_logic_names);
    RUN_IN_SHARD(test_logic_programs);
    RUN_IN_SHARD(test_littles);
    RUN_IN_SHARD(test_littles_is_remembered);
    RUN_IN_SHARD(test_instrument_picker);
    RUN_IN_SHARD(test_no_screen_music);
    RUN_IN_SHARD(test_write_room_setting);
    RUN_IN_SHARD(test_kids);
    RUN_IN_SHARD(test_usb_pack);
    RUN_IN_SHARD(test_play_suggests_words);
    RUN_IN_SHARD(test_sticky_shift_badge);
    RUN_IN_SHARD(test_quit_saves_the_story);
    RUN_IN_SHARD(test_menu_closes);
    RUN_IN_SHARD(test_menus_hide_the_art_preview);
    RUN_IN_SHARD(test_tips_wait_and_hide);
    RUN_IN_SHARD(test_holding_f1_labels_everything);
    RUN_IN_SHARD(test_no_tips_in_no_screen_music);
    RUN_IN_SHARD(test_music_controls_explain_themselves);
    RUN_IN_SHARD(test_every_room_tile_has_a_tip);
    RUN_IN_SHARD(test_every_parent_menu_control_has_a_tip);
    RUN_IN_SHARD(test_guide_from_every_room);
    RUN_IN_SHARD(test_live_examples_1);
    RUN_IN_SHARD(test_live_examples_2);
    RUN_IN_SHARD(test_live_examples_3);
    RUN_IN_SHARD(test_live_examples_4);
    RUN_IN_SHARD(test_guide_pages_fit);
    RUN_IN_SHARD(test_guide_search);
    RUN_IN_SHARD(test_guide_has_every_function_and_gate);
    RUN_IN_SHARD(test_a_mistake_opens_its_page);
    RUN_IN_SHARD(test_guide_leaves_programs_and_circuits);
    RUN_IN_SHARD(test_guide_moves_around);
    RUN_IN_SHARD(test_guide_in_the_menus);
    RUN_IN_SHARD(test_guide_in_littles_mode);
    RUN_IN_SHARD(test_guide_and_no_screen_music);
    RUN_IN_SHARD(test_guide_pauses_everything);
    RUN_IN_SHARD(test_guide_keys_stay_out_of_the_room);
    return summa_test_end();
}
