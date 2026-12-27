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
    static const char* const libraries[] = {"shell",
                                            "profiles",
                                            "theme",
                                            "tooltip",
                                            "room_art",
                                            "room_music",
                                            "instrument-pictures",
                                            "room_play",
                                            "play-pictures",
                                            "play-words",
                                            "room_blocks",
                                            "room_scheme",
                                            "function-catalog",
                                            "playback",
                                            "room_logic",
                                            "logic-programs",
                                            "room_write"};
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
        SUMMA_TEST_ASSERT(shows(host, "This ( has no matching )."));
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
        press(host, KM_KEY_F1); /* a short press is for the user guide */
        SUMMA_TEST_ASSERT(!shows(host, "Forward"));
        key_down(host, KM_KEY_F1);
        frames(host, 20);
        SUMMA_TEST_ASSERT(!shows(host, "Forward"));
        frames(host, 15);
        SUMMA_TEST_ASSERT(shows(host, "Forward") && shows(host, "Back") && shows(host, "Space"));
        SUMMARY(host, "marks=0");
        host->engine.input.keys_down[KM_KEY_F1] = false;
        frame(host);
        SUMMA_TEST_ASSERT(!shows(host, "Forward"));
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
            SUMMA_TEST_ASSERT(n == 6u + (size_t)pass);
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

int main(int argc, char** argv) {
    const char* const runfiles = getenv("TEST_SRCDIR");
    snprintf(g_runfiles, sizeof(g_runfiles), "%s", runfiles ? runfiles : ".");
    summa_test_begin("qb_shell", argc, argv);
    SUMMA_TEST_RUN(test_switcher);
    SUMMA_TEST_RUN(test_the_scheme_room_is_called_code);
    SUMMA_TEST_RUN(test_no_library_draws_scheme);
    SUMMA_TEST_RUN(test_held_keys_stay_out_of_the_new_room);
    SUMMA_TEST_RUN(test_blocks_graduate);
    SUMMA_TEST_RUN(test_blocks_reruns_after_scheme);
    SUMMA_TEST_RUN(test_speeds_and_buttons);
    SUMMA_TEST_RUN(test_draw_in_code);
    SUMMA_TEST_RUN(test_a_failing_draw_says_so_once);
    SUMMA_TEST_RUN(test_draw_there_and_back);
    SUMMA_TEST_RUN(test_animated_starters);
    SUMMA_TEST_RUN(test_a_failing_step_stays);
    SUMMA_TEST_RUN(test_highlight_keeps_time_with_speech);
    SUMMA_TEST_RUN(test_catalog_has_every_native);
    SUMMA_TEST_RUN(test_catalog_examples_run);
    SUMMA_TEST_RUN(test_one_program_there_and_back);
    SUMMA_TEST_RUN(test_switching_rooms_carries_nothing);
    SUMMA_TEST_RUN(test_code_that_cannot_be_read_stays);
    SUMMA_TEST_RUN(test_unsaved_work_is_kept);
    SUMMA_TEST_RUN(test_a_line_of_code_opens_there);
    SUMMA_TEST_RUN(test_every_code_starter_opens_in_blocks);
    SUMMA_TEST_RUN(test_each_kid_has_a_program);
    SUMMA_TEST_RUN(test_functions_panel);
    SUMMA_TEST_RUN(test_suggestions);
    SUMMA_TEST_RUN(test_blocks_field);
    SUMMA_TEST_RUN(test_logic_names);
    SUMMA_TEST_RUN(test_logic_programs);
    SUMMA_TEST_RUN(test_littles);
    SUMMA_TEST_RUN(test_littles_is_remembered);
    SUMMA_TEST_RUN(test_instrument_picker);
    SUMMA_TEST_RUN(test_no_screen_music);
    SUMMA_TEST_RUN(test_write_room_setting);
    SUMMA_TEST_RUN(test_kids);
    SUMMA_TEST_RUN(test_usb_pack);
    SUMMA_TEST_RUN(test_play_suggests_words);
    SUMMA_TEST_RUN(test_sticky_shift_badge);
    SUMMA_TEST_RUN(test_quit_saves_the_story);
    SUMMA_TEST_RUN(test_menu_closes);
    SUMMA_TEST_RUN(test_menus_hide_the_art_preview);
    SUMMA_TEST_RUN(test_tips_wait_and_hide);
    SUMMA_TEST_RUN(test_holding_f1_labels_everything);
    SUMMA_TEST_RUN(test_no_tips_in_no_screen_music);
    SUMMA_TEST_RUN(test_music_controls_explain_themselves);
    SUMMA_TEST_RUN(test_every_room_tile_has_a_tip);
    SUMMA_TEST_RUN(test_every_parent_menu_control_has_a_tip);
    return summa_test_end();
}
