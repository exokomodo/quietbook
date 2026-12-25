#define _POSIX_C_SOURCE 200809L
#define _DARWIN_C_SOURCE /* macOS hides O_NOFOLLOW and mkdtemp in strict POSIX mode */
#define SUMMA_TEST_IMPLEMENTATION
#include <errno.h>
#include <math.h>
#include <quietbook/qb_sfx.h>
#include <quietbook/qb_storage.h>
#include <quietbook/qb_tts.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <summa/test/test.h>
#include <sys/stat.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

typedef QbStorage* StoragePtr;

static char g_root[512];

static const char* tmp_path(char out[1024], const char* rel) {
    snprintf(out, 1024, "%s/%s", g_root, rel);
    return out;
}

static void write_file(const char* path, const char* text, mode_t mode) {
    FILE* const f = fopen(path, "wb");
    SUMMA_TEST_ASSERT_NOT_NULL(f);
    if (!f)
        return;
    SUMMA_TEST_ASSERT(fputs(text, f) >= 0);
    fclose(f);
    SUMMA_TEST_ASSERT(chmod(path, mode) == 0);
}

/* Reads a whole small file; the result is always NUL-terminated and must be freed. */
static char* read_file(const char* path, size_t* out_len) {
    const size_t cap = 1u << 20;
    char* const  buf = calloc(cap + 1u, 1u);
    FILE* const  f   = fopen(path, "rb");
    const size_t n   = f && buf ? fread(buf, 1u, cap, f) : 0u;
    if (f)
        fclose(f);
    if (out_len)
        *out_len = n;
    return buf;
}

static bool wait_for_text(const char* path, const char* needle, QbTts* tts) {
    for (int i = 0; i < 500; ++i) {
        qb_tts_poll(tts);
        char* const text  = read_file(path, nullptr);
        const bool  found = text && strstr(text, needle);
        free(text);
        if (found)
            return true;
        nanosleep(&(const struct timespec){.tv_nsec = 10'000'000}, nullptr);
    }
    return false;
}

static StoragePtr storage_make(bool headless) {
    char       dir[1024];
    QbStorage* st = nullptr;
    SUMMA_TEST_ASSERT(qb_storage_init(&st, tmp_path(dir, "data/nested"), nullptr, headless));
    return st;
}

/* ── qb_sfx ──────────────────────────────────────────────────────────────── */

static void check_pcm(const char* name, float* pcm, uint32_t frames) {
    SUMMA_TEST_ASSERT_MSG(pcm && frames > 0u, name);
    float peak   = 0.0f;
    bool  finite = true;
    for (uint32_t i = 0u; pcm && i < frames; ++i) {
        finite = finite && isfinite(pcm[i]);
        peak   = fmaxf(peak, fabsf(pcm[i]));
    }
    SUMMA_TEST_ASSERT_MSG(finite, name);
    SUMMA_TEST_ASSERT_MSG(peak > 0.01f && peak <= 0.85f, name);
}

static bool same_pcm(const float* a, uint32_t an, const float* b, uint32_t bn) {
    return a && b && an == bn && memcmp(a, b, an * sizeof(float)) == 0;
}

static void test_sfx_synthesis(void) {
    static const char* const instruments[] = {"marimba", "bell", "synth"};
    static const char* const drums[]       = {"kick", "snare", "hihat", "bongo", "woodblock", "chime"};
    static const int         notes[]       = {-5, 24, 60, 108, 500};

    for (size_t i = 0u; i < sizeof(instruments) / sizeof(*instruments); ++i) {
        for (size_t n = 0u; n < sizeof(notes) / sizeof(*notes); ++n) {
            uint32_t     frames = 0u;
            float* const pcm    = qb_sfx_synth_note_alloc(instruments[i], notes[n], 44100u, &frames);
            check_pcm(instruments[i], pcm, frames);
            free(pcm);
        }
    }
    for (size_t i = 0u; i < sizeof(drums) / sizeof(*drums); ++i) {
        uint32_t     frames = 0u;
        float* const pcm    = qb_sfx_synth_drum_alloc(drums[i], 44100u, &frames);
        check_pcm(drums[i], pcm, frames);
        free(pcm);
    }
}

static void test_sfx_unknown_names_fall_back(void) {
    uint32_t     an = 0u, bn = 0u, cn = 0u;
    float* const marimba = qb_sfx_synth_note_alloc("marimba", 60, 44100u, &an);
    float* const kazoo   = qb_sfx_synth_note_alloc("kazoo", 60, 44100u, &bn);
    float* const null    = qb_sfx_synth_note_alloc(nullptr, 60, 44100u, &cn);
    SUMMA_TEST_ASSERT(same_pcm(marimba, an, kazoo, bn));
    SUMMA_TEST_ASSERT(same_pcm(marimba, an, null, cn));
    free(marimba);
    free(kazoo);
    free(null);

    float* const bongo = qb_sfx_synth_drum_alloc("bongo", 44100u, &an);
    float* const pan   = qb_sfx_synth_drum_alloc("frying-pan", 44100u, &bn);
    SUMMA_TEST_ASSERT(same_pcm(bongo, an, pan, bn));
    free(bongo);
    free(pan);
}

static float voice_volume(const KmAudioMixer* mx, KmVoiceId id) {
    for (size_t i = 0u; i < KM_AUDIO_MAX_VOICES; ++i) {
        if (mx->voices[i].active && mx->voices[i].id == id)
            return mx->voices[i].volume;
    }
    return -1.0f;
}

static uint32_t sounds_in_use(const KmAudioMixer* mx) {
    uint32_t n = 0u;
    for (size_t i = 0u; i < KM_AUDIO_MAX_SOUNDS; ++i)
        n += mx->sounds[i].in_use ? 1u : 0u;
    return n;
}

static void test_sfx_playback(void) {
    KmAudioMixer mx = {};
    km_audio_init(&mx, KM_AUDIO_SAMPLE_RATE);
    QbSfx* sfx = nullptr;
    SUMMA_TEST_ASSERT(!qb_sfx_init(&sfx, nullptr));
    SUMMA_TEST_ASSERT(qb_sfx_init(&sfx, &mx));

    const KmVoiceId loud = qb_sfx_play_note(sfx, &mx, "bell", 60, 0.5, 99.0f);
    SUMMA_TEST_ASSERT(loud != 0u);
    SUMMA_TEST_ASSERT_EQ(voice_volume(&mx, loud), 0.85f);
    const KmVoiceId quiet = qb_sfx_play_drum(sfx, &mx, "kick", -1.0f);
    SUMMA_TEST_ASSERT(quiet != 0u);
    SUMMA_TEST_ASSERT_EQ(voice_volume(&mx, quiet), 0.0f);
    SUMMA_TEST_ASSERT(qb_sfx_play_note(sfx, &mx, "synth", 60, (double)NAN, NAN) != 0u);

    /* Replaying a note reuses its buffer; playing every note must never exhaust the mixer. */
    const uint32_t before = sounds_in_use(&mx);
    SUMMA_TEST_ASSERT(qb_sfx_play_note(sfx, &mx, "bell", 60, 0.5, 0.5f) != 0u);
    SUMMA_TEST_ASSERT_EQ(before, sounds_in_use(&mx));
    for (int note = 24; note <= 108; ++note) {
        km_audio_stop_all(&mx);
        SUMMA_TEST_ASSERT(qb_sfx_play_note(sfx, &mx, "marimba", note, 0.2, 0.5f) != 0u);
    }
    SUMMA_TEST_ASSERT(sounds_in_use(&mx) < KM_AUDIO_MAX_SOUNDS);

    qb_sfx_free(sfx, &mx);
    SUMMA_TEST_ASSERT_EQ(0u, sounds_in_use(&mx));
    km_audio_free(&mx);
}

/* ── qb_tts ──────────────────────────────────────────────────────────────── */

static void test_tts_sanitize(void) {
    char out[512];
    SUMMA_TEST_ASSERT(qb_tts_sanitize_text("  hi\x01\x7f \t\n there\x1b  ", out, sizeof(out)));
    SUMMA_TEST_ASSERT_EQ_STR("hi there", out);
    SUMMA_TEST_ASSERT(qb_tts_sanitize_text("caf\xc3\xa9 \xff\xc3", out, sizeof(out)));
    SUMMA_TEST_ASSERT_EQ_STR("caf\xc3\xa9", out);

    SUMMA_TEST_ASSERT(!qb_tts_sanitize_text("", out, sizeof(out)));
    SUMMA_TEST_ASSERT(!qb_tts_sanitize_text(" \n\x01 ", out, sizeof(out)));
    SUMMA_TEST_ASSERT(!qb_tts_sanitize_text(nullptr, out, sizeof(out)));
    SUMMA_TEST_ASSERT(!qb_tts_sanitize_text("hi", nullptr, 0u));

    /* 255 ASCII bytes leave one byte of room: a two-byte character must be dropped whole. */
    char longtext[400];
    memset(longtext, 'a', sizeof(longtext));
    memcpy(longtext + 255, "\xc3\xa9", 3u);
    SUMMA_TEST_ASSERT(qb_tts_sanitize_text(longtext, out, sizeof(out)));
    SUMMA_TEST_ASSERT_EQ_INT(255, (int)strlen(out));
    memcpy(longtext + 254, "\xc3\xa9zzz", 6u);
    SUMMA_TEST_ASSERT(qb_tts_sanitize_text(longtext, out, sizeof(out)));
    SUMMA_TEST_ASSERT_EQ_INT(256, (int)strlen(out));

    char tiny[4];
    SUMMA_TEST_ASSERT(qb_tts_sanitize_text("ab\xc3\xa9", tiny, sizeof(tiny)));
    SUMMA_TEST_ASSERT_EQ_STR("ab", tiny);
}

/* The fake speech command appends each argument it receives, one per line. */
static const char FAKE_TTS[] = "#!/bin/sh\nfor a in \"$@\"; do printf '[%s]\\n' \"$a\"; done >> \"$QB_TEST_OUT\"\n";

static void test_tts_headless_never_spawns(void) {
    char cmd[1024], out[1024];
    write_file(tmp_path(cmd, "say-headless"), FAKE_TTS, 0755);
    setenv("QB_TEST_OUT", tmp_path(out, "headless.txt"), 1);
    setenv("QUIETBOOK_TTS_CMD", cmd, 1);

    QbTts* tts = nullptr;
    SUMMA_TEST_ASSERT(qb_tts_init(&tts, true));
    SUMMA_TEST_ASSERT_EQ(QB_TTS_BACKEND_NONE, qb_tts_backend(tts));
    SUMMA_TEST_ASSERT(qb_tts_speak(tts, "hello"));
    SUMMA_TEST_ASSERT(!qb_tts_speak(tts, " "));
    errno = 0;
    SUMMA_TEST_ASSERT(waitpid(-1, nullptr, WNOHANG) == -1 && errno == ECHILD);
    qb_tts_free(tts);
    SUMMA_TEST_ASSERT(access(out, F_OK) != 0);
    unsetenv("QUIETBOOK_TTS_CMD");
}

static void test_tts_custom_command_gets_one_literal_argument(void) {
    char cmd[1024], out[1024];
    write_file(tmp_path(cmd, "say-custom"), FAKE_TTS, 0755);
    setenv("QB_TEST_OUT", tmp_path(out, "custom.txt"), 1);
    setenv("QUIETBOOK_TTS_CMD", cmd, 1);

    QbTts* tts = nullptr;
    SUMMA_TEST_ASSERT(qb_tts_init(&tts, false));
    SUMMA_TEST_ASSERT_EQ(QB_TTS_BACKEND_CUSTOM_ENV, qb_tts_backend(tts));
    SUMMA_TEST_ASSERT(qb_tts_speak(tts, "hi; $(id) 'x'"));
    SUMMA_TEST_ASSERT(wait_for_text(out, "[hi; $(id) 'x']", tts));
    /* A leading dash must not read as a flag. */
    SUMMA_TEST_ASSERT(qb_tts_speak(tts, "-v evil"));
    SUMMA_TEST_ASSERT(wait_for_text(out, "[ -v evil]", tts));
    qb_tts_free(tts);
    errno = 0;
    SUMMA_TEST_ASSERT(waitpid(-1, nullptr, WNOHANG) == -1 && errno == ECHILD);
    unsetenv("QUIETBOOK_TTS_CMD");
}

static void test_tts_free_stops_running_speech(void) {
    char cmd[1024];
    write_file(tmp_path(cmd, "say-slow"), "#!/bin/sh\nexec sleep 30\n", 0755);
    setenv("QUIETBOOK_TTS_CMD", cmd, 1);
    QbTts* tts = nullptr;
    SUMMA_TEST_ASSERT(qb_tts_init(&tts, false));
    const time_t start = time(nullptr);
    SUMMA_TEST_ASSERT(qb_tts_speak(tts, "one"));
    SUMMA_TEST_ASSERT(qb_tts_speak(tts, "two"));
    qb_tts_free(tts);
    SUMMA_TEST_ASSERT(time(nullptr) - start < 10);
    unsetenv("QUIETBOOK_TTS_CMD");
}

static void test_tts_piper_pipeline(void) {
    char path[1024], out[1024];
    SUMMA_TEST_ASSERT(mkdir(tmp_path(path, "bin"), 0755) == 0);
    write_file(tmp_path(path, "bin/piper"), "#!/bin/sh\necho \"$@\"\ncat\n", 0755);
    write_file(tmp_path(path, "bin/pw-play"), "#!/bin/sh\n(echo \"$@\"; cat) > \"$QB_TEST_OUT\"\n", 0755);
    write_file(tmp_path(path, "voice.onnx.json"), "{\"audio\": {\"sample_rate\": 16000}}", 0644);
    write_file(tmp_path(path, "voice.onnx"), "model", 0644);
    setenv("QUIETBOOK_PIPER_MODEL", path, 1);
    setenv("QB_TEST_OUT", tmp_path(out, "piper.txt"), 1);

    char* const old_path = strdup(getenv("PATH") ? getenv("PATH") : "/usr/bin:/bin");
    char        new_path[1100];
    snprintf(new_path, sizeof(new_path), "%s:/usr/bin:/bin", tmp_path(path, "bin"));
    setenv("PATH", new_path, 1);

    QbTts* tts = nullptr;
    SUMMA_TEST_ASSERT(qb_tts_init(&tts, false));
    SUMMA_TEST_ASSERT_EQ(QB_TTS_BACKEND_PIPER, qb_tts_backend(tts));
    SUMMA_TEST_ASSERT(qb_tts_speak(tts, "hello piper"));
    SUMMA_TEST_ASSERT(wait_for_text(out, "voice.onnx --output_raw\nhello piper", tts));
    SUMMA_TEST_ASSERT(wait_for_text(out, "16000", tts));
    qb_tts_free(tts);

    setenv("PATH", old_path, 1);
    free(old_path);
    unsetenv("QUIETBOOK_PIPER_MODEL");
}

/* ── qb_storage ──────────────────────────────────────────────────────────── */

static void test_storage_round_trip(void) {
    SUMMA_TEST_SCOPED_VALUE(StoragePtr, st, storage_make(true), qb_storage_free) {
        char   err[256] = {};
        char** names    = nullptr;
        size_t count    = 9u;
        SUMMA_TEST_ASSERT_MSG(qb_storage_list(st, "ada", &names, &count, err, sizeof(err)), err);
        SUMMA_TEST_ASSERT_EQ(0u, count);
        qb_storage_free_list(names, count);

        static const char bytes[] = "one\0two";
        SUMMA_TEST_ASSERT_MSG(qb_storage_save(st, "ada", "b.dron", "old", 3u, err, sizeof(err)), err);
        SUMMA_TEST_ASSERT_MSG(qb_storage_save(st, "ada", "b.dron", bytes, sizeof(bytes), err, sizeof(err)), err);
        SUMMA_TEST_ASSERT_MSG(qb_storage_save(st, "ada", "a.txt", nullptr, 0u, err, sizeof(err)), err);

        char*  data = nullptr;
        size_t len  = 0u;
        SUMMA_TEST_ASSERT_MSG(qb_storage_load(st, "ada", "b.dron", &data, &len, err, sizeof(err)), err);
        SUMMA_TEST_ASSERT(data && len == sizeof(bytes) && memcmp(data, bytes, len) == 0);
        free(data);
        SUMMA_TEST_ASSERT_MSG(qb_storage_load(st, "ada", "a.txt", &data, &len, err, sizeof(err)), err);
        SUMMA_TEST_ASSERT(data && len == 0u);
        free(data);

        /* Sorted, and with no leftover temporary files. */
        SUMMA_TEST_ASSERT_MSG(qb_storage_list(st, "ada", &names, &count, err, sizeof(err)), err);
        SUMMA_TEST_ASSERT_EQ(2u, count);
        if (count == 2u) {
            SUMMA_TEST_ASSERT_EQ_STR("a.txt", names[0]);
            SUMMA_TEST_ASSERT_EQ_STR("b.dron", names[1]);
        }
        qb_storage_free_list(names, count);

        SUMMA_TEST_ASSERT(!qb_storage_load(st, "ada", "missing", &data, &len, err, sizeof(err)));
        SUMMA_TEST_ASSERT_NULL(data);
        SUMMA_TEST_ASSERT(err[0] != '\0');
    }
}

static void test_storage_size_limit(void) {
    SUMMA_TEST_SCOPED_VALUE(StoragePtr, st, storage_make(true), qb_storage_free) {
        const size_t big  = 4u * 1024u * 1024u + 1u;
        char* const  data = calloc(big, 1u);
        char         err[256];
        SUMMA_TEST_ASSERT(qb_storage_save(st, "big", "max", data, big - 1u, err, sizeof(err)));
        SUMMA_TEST_ASSERT(!qb_storage_save(st, "big", "over", data, big, err, sizeof(err)));
        free(data);

        char path[1024];
        SUMMA_TEST_ASSERT(truncate(tmp_path(path, "data/nested/big/max"), (off_t)big) == 0);
        char*  out = nullptr;
        size_t len = 0u;
        SUMMA_TEST_ASSERT(!qb_storage_load(st, "big", "max", &out, &len, err, sizeof(err)));
        SUMMA_TEST_ASSERT_NULL(out);
    }
}

static void test_storage_rejects_unsafe_names(void) {
    char long_name[66];
    memset(long_name, 'a', sizeof(long_name) - 1u);
    long_name[65]           = '\0';
    const char* const bad[] = {"../etc/passwd",
                               "/tmp/evil",
                               ".hidden",
                               "a/b",
                               "a\\b",
                               "a\nb",
                               "a\x01",
                               "a\x7f",
                               "a..b",
                               "..",
                               ".",
                               "",
                               "a b",
                               "\xc3\xa9",
                               long_name,
                               nullptr};
    SUMMA_TEST_SCOPED_VALUE(StoragePtr, st, storage_make(true), qb_storage_free) {
        const uint8_t pixel[3] = {1u, 2u, 3u};
        for (size_t i = 0u; i < sizeof(bad) / sizeof(*bad); ++i) {
            const char* const name = bad[i];
            const char* const msg  = name ? name : "(null)";
            char              err[256], path[1024];
            char*             data  = nullptr;
            char**            names = nullptr;
            size_t            n     = 0u;
            SUMMA_TEST_ASSERT_MSG(!qb_storage_validate_name(name), msg);
            SUMMA_TEST_ASSERT_MSG(!qb_storage_save(st, name, "ok", "x", 1u, err, sizeof(err)), msg);
            SUMMA_TEST_ASSERT_MSG(!qb_storage_save(st, "ok", name, "x", 1u, err, sizeof(err)), msg);
            SUMMA_TEST_ASSERT_MSG(!qb_storage_load(st, name, "ok", &data, &n, err, sizeof(err)), msg);
            SUMMA_TEST_ASSERT_MSG(!qb_storage_load(st, "ok", name, &data, &n, err, sizeof(err)), msg);
            SUMMA_TEST_ASSERT_MSG(!qb_storage_list(st, name, &names, &n, err, sizeof(err)), msg);
            SUMMA_TEST_ASSERT_MSG(
                !qb_storage_export_pdf_text(st, "ok", name, "t", "x", path, sizeof(path), false, err, sizeof(err)),
                msg);
            SUMMA_TEST_ASSERT_MSG(!qb_storage_export_pdf_art(
                                      st, name, "ok", "t", pixel, 1u, 1u, path, sizeof(path), false, err, sizeof(err)),
                                  msg);
        }
    }
    long_name[64] = '\0';
    SUMMA_TEST_ASSERT(qb_storage_validate_name(long_name));
    SUMMA_TEST_ASSERT(qb_storage_validate_name("Ada_1-story.txt"));
}

static void test_storage_does_not_follow_symlinks(void) {
    SUMMA_TEST_SCOPED_VALUE(StoragePtr, st, storage_make(true), qb_storage_free) {
        char err[256], secret[1024], link[1024];
        SUMMA_TEST_ASSERT(qb_storage_save(st, "links", "real", "x", 1u, err, sizeof(err)));
        write_file(tmp_path(secret, "secret"), "secret", 0644);
        SUMMA_TEST_ASSERT(symlink(secret, tmp_path(link, "data/nested/links/link")) == 0);
        char*  data = nullptr;
        size_t len  = 0u;
        SUMMA_TEST_ASSERT(!qb_storage_load(st, "links", "link", &data, &len, err, sizeof(err)));
        SUMMA_TEST_ASSERT_NULL(data);
    }
}

static void check_pdf(const char* path, const char* needle) {
    size_t      len = 0u;
    char* const pdf = read_file(path, &len);
    SUMMA_TEST_ASSERT(pdf && len > 8u && memcmp(pdf, "%PDF-1.4", 8u) == 0);
    bool eof = false, found = false;
    for (size_t i = 0u; pdf && i < len; ++i) {
        eof   = eof || strncmp(pdf + i, "%%EOF", 5u) == 0;
        found = found || strncmp(pdf + i, needle, strlen(needle)) == 0;
    }
    SUMMA_TEST_ASSERT(eof);
    SUMMA_TEST_ASSERT_MSG(found, needle);
    free(pdf);
}

static void test_storage_pdf_export(void) {
    SUMMA_TEST_SCOPED_VALUE(StoragePtr, st, storage_make(true), qb_storage_free) {
        char err[256] = {}, path[1024] = {};
        SUMMA_TEST_ASSERT_MSG(
            qb_storage_export_pdf_text(
                st, "ada", "s.pdf", "My (story)", "Once upon\na time", path, sizeof(path), false, err, sizeof(err)),
            err);
        check_pdf(path, "(a time)");

        /* 100 lines need more than one page, and an unbroken word must wrap at 60 columns. */
        char text[400];
        memset(text, '\n', 100u);
        memset(text + 100, 'w', 61u);
        text[161] = '\0';
        SUMMA_TEST_ASSERT_MSG(qb_storage_export_pdf_text(
                                  st, "ada", "long.pdf", nullptr, text, path, sizeof(path), false, err, sizeof(err)),
                              err);
        check_pdf(path, "/Count 3");
        check_pdf(path, "(w)");

        const uint8_t rgb[12] = {255u, 0u, 0u, 0u, 255u, 0u, 0u, 0u, 255u, 9u, 9u, 9u};
        SUMMA_TEST_ASSERT_MSG(
            qb_storage_export_pdf_art(
                st, "ada", "art.pdf", "Art", rgb, 2u, 2u, path, sizeof(path), false, err, sizeof(err)),
            err);
        check_pdf(path, "/Width 2 /Height 2");
        SUMMA_TEST_ASSERT(!qb_storage_export_pdf_art(
            st, "ada", "art.pdf", "Art", rgb, 0u, 2u, path, sizeof(path), false, err, sizeof(err)));
        SUMMA_TEST_ASSERT(
            !qb_storage_export_pdf_text(st, "ada", "s.pdf", "t", "x", path, 4u, false, err, sizeof(err)));
    }
}

static void test_storage_prints_only_when_enabled(void) {
    char dir[1024], out[1024], path[1024], err[256];
    SUMMA_TEST_ASSERT(mkdir(tmp_path(dir, "lpbin"), 0755) == 0);
    write_file(tmp_path(path, "lpbin/lp"), FAKE_TTS, 0755);
    setenv("QB_TEST_OUT", tmp_path(out, "lp.txt"), 1);
    char* const old_path = strdup(getenv("PATH") ? getenv("PATH") : "/usr/bin:/bin");
    setenv("PATH", dir, 1);

    for (int i = 0; i < 3; ++i) {
        const bool headless = i == 0;
        const bool enabled  = i != 1;
        setenv("QUIETBOOK_ENABLE_PRINT", enabled ? "1" : "0", 1);
        SUMMA_TEST_SCOPED_VALUE(StoragePtr, st, storage_make(headless), qb_storage_free) {
            const char* const name = i == 2 ? "yes.pdf" : "no.pdf";
            SUMMA_TEST_ASSERT_MSG(
                qb_storage_export_pdf_text(st, "ada", name, "t", "x", path, sizeof(path), true, err, sizeof(err)),
                err);
        }
    }
    SUMMA_TEST_ASSERT(wait_for_text(out, "yes.pdf]", nullptr));
    char* const args = read_file(out, nullptr);
    SUMMA_TEST_ASSERT(args && strncmp(args, "[--]\n[", 6u) == 0 && !strstr(args, "no.pdf"));
    free(args);

    setenv("PATH", old_path, 1);
    free(old_path);
    unsetenv("QUIETBOOK_ENABLE_PRINT");
}

static void test_storage_usb_pack(void) {
    char data_dir[1024], usb[1024], pack[1024], err[256] = {};
    tmp_path(data_dir, "data");
    tmp_path(usb, "usb");
    char*  text = nullptr;
    size_t len  = 9u;

    QbStorage* st = nullptr;
    SUMMA_TEST_ASSERT(qb_storage_init(&st, data_dir, usb, true));
    SUMMA_TEST_ASSERT_MSG(qb_storage_load_usb_pack(st, &text, &len, err, sizeof(err)), err);
    SUMMA_TEST_ASSERT(!text && len == 0u);

    SUMMA_TEST_ASSERT(mkdir(usb, 0755) == 0);
    write_file(tmp_path(pack, "usb/quietbook-pack.dron"), "{:words [\"cat\"]}", 0644);
    SUMMA_TEST_ASSERT_MSG(qb_storage_load_usb_pack(st, &text, &len, err, sizeof(err)), err);
    SUMMA_TEST_ASSERT_EQ_STR("{:words [\"cat\"]}", text);
    free(text);
    qb_storage_free(st);

    /* With no directory given, the environment names it. */
    setenv("QUIETBOOK_USB_PACK_DIR", usb, 1);
    SUMMA_TEST_ASSERT(qb_storage_init(&st, data_dir, "", true));
    unsetenv("QUIETBOOK_USB_PACK_DIR");
    SUMMA_TEST_ASSERT_MSG(qb_storage_load_usb_pack(st, &text, &len, err, sizeof(err)), err);
    SUMMA_TEST_ASSERT_NOT_NULL(text);
    free(text);

    SUMMA_TEST_ASSERT(truncate(pack, 2 * 1024 * 1024 + 1) == 0);
    SUMMA_TEST_ASSERT(!qb_storage_load_usb_pack(st, &text, &len, err, sizeof(err)));
    SUMMA_TEST_ASSERT_NULL(text);
    qb_storage_free(st);
}

int main(int argc, char** argv) {
    const char* const base = getenv("TEST_TMPDIR");
    snprintf(g_root, sizeof(g_root), "%s/qb_core.XXXXXX", base ? base : "/tmp");
    if (!mkdtemp(g_root)) {
        perror("mkdtemp");
        return 1;
    }
    summa_test_begin("qb_core", argc, argv);
    SUMMA_TEST_RUN(test_sfx_synthesis);
    SUMMA_TEST_RUN(test_sfx_unknown_names_fall_back);
    SUMMA_TEST_RUN(test_sfx_playback);
    SUMMA_TEST_RUN(test_tts_sanitize);
    SUMMA_TEST_RUN(test_tts_headless_never_spawns);
    SUMMA_TEST_RUN(test_tts_custom_command_gets_one_literal_argument);
    SUMMA_TEST_RUN(test_tts_free_stops_running_speech);
    SUMMA_TEST_RUN(test_tts_piper_pipeline);
    SUMMA_TEST_RUN(test_storage_round_trip);
    SUMMA_TEST_RUN(test_storage_size_limit);
    SUMMA_TEST_RUN(test_storage_rejects_unsafe_names);
    SUMMA_TEST_RUN(test_storage_does_not_follow_symlinks);
    SUMMA_TEST_RUN(test_storage_pdf_export);
    SUMMA_TEST_RUN(test_storage_prints_only_when_enabled);
    SUMMA_TEST_RUN(test_storage_usb_pack);
    return summa_test_end();
}
