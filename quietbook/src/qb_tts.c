#define _POSIX_C_SOURCE 200809L
#include <errno.h>
#include <fcntl.h>
#include <quietbook/qb_tts.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

enum {
    MAX_TEXT_BYTES = 256,
    PATH_CAP       = 1024,
    MAX_PIDS       = 2, /* piper and its player */
};

struct QbTts {
    QbTtsBackend backend;
    bool         headless;
    char         program[PATH_CAP];
    char         player[PATH_CAP];
    bool         player_is_aplay;
    char         model[PATH_CAP];
    char         sample_rate[16];
    pid_t        pids[MAX_PIDS]; /* 0 = none */
};

/* ── Text ────────────────────────────────────────────────────────────────── */

/* Length of the UTF-8 character at `s`, or 0 if it is malformed. */
static size_t utf8_len(const unsigned char* s) {
    const size_t len = s[0] < 0x80u                    ? 1u
                       : s[0] >= 0xc2u && s[0] < 0xe0u ? 2u
                       : (s[0] & 0xf0u) == 0xe0u       ? 3u
                       : s[0] >= 0xf0u && s[0] < 0xf5u ? 4u
                                                       : 0u;
    for (size_t i = 1u; i < len; ++i) {
        if ((s[i] & 0xc0u) != 0x80u)
            return 0u;
    }
    return len;
}

bool qb_tts_sanitize_text(const char* in, char* out, size_t out_cap) {
    if (!out || out_cap == 0u)
        return false;
    out[0] = '\0';
    if (!in)
        return false;

    const size_t max   = out_cap - 1u < MAX_TEXT_BYTES ? out_cap - 1u : MAX_TEXT_BYTES;
    size_t       n     = 0u;
    bool         space = false;
    for (const unsigned char* s = (const unsigned char*)in; *s;) {
        const size_t len = utf8_len(s);
        if (*s == ' ' || (*s >= '\t' && *s <= '\r')) {
            space = n > 0u;
            s += 1u;
            continue;
        }
        if (len == 0u || *s < 0x20u || *s == 0x7fu) {
            s += 1u;
            continue;
        }
        if (n + (space ? 1u : 0u) + len > max)
            break;
        if (space)
            out[n++] = ' ';
        space = false;
        memcpy(out + n, s, len);
        n += len;
        s += len;
    }
    out[n] = '\0';
    return n > 0u;
}

/* ── Backend detection ───────────────────────────────────────────────────── */

static bool is_file(const char* path, int mode) {
    struct stat info;
    return stat(path, &info) == 0 && S_ISREG(info.st_mode) && access(path, mode) == 0;
}

/* Finds an executable the way a shell would, without running one. */
static bool find_program(const char* name, char out[static PATH_CAP]) {
    if (strchr(name, '/')) {
        const int n = snprintf(out, PATH_CAP, "%s", name);
        return n > 0 && n < PATH_CAP && is_file(out, X_OK);
    }
    const char* dir = getenv("PATH");
    while (dir && *dir) {
        const size_t len = strcspn(dir, ":");
        const int    n   = snprintf(out, PATH_CAP, "%.*s/%s", (int)len, dir, name);
        if (len > 0u && n > 0 && n < PATH_CAP && is_file(out, X_OK))
            return true;
        dir += len;
        dir += *dir == ':' ? 1 : 0;
    }
    return false;
}

/* Piper voices ship with "<model>.json", which names the rate of the raw audio. */
static unsigned long piper_sample_rate(const char* model) {
    static constexpr unsigned long fallback = 22050ul;
    char                           path[PATH_CAP + 8];
    snprintf(path, sizeof(path), "%s.json", model);
    FILE* const f = fopen(path, "rb");
    if (!f)
        return fallback;
    char         text[65536];
    const size_t n = fread(text, 1u, sizeof(text) - 1u, f);
    fclose(f);
    text[n] = '\0';

    static const char key[] = "\"sample_rate\"";
    const char*       at    = strstr(text, key);
    if (!at)
        return fallback;
    at += sizeof(key) - 1u;
    at += strspn(at, " \t\r\n:");
    const unsigned long rate = strtoul(at, nullptr, 10);
    return rate >= 8000ul && rate <= 192000ul ? rate : fallback;
}

static bool detect_piper(QbTts* tts) {
    const char* const model = getenv("QUIETBOOK_PIPER_MODEL");
    const size_t      len   = model ? strlen(model) : 0u;
    if (len < 5u || len >= PATH_CAP || strcmp(model + len - 5u, ".onnx") != 0 || !is_file(model, R_OK))
        return false;
    if (!find_program("piper", tts->program))
        return false;
    if (!find_program("pw-play", tts->player)) {
        if (!find_program("aplay", tts->player))
            return false;
        tts->player_is_aplay = true;
    }
    memcpy(tts->model, model, len + 1u);
    snprintf(tts->sample_rate, sizeof(tts->sample_rate), "%lu", piper_sample_rate(model));
    return true;
}

static QbTtsBackend detect_backend(QbTts* tts) {
    const char* const custom = getenv("QUIETBOOK_TTS_CMD");
    if (custom && *custom && find_program(custom, tts->program))
        return QB_TTS_BACKEND_CUSTOM_ENV;
    if (detect_piper(tts))
        return QB_TTS_BACKEND_PIPER;
    if (find_program("espeak-ng", tts->program))
        return QB_TTS_BACKEND_ESPEAK_NG;
#ifdef __APPLE__
    if (find_program("say", tts->program))
        return QB_TTS_BACKEND_MACOS_SAY;
#endif
    return QB_TTS_BACKEND_NONE;
}

bool qb_tts_init(QbTts** out, bool headless) {
    if (!out)
        return false;
    *out = calloc(1u, sizeof(**out));
    if (!*out)
        return false;
    (*out)->headless = headless;
    (*out)->backend  = headless ? QB_TTS_BACKEND_NONE : detect_backend(*out);
    return true;
}

QbTtsBackend qb_tts_backend(const QbTts* tts) {
    return tts ? tts->backend : QB_TTS_BACKEND_NONE;
}

/* ── Processes ───────────────────────────────────────────────────────────── */

/* Runs argv with the given stdin and stdout; -1 means /dev/null. Returns 0 on failure.
 * The child only makes async-signal-safe calls, because the host has other threads. */
static pid_t spawn(char* const argv[], int in, int out) {
    const pid_t pid = fork();
    if (pid == 0) {
        const int null = open("/dev/null", O_RDWR);
        if (dup2(in >= 0 ? in : null, STDIN_FILENO) < 0 || dup2(out >= 0 ? out : null, STDOUT_FILENO) < 0)
            _exit(127);
        execvp(argv[0], argv);
        _exit(127);
    }
    return pid > 0 ? pid : 0;
}

static bool make_pipe(int fds[2]) {
    if (pipe(fds) != 0) {
        fds[0] = fds[1] = -1;
        return false;
    }
    /* Without this a child would hold its own input open and never see it end. */
    return fcntl(fds[0], F_SETFD, FD_CLOEXEC) == 0 && fcntl(fds[1], F_SETFD, FD_CLOEXEC) == 0;
}

static void close_pipe(const int fds[2]) {
    for (int i = 0; i < 2; ++i) {
        if (fds[i] >= 0)
            close(fds[i]);
    }
}

static void signal_speech(const QbTts* tts, int sig) {
    for (int i = 0; i < MAX_PIDS; ++i) {
        if (tts->pids[i] > 0)
            kill(tts->pids[i], sig);
    }
}

static bool speak_with_piper(QbTts* tts, const char* text) {
    char line[MAX_TEXT_BYTES + 2];
    snprintf(line, sizeof(line), "%s\n", text);
    const ssize_t len      = (ssize_t)strlen(line);
    int           words[2] = {-1, -1};
    int           audio[2] = {-1, -1};
    /* The line fits in the pipe's buffer, so this write neither blocks nor raises SIGPIPE. */
    if (make_pipe(words) && make_pipe(audio) && write(words[1], line, (size_t)len) == len) {
        char* const piper[]  = {tts->program, "--model", tts->model, "--output_raw", nullptr};
        char* const pwplay[] = {
            tts->player, "--raw", "--format", "s16", "--channels", "1", "--rate", tts->sample_rate, "-", nullptr};
        char* const aplay[] = {
            tts->player, "-q", "-t", "raw", "-f", "S16_LE", "-c", "1", "-r", tts->sample_rate, "-", nullptr};
        tts->pids[0] = spawn(piper, words[0], audio[1]);
        tts->pids[1] = tts->pids[0] > 0 ? spawn(tts->player_is_aplay ? aplay : pwplay, audio[0], -1) : 0;
    }
    close_pipe(words);
    close_pipe(audio);
    return tts->pids[1] > 0;
}

bool qb_tts_speak(QbTts* tts, const char* text) {
    /* One spare byte in front, for the custom command below. */
    char        buf[MAX_TEXT_BYTES + 2] = {' '};
    char* const clean                   = buf + 1;
    if (!tts || !qb_tts_sanitize_text(text, clean, sizeof(buf) - 1u))
        return false;
    if (tts->headless)
        return true;
    if (tts->backend == QB_TTS_BACKEND_NONE)
        return false;

    qb_tts_stop(tts);

    if (tts->backend == QB_TTS_BACKEND_PIPER)
        return speak_with_piper(tts, clean);
    if (tts->backend == QB_TTS_BACKEND_CUSTOM_ENV) {
        /* It may not understand "--", so a leading space keeps "-x" from reading as a flag. */
        char* const argv[] = {tts->program, *clean == '-' ? buf : clean, nullptr};
        tts->pids[0]       = spawn(argv, -1, -1);
    } else {
        char* const argv[] = {tts->program, "--", clean, nullptr};
        tts->pids[0]       = spawn(argv, -1, -1);
    }
    return tts->pids[0] > 0;
}

bool qb_tts_speaking(const QbTts* tts) {
    for (int i = 0; tts && i < MAX_PIDS; ++i) {
        if (tts->pids[i] > 0)
            return true;
    }
    return false;
}

void qb_tts_stop(QbTts* tts) {
    if (!tts)
        return;
    qb_tts_poll(tts);
    signal_speech(tts, SIGTERM);
    memset(tts->pids, 0, sizeof(tts->pids)); /* a later poll collects them once they exit */
}

void qb_tts_poll(QbTts* tts) {
    if (!tts || tts->headless)
        return;
    int   status = 0;
    pid_t pid    = 0;
    while ((pid = waitpid(-1, &status, WNOHANG)) > 0) {
        for (int i = 0; i < MAX_PIDS; ++i) {
            if (tts->pids[i] == pid)
                tts->pids[i] = 0;
        }
    }
}

void qb_tts_free(QbTts* tts) {
    if (!tts)
        return;
    qb_tts_poll(tts);
    /* SIGKILL cannot be ignored, so the wait below is short. */
    signal_speech(tts, SIGKILL);
    for (int i = 0; i < MAX_PIDS; ++i) {
        while (tts->pids[i] > 0 && waitpid(tts->pids[i], nullptr, 0) < 0 && errno == EINTR) {
        }
    }
    qb_tts_poll(tts);
    free(tts);
}
