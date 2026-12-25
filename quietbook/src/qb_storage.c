#define _POSIX_C_SOURCE 200809L
#define _DARWIN_C_SOURCE /* macOS hides O_NOFOLLOW and mkdtemp in strict POSIX mode */
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <quietbook/qb_storage.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <summa/path/path.h>
#include <summa/pdf/pdf.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

static constexpr size_t MAX_NAME_BYTES = 64u;
static constexpr size_t MAX_FILE_BYTES = 4u * 1024u * 1024u;
static constexpr size_t MAX_PACK_BYTES = 2u * 1024u * 1024u;

struct QbStorage {
    char* data_dir;
    char* usb_pack_dir;
    bool  headless;
};

[[gnu::format(printf, 3, 4)]] static bool fail(char* err, size_t err_cap, const char* fmt, ...) {
    if (err && err_cap > 0u) {
        va_list args;
        va_start(args, fmt);
        vsnprintf(err, err_cap, fmt, args);
        va_end(args);
    }
    return false;
}

/* ── Paths ───────────────────────────────────────────────────────────────── */

bool qb_storage_init(QbStorage** out, const char* data_dir, const char* usb_pack_dir, bool headless) {
    if (!out)
        return false;
    *out = nullptr;
    if (!data_dir || !*data_dir)
        return false;
    const char* usb = usb_pack_dir;
    if (!usb || !*usb)
        usb = getenv("QUIETBOOK_USB_PACK_DIR");
    if (!usb || !*usb)
        usb = "/run/quietbook-usb";

    QbStorage* const st = calloc(1u, sizeof(*st));
    if (!st)
        return false;
    st->data_dir     = strdup(data_dir);
    st->usb_pack_dir = strdup(usb);
    st->headless     = headless;
    if (!st->data_dir || !st->usb_pack_dir) {
        qb_storage_free(st);
        return false;
    }
    *out = st;
    return true;
}

void qb_storage_free(QbStorage* st) {
    if (!st)
        return;
    free(st->data_dir);
    free(st->usb_pack_dir);
    free(st);
}

bool qb_storage_validate_name(const char* name) {
    static const char allowed[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789._-";
    if (!name || name[0] == '\0' || name[0] == '.' || strstr(name, ".."))
        return false;
    const size_t len = strspn(name, allowed);
    return name[len] == '\0' && len <= MAX_NAME_BYTES;
}

/* Joins a validated name onto `root`; summa/path checks again that the result stays inside. */
static bool join_name(const char* root, const char* name, SummaPathBuffer* out, char* err, size_t err_cap) {
    if (!qb_storage_validate_name(name))
        return fail(err, err_cap, "Names can only use letters, numbers, '-', '_' and '.' (64 at most)");
    const SummaPathStatus status = summa_path_join_safe(root, strlen(root), name, strlen(name), SUMMA_PATH_POSIX, out);
    return status == SUMMA_PATH_OK || fail(err, err_cap, "Cannot use that name: %s", summa_path_status_str(status));
}

/* Resolves <data_dir>/<profile> and, unless `file` is null, <data_dir>/<profile>/<filename>.
 * Free both buffers, even on failure. */
static bool resolve(const QbStorage* st,
                    const char*      profile,
                    const char*      filename,
                    SummaPathBuffer* dir,
                    SummaPathBuffer* file,
                    char*            err,
                    size_t           err_cap) {
    if (!st)
        return fail(err, err_cap, "Storage is not ready");
    return join_name(st->data_dir, profile, dir, err, err_cap) &&
           (!file || join_name(dir->data, filename, file, err, err_cap));
}

static bool make_dirs(char* path, char* err, size_t err_cap) {
    for (char* p = path + 1;; ++p) {
        const char c = *p;
        if (c != '/' && c != '\0')
            continue;
        *p              = '\0';
        const bool made = mkdir(path, 0755) == 0 || errno == EEXIST;
        if (!made)
            fail(err, err_cap, "Cannot create folder %s: %s", path, strerror(errno));
        *p = c;
        if (!made || c == '\0')
            return made;
    }
}

/* ── Files ───────────────────────────────────────────────────────────────── */

static bool write_all(int fd, const char* data, size_t len) {
    while (len > 0u) {
        const ssize_t n = write(fd, data, len);
        if (n < 0 && errno == EINTR)
            continue;
        if (n <= 0)
            return false;
        data += n;
        len -= (size_t)n;
    }
    return true;
}

/* Writes a hidden temporary file beside `path`, then renames it over, so a power cut cannot lose the old copy. */
static bool write_atomic(SummaPathBuffer* dir, const char* path, const char* data, size_t len, char* err, size_t cap) {
    if (!make_dirs(dir->data, err, cap))
        return false;
    static const char suffix[] = "/.tmp.XXXXXX";
    char* const       temp     = malloc(dir->len + sizeof(suffix));
    if (!temp)
        return fail(err, cap, "Out of memory");
    memcpy(temp, dir->data, dir->len);
    memcpy(temp + dir->len, suffix, sizeof(suffix));

    const int fd = mkstemp(temp);
    if (fd < 0) {
        fail(err, cap, "Cannot save %s: %s", path, strerror(errno));
        free(temp);
        return false;
    }
    bool ok    = write_all(fd, data, len) && fsync(fd) == 0;
    int  cause = errno;
    if (close(fd) != 0 && ok) {
        ok    = false;
        cause = errno;
    }
    if (ok && rename(temp, path) != 0) {
        ok    = false;
        cause = errno;
    }
    if (!ok) {
        unlink(temp);
        fail(err, cap, "Cannot save %s: %s", path, strerror(cause));
    }
    free(temp);
    return ok;
}

/* Reads a regular file of at most `max` bytes. Symlinks are refused, since a USB stick could point one anywhere.
 * On failure errno-style `*out_cause` is set (0 if the file itself is unsuitable). */
static bool
read_regular(const char* path, size_t max, char** out_data, size_t* out_len, int* out_cause, char* err, size_t cap) {
    *out_cause = 0;
    /* O_NONBLOCK keeps a FIFO from hanging the open. */
    const int fd = open(path, O_RDONLY | O_NOFOLLOW | O_NONBLOCK | O_CLOEXEC);
    if (fd < 0) {
        *out_cause = errno;
        return fail(err, cap, "Cannot open %s: %s", path, strerror(errno));
    }
    struct stat info;
    if (fstat(fd, &info) != 0 || !S_ISREG(info.st_mode)) {
        close(fd);
        return fail(err, cap, "%s is not a regular file", path);
    }
    if (info.st_size < 0 || (uintmax_t)info.st_size > max) {
        close(fd);
        return fail(err, cap, "%s is too big (the limit is %zu bytes)", path, max);
    }
    const size_t size = (size_t)info.st_size;
    char* const  data = malloc(size + 1u);
    size_t       len  = 0u;
    ssize_t      n    = 0;
    while (data && len < size && ((n = read(fd, data + len, size - len)) > 0 || (n < 0 && errno == EINTR)))
        len += n > 0 ? (size_t)n : 0u;
    const int cause = errno;
    close(fd);
    if (!data)
        return fail(err, cap, "Out of memory");
    if (n < 0) {
        free(data);
        return fail(err, cap, "Cannot read %s: %s", path, strerror(cause));
    }
    data[len] = '\0';
    *out_data = data;
    *out_len  = len;
    return true;
}

bool qb_storage_save(QbStorage*  st,
                     const char* profile,
                     const char* filename,
                     const char* data,
                     size_t      len,
                     char*       err,
                     size_t      err_cap) {
    if (!data && len > 0u)
        return fail(err, err_cap, "Nothing to save");
    if (len > MAX_FILE_BYTES)
        return fail(err, err_cap, "That is too big to save (the limit is %zu bytes)", MAX_FILE_BYTES);
    SummaPathBuffer dir  = {};
    SummaPathBuffer file = {};
    bool            ok   = resolve(st, profile, filename, &dir, &file, err, err_cap);
    ok                   = ok && write_atomic(&dir, file.data, data, len, err, err_cap);
    summa_path_buffer_free(&dir);
    summa_path_buffer_free(&file);
    return ok;
}

bool qb_storage_load(QbStorage*  st,
                     const char* profile,
                     const char* filename,
                     char**      out_data,
                     size_t*     out_len,
                     char*       err,
                     size_t      err_cap) {
    if (!out_data || !out_len)
        return fail(err, err_cap, "Nowhere to load into");
    *out_data             = nullptr;
    *out_len              = 0u;
    int             cause = 0;
    SummaPathBuffer dir   = {};
    SummaPathBuffer file  = {};
    bool            ok    = resolve(st, profile, filename, &dir, &file, err, err_cap);
    ok                    = ok && read_regular(file.data, MAX_FILE_BYTES, out_data, out_len, &cause, err, err_cap);
    summa_path_buffer_free(&dir);
    summa_path_buffer_free(&file);
    return ok;
}

static int compare_names(const void* a, const void* b) {
    return strcmp(*(char* const*)a, *(char* const*)b);
}

/* Appends a copy of `name`, growing the array to each power of two. */
static bool push_name(char*** names, size_t* count, const char* name) {
    if ((*count & (*count - 1u)) == 0u) {
        const size_t cap   = *count == 0u ? 1u : *count * 2u;
        char** const grown = realloc(*names, cap * sizeof(**names));
        if (!grown)
            return false;
        *names = grown;
    }
    (*names)[*count] = strdup(name);
    if (!(*names)[*count])
        return false;
    *count += 1u;
    return true;
}

bool qb_storage_list(
    QbStorage* st, const char* profile, char*** out_names, size_t* out_count, char* err, size_t err_cap) {
    if (!out_names || !out_count)
        return fail(err, err_cap, "Nowhere to list into");
    *out_names          = nullptr;
    *out_count          = 0u;
    SummaPathBuffer dir = {};
    if (!resolve(st, profile, nullptr, &dir, nullptr, err, err_cap)) {
        summa_path_buffer_free(&dir);
        return false;
    }
    DIR* const d     = opendir(dir.data);
    const int  cause = errno;
    if (!d) {
        const bool missing = cause == ENOENT;
        if (!missing)
            fail(err, err_cap, "Cannot open folder %s: %s", dir.data, strerror(cause));
        summa_path_buffer_free(&dir);
        return missing;
    }
    summa_path_buffer_free(&dir);

    char** names = nullptr;
    size_t count = 0u;
    bool   ok    = true;
    for (const struct dirent* e = readdir(d); ok && e; e = readdir(d)) {
        struct stat info;
        if (qb_storage_validate_name(e->d_name) && fstatat(dirfd(d), e->d_name, &info, AT_SYMLINK_NOFOLLOW) == 0 &&
            S_ISREG(info.st_mode))
            ok = push_name(&names, &count, e->d_name);
    }
    closedir(d);
    if (!ok) {
        qb_storage_free_list(names, count);
        return fail(err, err_cap, "Out of memory");
    }
    if (count > 1u)
        qsort(names, count, sizeof(*names), compare_names);
    *out_names = names;
    *out_count = count;
    return true;
}

void qb_storage_free_list(char** names, size_t count) {
    for (size_t i = 0u; names && i < count; ++i)
        free(names[i]);
    free(names);
}

bool qb_storage_load_usb_pack(QbStorage* st, char** out_dron_text, size_t* out_len, char* err, size_t err_cap) {
    if (!st || !out_dron_text || !out_len)
        return fail(err, err_cap, "Storage is not ready");
    *out_dron_text           = nullptr;
    *out_len                 = 0u;
    static const char name[] = "quietbook-pack.dron";
    SummaPathBuffer   path   = {};
    const char* const root   = st->usb_pack_dir;
    if (summa_path_join_safe(root, strlen(root), name, strlen(name), SUMMA_PATH_POSIX, &path) != SUMMA_PATH_OK)
        return fail(err, err_cap, "Cannot use USB pack folder %s", root);
    int  cause = 0;
    bool ok    = read_regular(path.data, MAX_PACK_BYTES, out_dron_text, out_len, &cause, err, err_cap);
    summa_path_buffer_free(&path);
    if (!ok && (cause == ENOENT || cause == ENOTDIR)) {
        fail(err, err_cap, "%s", ""); /* no pack plugged in is not an error */
        ok = true;
    }
    return ok;
}

/* ── PDF export ──────────────────────────────────────────────────────────── */

static constexpr double PAGE_W     = SUMMA_PDF_LETTER_WIDTH;
static constexpr double PAGE_H     = SUMMA_PDF_LETTER_HEIGHT;
static constexpr double MARGIN     = 54.0;
static constexpr double TITLE_SIZE = 20.0;
static constexpr double TEXT_SIZE  = 14.0;

/* Draws text down from `*y`, wrapping at spaces and starting new pages as needed. summa_pdf_text_wrapped does
 * neither page breaks nor long words. Courier is used because every character is exactly 0.6 em wide. */
static bool draw_text(SummaPdfDoc* doc, SummaPdfFont font, double size, double* y, const char* text) {
    const size_t columns     = (size_t)((PAGE_W - 2.0 * MARGIN) / (0.6 * size) + 0.001);
    const double line_height = size * 1.4;
    while (*text) {
        const char* end = text;
        const char* gap = nullptr;
        for (size_t col = 0u; col < columns && *end && *end != '\n'; ++col) {
            if (*end == ' ' && end > text)
                gap = end;
            do {
                end += 1;
            } while (((unsigned char)*end & 0xc0u) == 0x80u);
        }
        if (gap && *end && *end != '\n' && *end != ' ')
            end = gap;

        if (*y - line_height < MARGIN) {
            if (summa_pdf_add_page(doc, PAGE_W, PAGE_H, nullptr) != SUMMA_PDF_OK)
                return false;
            *y = PAGE_H - MARGIN;
        }
        *y -= line_height;
        if (end > text) {
            char* const line = strndup(text, (size_t)(end - text));
            if (!line)
                return false;
            for (char* c = line; *c; ++c) {
                if ((unsigned char)*c < 0x20u || *c == 0x7f)
                    *c = ' ';
            }
            const SummaPdfStatus status = summa_pdf_text(doc, font, size, MARGIN, *y, line);
            free(line);
            if (status != SUMMA_PDF_OK)
                return false;
        }
        text = *end == ' ' || *end == '\n' ? end + 1 : end;
    }
    return true;
}

static bool begin_pdf(SummaPdfDoc* doc, const char* title, double* y) {
    summa_pdf_init(doc);
    *y = PAGE_H - MARGIN;
    if (summa_pdf_set_info(doc, title, nullptr, nullptr, "QuietBook") != SUMMA_PDF_OK ||
        summa_pdf_add_page(doc, PAGE_W, PAGE_H, nullptr) != SUMMA_PDF_OK)
        return false;
    if (title && *title) {
        if (!draw_text(doc, SUMMA_PDF_FONT_COURIER_BOLD, TITLE_SIZE, y, title))
            return false;
        *y -= TITLE_SIZE * 0.5;
    }
    return true;
}

/* Forks twice so the print job belongs to init: nothing here has to wait for it, and qb_tts_poll never sees it. */
static void print_file(const char* path) {
    char* const argv[] = {"lp", "--", (char*)path, nullptr};
    const pid_t pid    = fork();
    if (pid == 0) {
        if (fork() == 0) {
            const int null = open("/dev/null", O_RDWR);
            if (null >= 0) {
                dup2(null, STDIN_FILENO);
                dup2(null, STDOUT_FILENO);
            }
            execvp(argv[0], argv);
        }
        _exit(0);
    }
    while (pid > 0 && waitpid(pid, nullptr, 0) < 0 && errno == EINTR) {
    }
}

static bool save_pdf(const QbStorage*   st,
                     const SummaPdfDoc* doc,
                     const char*        profile,
                     const char*        filename,
                     char*              out_path,
                     size_t             out_path_cap,
                     bool               print_after,
                     char*              err,
                     size_t             err_cap) {
    SummaPathBuffer dir  = {};
    SummaPathBuffer file = {};
    SummaPdfBuffer  pdf  = {};
    bool            ok   = resolve(st, profile, filename, &dir, &file, err, err_cap);
    if (ok && out_path && file.len >= out_path_cap)
        ok = fail(err, err_cap, "The path to %s is too long", filename);
    if (ok) {
        const SummaPdfStatus status = summa_pdf_write(doc, &pdf);
        ok = status == SUMMA_PDF_OK || fail(err, err_cap, "Cannot make the PDF: %s", summa_pdf_status_str(status));
    }
    ok = ok && write_atomic(&dir, file.data, (const char*)pdf.data, pdf.len, err, err_cap);
    if (ok && out_path)
        memcpy(out_path, file.data, file.len + 1u);
    if (ok && print_after && !st->headless) {
        const char* const enabled = getenv("QUIETBOOK_ENABLE_PRINT");
        if (enabled && strcmp(enabled, "1") == 0)
            print_file(file.data);
    }
    summa_pdf_buffer_free(&pdf);
    summa_path_buffer_free(&dir);
    summa_path_buffer_free(&file);
    return ok;
}

bool qb_storage_export_pdf_text(QbStorage*  st,
                                const char* profile,
                                const char* filename,
                                const char* title,
                                const char* text,
                                char*       out_path,
                                size_t      out_path_cap,
                                bool        print_after,
                                char*       err,
                                size_t      err_cap) {
    SummaPdfDoc doc;
    double      y = 0.0;
    const bool  ok =
        (begin_pdf(&doc, title, &y) && draw_text(&doc, SUMMA_PDF_FONT_COURIER, TEXT_SIZE, &y, text ? text : "")) ||
        fail(err, err_cap, "Cannot lay out the PDF");
    const bool saved = ok && save_pdf(st, &doc, profile, filename, out_path, out_path_cap, print_after, err, err_cap);
    summa_pdf_free(&doc);
    return saved;
}

bool qb_storage_export_pdf_art(QbStorage*     st,
                               const char*    profile,
                               const char*    filename,
                               const char*    title,
                               const uint8_t* rgb24,
                               uint32_t       w,
                               uint32_t       h,
                               char*          out_path,
                               size_t         out_path_cap,
                               bool           print_after,
                               char*          err,
                               size_t         err_cap) {
    if (!rgb24 || w == 0u || h == 0u)
        return fail(err, err_cap, "There is no picture to export");
    SummaPdfDoc doc;
    double      y     = 0.0;
    size_t      image = 0u;
    bool        ok = begin_pdf(&doc, title, &y) && summa_pdf_add_image_rgb(&doc, w, h, rgb24, &image) == SUMMA_PDF_OK;
    if (ok && y - MARGIN < PAGE_H / 4.0) { /* a very long title left no room */
        ok = summa_pdf_add_page(&doc, PAGE_W, PAGE_H, nullptr) == SUMMA_PDF_OK;
        y  = PAGE_H - MARGIN;
    }
    /* Fit the picture in the space left, keeping its shape. */
    const double scale_w = (PAGE_W - 2.0 * MARGIN) / (double)w;
    const double scale_h = (y - MARGIN) / (double)h;
    const double scale   = scale_w < scale_h ? scale_w : scale_h;
    const double draw_w  = (double)w * scale;
    const double draw_h  = (double)h * scale;
    ok = ok && summa_pdf_draw_image(&doc, image, (PAGE_W - draw_w) / 2.0, y - draw_h, draw_w, draw_h) == SUMMA_PDF_OK;
    if (ok)
        ok = save_pdf(st, &doc, profile, filename, out_path, out_path_cap, print_after, err, err_cap);
    else
        fail(err, err_cap, "Cannot lay out the PDF");
    summa_pdf_free(&doc);
    return ok;
}
