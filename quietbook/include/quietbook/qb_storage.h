#ifndef QUIETBOOK_QB_STORAGE_H
#define QUIETBOOK_QB_STORAGE_H

/*
 * quietbook/qb_storage.h — per-profile files under <data_dir>/<profile>/, PDF export, and USB packs.
 *
 * Functions with `err` return false on failure and write a message there; `err` may be null.
 * Free loaded data with free() and lists with qb_storage_free_list().
 */

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

typedef struct QbStorage QbStorage;

/* If `usb_pack_dir` is null or empty, uses $QUIETBOOK_USB_PACK_DIR, then /run/quietbook-usb.
 * A headless QbStorage never prints. */
bool qb_storage_init(QbStorage** out, const char* data_dir, const char* usb_pack_dir, bool headless);
void qb_storage_free(QbStorage* st);

/* Profile and file names: 1 to 64 of [A-Za-z0-9._-], with no leading "." and no "..". */
bool qb_storage_validate_name(const char* name);

/* Creates the profile if needed and replaces the file atomically. Files are limited to 4 MiB. */
bool qb_storage_save(
    QbStorage* st, const char* profile, const char* filename, const char* data, size_t len, char* err, size_t err_cap);

/* `*out_data` is NUL-terminated past `*out_len`. A missing file is an error. */
bool qb_storage_load(QbStorage*  st,
                     const char* profile,
                     const char* filename,
                     char**      out_data,
                     size_t*     out_len,
                     char*       err,
                     size_t      err_cap);

/* Lists files in byte order. A profile with nothing saved yet is an empty list. */
bool qb_storage_list(
    QbStorage* st, const char* profile, char*** out_names, size_t* out_count, char* err, size_t err_cap);
void qb_storage_free_list(char** names, size_t count);

/* Export Letter-size PDFs into the profile. `title` and `out_path` may be null; `out_path` receives the
 * path written. `print_after` also sends it to the local `lp`, but only when $QUIETBOOK_ENABLE_PRINT is "1". */
bool qb_storage_export_pdf_text(QbStorage*  st,
                                const char* profile,
                                const char* filename,
                                const char* title,
                                const char* text,
                                char*       out_path,
                                size_t      out_path_cap,
                                bool        print_after,
                                char*       err,
                                size_t      err_cap);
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
                               size_t         err_cap);

/* Reads <usb_pack_dir>/quietbook-pack.dron, up to 2 MiB. With no pack plugged in it returns true and
 * sets `*out_dron_text` to null. */
bool qb_storage_load_usb_pack(QbStorage* st, char** out_dron_text, size_t* out_len, char* err, size_t err_cap);

#endif /* QUIETBOOK_QB_STORAGE_H */
