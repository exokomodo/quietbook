#ifndef QUIETBOOK_QB_TTS_H
#define QUIETBOOK_QB_TTS_H

/*
 * quietbook/qb_tts.h — offline, non-blocking text-to-speech through a local program.
 *
 * The first usable backend wins:
 *   1. $QUIETBOOK_TTS_CMD   one program (a path or a name in PATH), run with the text as its only argument
 *   2. piper                needs $QUIETBOOK_PIPER_MODEL (a readable .onnx file) and pw-play or aplay
 *   3. espeak-ng
 *   4. say                  macOS only
 */

#include <stdbool.h>
#include <stddef.h>

typedef enum {
    QB_TTS_BACKEND_NONE = 0,
    QB_TTS_BACKEND_CUSTOM_ENV,
    QB_TTS_BACKEND_PIPER,
    QB_TTS_BACKEND_ESPEAK_NG,
    QB_TTS_BACKEND_MACOS_SAY,
} QbTtsBackend;

typedef struct QbTts QbTts;

/* Succeeds even when no backend is found. A headless QbTts has no backend and never starts a process. */
bool         qb_tts_init(QbTts** out, bool headless);
void         qb_tts_free(QbTts* tts); /* stops any speech */
QbTtsBackend qb_tts_backend(const QbTts* tts);

/* Drops control characters and invalid UTF-8, collapses whitespace, trims, and cuts to at most 256 bytes
 * between characters. Returns false if nothing is left. */
bool qb_tts_sanitize_text(const char* in, char* out, size_t out_cap);

/* Speaks `text`, cutting off whatever is still being spoken. Headless, it only checks the text.
 * Returns false if there is nothing to say or nothing to say it with. */
bool qb_tts_speak(QbTts* tts, const char* text);

/* True until every process of the last utterance has ended and qb_tts_poll has collected it. Never true headless. */
bool qb_tts_speaking(const QbTts* tts);

/* Cuts off whatever is being spoken. */
void qb_tts_stop(QbTts* tts);

/* Collects finished children; call once per frame. It reaps every child of this process, so any other
 * code that forks must collect its own children before returning. */
void qb_tts_poll(QbTts* tts);

#endif /* QUIETBOOK_QB_TTS_H */
