#ifndef QUIETBOOK_QB_SFX_H
#define QUIETBOOK_QB_SFX_H

/*
 * quietbook/qb_sfx.h — calm procedural instruments and drums, with no audio files.
 *
 * This holds the one list of instruments and drums. The sandbox reads it here, and the rooms through (quietbook host).
 * Unknown instruments play "marimba", and unknown drums play "bongo".
 */

#include <komodo/km_audio.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

/* The most memory that notes take up, all together. A half-second note takes about 0.2 MB, and as much again while the
 * mixer has a copy of it. */
static constexpr size_t QB_SFX_MAX_CACHE_BYTES = 48u * 1024u * 1024u;

typedef struct QbSfx QbSfx;

/* The instruments, one group after another, and the drums. Null past the end. */
size_t      qb_sfx_instrument_count(void);
const char* qb_sfx_instrument_name(size_t index);
const char* qb_sfx_instrument_group(size_t index);
size_t      qb_sfx_drum_count(void);
const char* qb_sfx_drum_name(size_t index);

/* Registers the drum sounds with `mixer`. Returns false if `mixer` is null or out of room. */
bool qb_sfx_init(QbSfx** out, KmAudioMixer* mixer);

/* Releases every sound this QbSfx registered. Pass the same mixer as qb_sfx_init. */
void qb_sfx_free(QbSfx* sfx, KmAudioMixer* mixer);

/* Both return 0 if nothing could be played. MIDI notes clamp to 24..108 and volume to 0..0.85.
 * A duration that is not a positive number plays the default length. */
KmVoiceId qb_sfx_play_note(
    QbSfx* sfx, KmAudioMixer* mixer, const char* instrument, int midi_note, double duration_sec, float volume);
KmVoiceId qb_sfx_play_drum(QbSfx* sfx, KmAudioMixer* mixer, const char* drum_name, float volume);

/* Makes a note ahead of time, so that playing it later takes no time. */
void qb_sfx_prepare_note(QbSfx* sfx, KmAudioMixer* mixer, const char* instrument, int midi_note, double duration_sec);

size_t   qb_sfx_cached_bytes(const QbSfx* sfx);
uint64_t qb_sfx_notes_made(const QbSfx* sfx); /* since qb_sfx_init */

/* Pure, deterministic synthesis to mono samples. Free the result with free(). */
float* qb_sfx_synth_note_alloc(const char* instrument, int midi_note, uint32_t sample_rate, uint32_t* out_frames);
float* qb_sfx_synth_drum_alloc(const char* drum_name, uint32_t sample_rate, uint32_t* out_frames);

#endif /* QUIETBOOK_QB_SFX_H */
