#ifndef QUIETBOOK_QB_SFX_H
#define QUIETBOOK_QB_SFX_H

/*
 * quietbook/qb_sfx.h — calm procedural instruments and drums, with no audio files.
 *
 * Instruments: "marimba", "bell", "synth". Unknown names play "marimba".
 * Drums: "kick", "snare", "hihat", "bongo", "woodblock", "chime". Unknown names play "bongo".
 */

#include <komodo/km_audio.h>
#include <stdbool.h>
#include <stdint.h>

typedef struct QbSfx QbSfx;

/* Registers the drum sounds with `mixer`. Returns false if `mixer` is null or out of room. */
bool qb_sfx_init(QbSfx** out, KmAudioMixer* mixer);

/* Releases every sound this QbSfx registered. Pass the same mixer as qb_sfx_init. */
void qb_sfx_free(QbSfx* sfx, KmAudioMixer* mixer);

/* Both return 0 if nothing could be played. MIDI notes clamp to 24..108 and volume to 0..0.85.
 * A duration that is not a positive number plays the default length. */
KmVoiceId qb_sfx_play_note(
    QbSfx* sfx, KmAudioMixer* mixer, const char* instrument, int midi_note, double duration_sec, float volume);
KmVoiceId qb_sfx_play_drum(QbSfx* sfx, KmAudioMixer* mixer, const char* drum_name, float volume);

/* Pure, deterministic synthesis to mono samples. Free the result with free(). */
float* qb_sfx_synth_note_alloc(const char* instrument, int midi_note, uint32_t sample_rate, uint32_t* out_frames);
float* qb_sfx_synth_drum_alloc(const char* drum_name, uint32_t sample_rate, uint32_t* out_frames);

#endif /* QUIETBOOK_QB_SFX_H */
