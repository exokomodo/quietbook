#include <math.h>
#include <quietbook/qb_sfx.h>
#include <stdlib.h>
#include <string.h>
#include <summa/sfx/sfx.h>

typedef enum {
    INSTRUMENT_MARIMBA = 0,
    INSTRUMENT_BELL,
    INSTRUMENT_SYNTH,
    INSTRUMENT_COUNT
} Instrument;
typedef enum {
    DRUM_KICK = 0,
    DRUM_SNARE,
    DRUM_HIHAT,
    DRUM_BONGO,
    DRUM_WOODBLOCK,
    DRUM_CHIME,
    DRUM_COUNT
} Drum;

static const char* const INSTRUMENT_NAMES[INSTRUMENT_COUNT] = {"marimba", "bell", "synth"};
static const char* const DRUM_NAMES[DRUM_COUNT] = {"kick", "snare", "hihat", "bongo", "woodblock", "chime"};

static constexpr float  MAX_VOLUME     = 0.85f;
static constexpr double DEFAULT_LENGTH = 0.5;

/* As many notes as the mixer has voices, so an evicted note has almost always finished playing.
 * With the drums this leaves 26 of the mixer's sounds for everyone else. */
enum {
    NOTE_CACHE_SIZE = KM_AUDIO_MAX_VOICES
};

typedef struct {
    KmSoundId  sound; /* 0 = empty */
    Instrument instrument;
    int        midi_note;
    int        centiseconds;
    uint64_t   last_used;
} CachedNote;

struct QbSfx {
    KmSoundId  drums[DRUM_COUNT];
    CachedNote notes[NOTE_CACHE_SIZE];
    uint64_t   clock;
};

static int find_name(const char* const* names, int count, const char* name, int fallback) {
    for (int i = 0; name && i < count; ++i) {
        if (strcmp(names[i], name) == 0)
            return i;
    }
    return fallback;
}

static Instrument find_instrument(const char* name) {
    return (Instrument)find_name(INSTRUMENT_NAMES, INSTRUMENT_COUNT, name, INSTRUMENT_MARIMBA);
}

static Drum find_drum(const char* name) {
    return (Drum)find_name(DRUM_NAMES, DRUM_COUNT, name, DRUM_BONGO);
}

static int clamp_note(int note) {
    return note < 24 ? 24 : note > 108 ? 108 : note;
}

/* NaN and negatives become silence. */
static float clamp_volume(float volume) {
    return volume > 0.0f ? fminf(volume, MAX_VOLUME) : 0.0f;
}

static int clamp_centiseconds(double duration_sec) {
    const double seconds = duration_sec > 0.0 ? fmin(fmax(duration_sec, 0.05), 4.0) : DEFAULT_LENGTH;
    return (int)lround(seconds * 100.0);
}

static SummaSfxPatch note_patch(Instrument instrument, int midi_note, float seconds) {
    SummaSfxPatch p = summa_sfx_patch_default();
    p.base_freq     = 440.0f * powf(2.0f, (float)(midi_note - 69) / 12.0f);
    p.env_punch     = 0.0f;
    p.volume        = 0.6f;
    switch (instrument) {
    case INSTRUMENT_BELL:
        p.wave        = SUMMA_SFX_WAVE_FM_2OP;
        p.fm_ratio    = 3.5f;
        p.fm_depth    = 0.7f;
        p.env_attack  = 0.004f;
        p.env_sustain = 0.0f;
        p.env_decay   = seconds + 0.6f;
        p.volume      = 0.5f;
        break;
    case INSTRUMENT_SYNTH:
        p.wave          = SUMMA_SFX_WAVE_TRIANGLE;
        p.env_attack    = 0.03f;
        p.env_sustain   = seconds;
        p.env_decay     = 0.2f;
        p.filter_mode   = SUMMA_SFX_FILTER_LP;
        p.filter_cutoff = fminf(fmaxf(1800.0f, p.base_freq * 2.0f), 6000.0f);
        break;
    default:
        /* A marimba bar's first overtone sits two octaves above its note. */
        p.wave        = SUMMA_SFX_WAVE_FM_2OP;
        p.fm_ratio    = 4.0f;
        p.fm_depth    = 0.35f;
        p.env_attack  = 0.004f;
        p.env_sustain = 0.0f;
        p.env_decay   = seconds;
        break;
    }
    return p;
}

static SummaSfxPatch drum_patch(Drum drum) {
    SummaSfxPatch p = summa_sfx_patch_default();
    p.env_attack    = 0.003f;
    p.env_sustain   = 0.0f;
    p.env_punch     = 0.0f;
    p.volume        = 0.6f;
    switch (drum) {
    case DRUM_KICK:
        p.wave      = SUMMA_SFX_WAVE_SINE;
        p.base_freq = 120.0f;
        p.freq_ramp = -400.0f;
        p.min_freq  = 48.0f;
        p.env_decay = 0.3f;
        p.volume    = 0.8f;
        break;
    case DRUM_SNARE:
        p.wave          = SUMMA_SFX_WAVE_PINK_NOISE;
        p.env_decay     = 0.16f;
        p.filter_mode   = SUMMA_SFX_FILTER_LP;
        p.filter_cutoff = 4000.0f;
        break;
    case DRUM_HIHAT:
        p.wave          = SUMMA_SFX_WAVE_WHITE_NOISE;
        p.env_decay     = 0.06f;
        p.filter_mode   = SUMMA_SFX_FILTER_HP;
        p.filter_cutoff = 6000.0f;
        p.volume        = 0.2f;
        break;
    case DRUM_WOODBLOCK:
        p.wave      = SUMMA_SFX_WAVE_TRIANGLE;
        p.base_freq = 880.0f;
        p.env_decay = 0.08f;
        break;
    case DRUM_CHIME:
        p.wave      = SUMMA_SFX_WAVE_FM_2OP;
        p.base_freq = 1318.5f;
        p.fm_ratio  = 3.5f;
        p.fm_depth  = 0.5f;
        p.env_decay = 1.4f;
        p.volume    = 0.4f;
        break;
    default:
        p.wave      = SUMMA_SFX_WAVE_SINE;
        p.base_freq = 260.0f;
        p.freq_ramp = -300.0f;
        p.min_freq  = 190.0f;
        p.env_decay = 0.22f;
        break;
    }
    return p;
}

static KmSoundId register_patch(KmAudioMixer* mixer, const SummaSfxPatch* patch) {
    uint32_t        frames = 0u;
    float* const    pcm    = summa_sfx_synthesize_alloc(patch, mixer->sample_rate, &frames);
    const KmSoundId sound  = km_audio_create_pcm(mixer, pcm, frames, 1u, mixer->sample_rate);
    free(pcm);
    return sound;
}

bool qb_sfx_init(QbSfx** out, KmAudioMixer* mixer) {
    if (!out)
        return false;
    *out = nullptr;
    if (!mixer)
        return false;
    QbSfx* const sfx = calloc(1u, sizeof(*sfx));
    if (!sfx)
        return false;
    for (int i = 0; i < DRUM_COUNT; ++i) {
        const SummaSfxPatch patch = drum_patch((Drum)i);
        sfx->drums[i]             = register_patch(mixer, &patch);
        if (sfx->drums[i] == 0u) {
            qb_sfx_free(sfx, mixer);
            return false;
        }
    }
    *out = sfx;
    return true;
}

void qb_sfx_free(QbSfx* sfx, KmAudioMixer* mixer) {
    if (!sfx)
        return;
    for (int i = 0; i < DRUM_COUNT; ++i)
        km_audio_destroy_sound(mixer, sfx->drums[i]);
    for (int i = 0; i < NOTE_CACHE_SIZE; ++i)
        km_audio_destroy_sound(mixer, sfx->notes[i].sound);
    free(sfx);
}

KmVoiceId qb_sfx_play_note(
    QbSfx* sfx, KmAudioMixer* mixer, const char* instrument, int midi_note, double duration_sec, float volume) {
    if (!sfx || !mixer)
        return 0u;
    const Instrument kind         = find_instrument(instrument);
    const int        note         = clamp_note(midi_note);
    const int        centiseconds = clamp_centiseconds(duration_sec);

    CachedNote* slot = &sfx->notes[0];
    for (int i = 0; i < NOTE_CACHE_SIZE; ++i) {
        CachedNote* const c = &sfx->notes[i];
        if (c->sound != 0u && c->instrument == kind && c->midi_note == note && c->centiseconds == centiseconds) {
            slot = c;
            break;
        }
        if (c->last_used < slot->last_used)
            slot = c;
    }
    if (slot->sound == 0u || slot->instrument != kind || slot->midi_note != note ||
        slot->centiseconds != centiseconds) {
        const SummaSfxPatch patch = note_patch(kind, note, (float)centiseconds / 100.0f);
        km_audio_destroy_sound(mixer, slot->sound);
        *slot = (CachedNote){
            .sound        = register_patch(mixer, &patch),
            .instrument   = kind,
            .midi_note    = note,
            .centiseconds = centiseconds,
        };
    }
    if (slot->sound == 0u)
        return 0u;
    slot->last_used = ++sfx->clock;
    return km_audio_play_sound(mixer, slot->sound, clamp_volume(volume), 0.0f, 1.0f, false);
}

KmVoiceId qb_sfx_play_drum(QbSfx* sfx, KmAudioMixer* mixer, const char* drum_name, float volume) {
    if (!sfx || !mixer)
        return 0u;
    return km_audio_play_sound(mixer, sfx->drums[find_drum(drum_name)], clamp_volume(volume), 0.0f, 1.0f, false);
}

float* qb_sfx_synth_note_alloc(const char* instrument, int midi_note, uint32_t sample_rate, uint32_t* out_frames) {
    const SummaSfxPatch patch = note_patch(find_instrument(instrument), clamp_note(midi_note), (float)DEFAULT_LENGTH);
    return summa_sfx_synthesize_alloc(&patch, sample_rate, out_frames);
}

float* qb_sfx_synth_drum_alloc(const char* drum_name, uint32_t sample_rate, uint32_t* out_frames) {
    const SummaSfxPatch patch = drum_patch(find_drum(drum_name));
    return summa_sfx_synthesize_alloc(&patch, sample_rate, out_frames);
}
