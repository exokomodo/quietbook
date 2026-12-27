#include <math.h>
#include <quietbook/qb_sfx.h>
#include <stdlib.h>
#include <string.h>
#include <summa/sfx/sfx.h>

/* ── The one list of instruments and drums ───────────────────────────────── */

/* One of the sounds that together make an instrument. Zero means "none" everywhere but in `ring`. */
typedef struct {
    SummaSfxWave wave;
    float        pitch; /* times the note */
    float        level;
    float        fm_ratio, fm_depth;
    float        attack;  /* seconds */
    float        ring;    /* struck instruments: share of the whole decay; 0 means all of it */
    float        vibrato; /* share of the pitch */
    float        cutoff;  /* times the note: low-pass, or band-pass for noise */
} Layer;

enum {
    MAX_LAYERS = 3
};

typedef struct {
    const char* name;
    const char* group;
    bool        struck; /* dies away by itself instead of holding for the length of the note */
    float       tail;   /* seconds it sounds after the note's length */
    Layer       layers[MAX_LAYERS];
} Instrument;

#define FM SUMMA_SFX_WAVE_FM_2OP
#define SINE SUMMA_SFX_WAVE_SINE
#define SOFT SUMMA_SFX_WAVE_TRIANGLE
#define BREATH SUMMA_SFX_WAVE_WHITE_NOISE

/* An FM ratio of 1 gives every overtone, 2 only the odd ones, and a fraction the clang of metal. */
static const Instrument INSTRUMENTS[] = {
    {"piano",
     "Keys",
     true,
     0.9f,
     {{FM, 1.0f, 0.6f, .fm_ratio = 1.0f, .fm_depth = 1.5f, .attack = 0.004f},
      {FM, 1.0f, 0.35f, .fm_ratio = 3.0f, .fm_depth = 1.2f, .attack = 0.003f, .ring = 0.5f},
      {SINE, 2.0f, 0.2f, .attack = 0.004f, .ring = 0.6f}}},
    {"organ",
     "Keys",
     false,
     0.08f,
     {{SINE, 1.0f, 0.4f, .attack = 0.02f},
      {SINE, 2.0f, 0.35f, .attack = 0.02f},
      {SINE, 3.0f, 0.25f, .attack = 0.02f}}},
    {"accordion",
     "Keys",
     false,
     0.1f,
     {{FM, 1.0f, 0.4f, .fm_ratio = 2.0f, .fm_depth = 2.2f, .attack = 0.06f},
      {FM, 1.008f, 0.4f, .fm_ratio = 1.0f, .fm_depth = 1.8f, .attack = 0.06f}}},

    {"violin",
     "Strings",
     false,
     0.16f,
     {{FM, 1.0f, 0.6f, .fm_ratio = 1.0f, .fm_depth = 1.7f, .attack = 0.09f, .vibrato = 0.008f},
      {FM, 3.0f, 0.2f, .fm_ratio = 1.0f, .fm_depth = 1.0f, .attack = 0.11f, .vibrato = 0.008f}}},
    {"cello",
     "Strings",
     false,
     0.22f,
     {{FM, 0.5f, 0.75f, .fm_ratio = 1.0f, .fm_depth = 1.5f, .attack = 0.13f, .vibrato = 0.005f},
      {FM, 1.0f, 0.3f, .fm_ratio = 1.0f, .fm_depth = 0.8f, .attack = 0.13f, .vibrato = 0.005f}}},
    {"guitar",
     "Strings",
     true,
     0.7f,
     {{SOFT, 1.0f, 0.3f, .attack = 0.003f},
      {FM, 1.0f, 0.8f, .fm_ratio = 1.0f, .fm_depth = 2.8f, .attack = 0.003f, .ring = 0.7f}}},
    {"banjo",
     "Strings",
     true,
     0.1f,
     {{FM, 1.0f, 0.45f, .fm_ratio = 1.0f, .fm_depth = 3.0f, .attack = 0.003f, .ring = 0.8f},
      {FM, 2.0f, 0.35f, .fm_ratio = 3.0f, .fm_depth = 1.5f, .attack = 0.003f, .ring = 0.5f}}},
    {"harp",
     "Strings",
     true,
     1.3f,
     {{SINE, 1.0f, 0.6f, .attack = 0.006f},
      {SINE, 2.0f, 0.12f, .attack = 0.004f, .ring = 0.5f},
      {SINE, 4.0f, 0.25f, .attack = 0.003f, .ring = 0.15f}}},
    /* Basses sound an octave below the notes they read. */
    {"bass",
     "Strings",
     true,
     0.5f,
     {{SOFT, 0.5f, 0.7f, .attack = 0.006f},
      {FM, 0.5f, 0.3f, .fm_ratio = 2.0f, .fm_depth = 1.6f, .attack = 0.004f, .ring = 0.3f}}},

    {"flute",
     "Wind",
     false,
     0.12f,
     {{SINE, 1.0f, 0.6f, .attack = 0.07f, .vibrato = 0.005f},
      {SINE, 2.0f, 0.15f, .attack = 0.09f, .vibrato = 0.005f},
      {BREATH, 1.0f, 0.12f, .attack = 0.03f, .cutoff = 2.0f}}},
    {"whistle",
     "Wind",
     false,
     0.08f,
     {{SINE, 2.0f, 0.6f, .attack = 0.04f, .vibrato = 0.012f}, {BREATH, 1.0f, 0.12f, .attack = 0.03f, .cutoff = 4.0f}}},
    {"clarinet", "Wind", false, 0.1f, {{FM, 1.0f, 0.6f, .fm_ratio = 2.0f, .fm_depth = 1.3f, .attack = 0.05f}}},
    {"trumpet",
     "Wind",
     false,
     0.09f,
     {{FM, 1.0f, 0.5f, .fm_ratio = 1.0f, .fm_depth = 2.8f, .attack = 0.035f, .vibrato = 0.003f},
      {FM, 2.0f, 0.2f, .fm_ratio = 1.0f, .fm_depth = 1.2f, .attack = 0.05f, .vibrato = 0.003f}}},
    {"choir",
     "Wind",
     false,
     0.3f,
     {{SOFT, 1.0f, 0.4f, .attack = 0.16f, .vibrato = 0.009f},
      {SINE, 1.009f, 0.4f, .attack = 0.2f, .vibrato = 0.004f},
      {SINE, 2.005f, 0.2f, .attack = 0.2f, .vibrato = 0.007f}}},

    /* A marimba bar's first overtone sits two octaves above its note. */
    {"marimba",
     "Bells and mallets",
     true,
     0.1f,
     {{FM, 1.0f, 0.6f, .fm_ratio = 4.0f, .fm_depth = 0.35f, .attack = 0.004f}}},
    {"xylophone",
     "Bells and mallets",
     true,
     -0.1f,
     {{FM, 2.0f, 0.6f, .fm_ratio = 3.0f, .fm_depth = 0.8f, .attack = 0.003f},
      {SINE, 6.0f, 0.2f, .attack = 0.003f, .ring = 0.2f}}},
    {"bell",
     "Bells and mallets",
     true,
     0.9f,
     {{FM, 1.0f, 0.5f, .fm_ratio = 3.5f, .fm_depth = 0.7f, .attack = 0.004f}}},
    {"music-box",
     "Bells and mallets",
     true,
     0.7f,
     {{SINE, 2.0f, 0.5f, .attack = 0.003f},
      {SINE, 4.0f, 0.25f, .attack = 0.003f, .ring = 0.5f},
      {FM, 8.0f, 0.12f, .fm_ratio = 1.5f, .fm_depth = 0.5f, .attack = 0.003f, .ring = 0.15f}}},
    {"kalimba",
     "Bells and mallets",
     true,
     0.4f,
     {{SINE, 1.0f, 0.6f, .attack = 0.005f}, {SINE, 5.4f, 0.45f, .attack = 0.003f, .ring = 0.35f}}},
    {"steel-drum",
     "Bells and mallets",
     true,
     0.4f,
     {{FM, 1.0f, 0.45f, .fm_ratio = 2.0f, .fm_depth = 0.6f, .attack = 0.012f, .vibrato = 0.004f},
      {SINE, 2.01f, 0.4f, .attack = 0.03f, .ring = 0.8f, .vibrato = 0.006f},
      {SINE, 3.0f, 0.2f, .attack = 0.01f, .ring = 0.4f}}},

    {"synth", "Electronic", false, 0.2f, {{SOFT, 1.0f, 0.6f, .attack = 0.03f, .cutoff = 4.0f}}},
};

#undef FM
#undef SINE
#undef SOFT
#undef BREATH

/* The number keys in Music play these in this order. */
typedef enum {
    DRUM_KICK = 0,
    DRUM_SNARE,
    DRUM_HIHAT,
    DRUM_BONGO,
    DRUM_CHIME,
    DRUM_WOODBLOCK,
    DRUM_TOM,
    DRUM_CLAP,
    DRUM_TAMBOURINE,
    DRUM_COWBELL,
    DRUM_COUNT
} Drum;

static const char* const DRUM_NAMES[DRUM_COUNT] = {
    "kick", "snare", "hihat", "bongo", "chime", "woodblock", "tom", "clap", "tambourine", "cowbell"};

static constexpr size_t INSTRUMENT_COUNT = sizeof(INSTRUMENTS) / sizeof(INSTRUMENTS[0]);

size_t qb_sfx_instrument_count(void) {
    return INSTRUMENT_COUNT;
}

const char* qb_sfx_instrument_name(size_t index) {
    return index < INSTRUMENT_COUNT ? INSTRUMENTS[index].name : nullptr;
}

const char* qb_sfx_instrument_group(size_t index) {
    return index < INSTRUMENT_COUNT ? INSTRUMENTS[index].group : nullptr;
}

size_t qb_sfx_drum_count(void) {
    return DRUM_COUNT;
}

const char* qb_sfx_drum_name(size_t index) {
    return index < DRUM_COUNT ? DRUM_NAMES[index] : nullptr;
}

static const Instrument* find_instrument(const char* name) {
    const Instrument* fallback = &INSTRUMENTS[0];
    for (size_t i = 0u; i < INSTRUMENT_COUNT; ++i) {
        if (name && strcmp(INSTRUMENTS[i].name, name) == 0)
            return &INSTRUMENTS[i];
        if (strcmp(INSTRUMENTS[i].name, "marimba") == 0)
            fallback = &INSTRUMENTS[i];
    }
    return fallback;
}

static Drum find_drum(const char* name) {
    for (int i = 0; name && i < DRUM_COUNT; ++i) {
        if (strcmp(DRUM_NAMES[i], name) == 0)
            return (Drum)i;
    }
    return DRUM_BONGO;
}

/* ── Making sounds ───────────────────────────────────────────────────────── */

static constexpr float  MAX_VOLUME      = 0.85f;
static constexpr double DEFAULT_LENGTH  = 0.5;
static constexpr float  LOUDNESS        = 0.28f; /* the RMS of the loudest LOUDNESS_WINDOW */
static constexpr float  LOUDNESS_WINDOW = 0.05f;
static constexpr float  MAX_PEAK        = 0.8f;
static constexpr float  END_FADE        = 0.005f; /* covers what filters and echoes leave over */
static constexpr float  HIGHEST_FREQ    = 14000.0f;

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

/* Fades out the end, and makes every sound as loud as the others times `level`. */
static void finish(float* pcm, uint32_t frames, uint32_t sample_rate, float level) {
    const uint32_t fade = (uint32_t)(END_FADE * (float)sample_rate);
    for (uint32_t i = 0u; i < fade && i < frames; ++i)
        pcm[frames - 1u - i] *= (float)i / (float)fade;

    const uint32_t window  = (uint32_t)(LOUDNESS_WINDOW * (float)sample_rate) + 1u;
    double         sum     = 0.0;
    double         loudest = 0.0;
    float          peak    = 0.0f;
    for (uint32_t i = 0u; i < frames; ++i) {
        sum += (double)pcm[i] * (double)pcm[i];
        if (i >= window)
            sum -= (double)pcm[i - window] * (double)pcm[i - window];
        loudest = fmax(loudest, sum);
        peak    = fmaxf(peak, fabsf(pcm[i]));
    }
    if (peak <= 0.0f)
        return;
    const float gain = fminf(level * LOUDNESS / (float)sqrt(loudest / window), MAX_PEAK / peak);
    for (uint32_t i = 0u; i < frames; ++i)
        pcm[i] *= gain;
}

/* Mixes the patches into one sound. With `curved`, each fades fast and then slowly, as things that were struck do. */
static float* render(
    const SummaSfxPatch* patches, size_t count, bool curved, float level, uint32_t sample_rate, uint32_t* out_frames) {
    uint32_t frames = 0u;
    for (size_t p = 0u; p < count; ++p) {
        const uint32_t n = summa_sfx_estimate_frames(&patches[p], sample_rate);
        frames           = n > frames ? n : frames;
    }
    if (out_frames)
        *out_frames = 0u;
    float* const mix   = calloc((size_t)frames + 1u, sizeof(float));
    float* const layer = malloc(((size_t)frames + 1u) * sizeof(float));
    if (!mix || !layer) {
        free(mix);
        free(layer);
        return nullptr;
    }
    for (size_t p = 0u; p < count; ++p) {
        const uint32_t n = summa_sfx_synthesize_f32(&patches[p], sample_rate, layer, frames);
        for (uint32_t i = 0u; i < n; ++i)
            mix[i] += layer[i] * (curved ? 1.0f - (float)i / (float)n : 1.0f);
    }
    free(layer);
    finish(mix, frames, sample_rate, level);
    if (out_frames)
        *out_frames = frames;
    return mix;
}

static SummaSfxPatch layer_patch(const Instrument* instrument, const Layer* layer, float note_freq, float seconds) {
    SummaSfxPatch p    = summa_sfx_patch_default();
    const float   freq = note_freq * layer->pitch;
    p.wave             = layer->wave;
    p.base_freq        = freq;
    p.min_freq         = 10.0f;
    p.volume           = layer->level;
    p.fm_ratio         = layer->fm_ratio;
    p.fm_depth         = layer->fm_depth * fminf(1.0f, 1500.0f / freq); /* high notes would turn harsh */
    p.vib_depth        = layer->vibrato * freq;
    p.vib_speed        = 5.5f;
    p.env_punch        = 0.0f;
    p.env_attack       = layer->attack;
    if (instrument->struck) {
        const float whole = fmaxf(seconds + instrument->tail, 0.15f);
        p.env_sustain     = 0.0f;
        p.env_decay       = whole * (layer->ring > 0.0f ? layer->ring : 1.0f);
    } else {
        p.env_sustain = seconds;
        p.env_decay   = instrument->tail;
    }
    if (layer->cutoff > 0.0f) {
        p.filter_mode   = layer->wave == SUMMA_SFX_WAVE_WHITE_NOISE ? SUMMA_SFX_FILTER_BP : SUMMA_SFX_FILTER_LP;
        p.filter_cutoff = fminf(fmaxf(note_freq * layer->cutoff, 300.0f), 6000.0f);
    }
    return p;
}

static float*
note_alloc(const Instrument* instrument, int midi_note, float seconds, uint32_t sample_rate, uint32_t* out_frames) {
    const float   freq = 440.0f * powf(2.0f, (float)(midi_note - 69) / 12.0f);
    SummaSfxPatch patches[MAX_LAYERS];
    size_t        count = 0u;
    for (size_t i = 0u; i < MAX_LAYERS; ++i) {
        const Layer* const layer = &instrument->layers[i];
        if (layer->level > 0.0f && freq * layer->pitch < HIGHEST_FREQ)
            patches[count++] = layer_patch(instrument, layer, freq, seconds);
    }
    return render(patches, count, instrument->struck, 1.0f, sample_rate, out_frames);
}

static float* drum_alloc(Drum drum, uint32_t sample_rate, uint32_t* out_frames) {
    SummaSfxPatch p     = summa_sfx_patch_default();
    float         level = 1.0f;
    p.env_attack        = 0.003f;
    p.env_sustain       = 0.0f;
    p.env_punch         = 0.0f;
    p.volume            = 0.6f;
    switch (drum) {
    case DRUM_KICK:
        p.wave      = SUMMA_SFX_WAVE_SINE;
        p.base_freq = 120.0f;
        p.freq_ramp = -400.0f;
        p.min_freq  = 48.0f;
        p.env_decay = 0.3f;
        level       = 1.3f; /* low sounds seem quieter */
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
        level           = 0.6f; /* high ones seem louder */
        break;
    case DRUM_CHIME:
        p.wave      = SUMMA_SFX_WAVE_FM_2OP;
        p.base_freq = 1318.5f;
        p.fm_ratio  = 3.5f;
        p.fm_depth  = 0.5f;
        p.env_decay = 1.4f;
        level       = 0.8f;
        break;
    case DRUM_WOODBLOCK:
        p.wave      = SUMMA_SFX_WAVE_TRIANGLE;
        p.base_freq = 880.0f;
        p.env_decay = 0.08f;
        break;
    case DRUM_TOM:
        p.wave      = SUMMA_SFX_WAVE_SINE;
        p.base_freq = 170.0f;
        p.freq_ramp = -200.0f;
        p.min_freq  = 95.0f;
        p.env_decay = 0.45f;
        level       = 1.2f;
        break;
    case DRUM_CLAP: /* echoes make one burst into many hands */
        p.wave             = SUMMA_SFX_WAVE_WHITE_NOISE;
        p.env_attack       = 0.002f;
        p.env_decay        = 0.09f;
        p.filter_mode      = SUMMA_SFX_FILTER_BP;
        p.filter_cutoff    = 1500.0f;
        p.filter_resonance = 0.5f;
        p.delay_ms         = 14.0f;
        p.delay_feedback   = 0.5f;
        p.delay_mix        = 0.6f;
        break;
    case DRUM_TAMBOURINE: /* the same, for its jingles */
        p.wave             = SUMMA_SFX_WAVE_WHITE_NOISE;
        p.env_decay        = 0.2f;
        p.filter_mode      = SUMMA_SFX_FILTER_BP;
        p.filter_cutoff    = 7500.0f;
        p.filter_resonance = 0.8f;
        p.delay_ms         = 45.0f;
        p.delay_feedback   = 0.3f;
        p.delay_mix        = 0.6f;
        level              = 0.6f;
        break;
    case DRUM_COWBELL:
        p.wave      = SUMMA_SFX_WAVE_FM_2OP;
        p.base_freq = 560.0f;
        p.fm_ratio  = 1.48f;
        p.fm_depth  = 1.8f;
        p.env_decay = 0.28f;
        level       = 0.8f;
        break;
    default:
        p.wave      = SUMMA_SFX_WAVE_SINE;
        p.base_freq = 260.0f;
        p.freq_ramp = -300.0f;
        p.min_freq  = 190.0f;
        p.env_decay = 0.22f;
        break;
    }
    return render(&p, 1u, false, level, sample_rate, out_frames);
}

float* qb_sfx_synth_note_alloc(const char* instrument, int midi_note, uint32_t sample_rate, uint32_t* out_frames) {
    return note_alloc(
        find_instrument(instrument), clamp_note(midi_note), (float)DEFAULT_LENGTH, sample_rate, out_frames);
}

float* qb_sfx_synth_drum_alloc(const char* drum_name, uint32_t sample_rate, uint32_t* out_frames) {
    return drum_alloc(find_drum(drum_name), sample_rate, out_frames);
}

/* ── Playing them ────────────────────────────────────────────────────────── */

/* The mixer holds few sounds, so it gets only as many notes as it has voices, and an evicted note has almost always
 * finished playing. The rest stay in memory, ready to be handed back without being made again. */
enum {
    MAX_NOTES       = 512,
    MAX_MIXER_NOTES = KM_AUDIO_MAX_VOICES
};

typedef struct {
    float*            pcm; /* null = empty */
    uint32_t          frames;
    KmSoundId         sound; /* 0 = not in the mixer */
    const Instrument* instrument;
    int               midi_note;
    int               centiseconds;
    uint64_t          last_used;
} CachedNote;

struct QbSfx {
    KmSoundId  drums[DRUM_COUNT];
    CachedNote notes[MAX_NOTES];
    size_t     bytes; /* the mixer's copies count too */
    uint64_t   made;
    uint64_t   clock;
};

static size_t size_of(const CachedNote* note) {
    return note->frames * sizeof(float);
}

static void leave_mixer(QbSfx* sfx, KmAudioMixer* mixer, CachedNote* note) {
    if (note->sound == 0u)
        return;
    km_audio_destroy_sound(mixer, note->sound);
    note->sound = 0u;
    sfx->bytes -= size_of(note);
}

static void forget(QbSfx* sfx, KmAudioMixer* mixer, CachedNote* note) {
    leave_mixer(sfx, mixer, note);
    sfx->bytes -= size_of(note);
    free(note->pcm);
    *note = (CachedNote){};
}

/* The note that has gone unused the longest, or null if there are fewer than `at_least`. */
static CachedNote* oldest(QbSfx* sfx, bool in_mixer, size_t at_least) {
    CachedNote* found = nullptr;
    size_t      count = 0u;
    for (size_t i = 0u; i < MAX_NOTES; ++i) {
        CachedNote* const note = &sfx->notes[i];
        if (!note->pcm || (in_mixer && note->sound == 0u))
            continue;
        count += 1u;
        if (!found || note->last_used < found->last_used)
            found = note;
    }
    return count >= at_least ? found : nullptr;
}

static void make_room(QbSfx* sfx, KmAudioMixer* mixer, size_t bytes) {
    while (sfx->bytes + bytes > QB_SFX_MAX_CACHE_BYTES) {
        CachedNote* const note = oldest(sfx, false, 1u);
        if (!note)
            return;
        forget(sfx, mixer, note);
    }
}

/* Finds a note, or makes it. Returns null if there is no memory for it. */
static CachedNote*
get_note(QbSfx* sfx, KmAudioMixer* mixer, const char* instrument, int midi_note, double duration_sec) {
    const Instrument* const kind         = find_instrument(instrument);
    const int               pitch        = clamp_note(midi_note);
    const int               centiseconds = clamp_centiseconds(duration_sec);
    for (size_t i = 0u; i < MAX_NOTES; ++i) {
        CachedNote* const note = &sfx->notes[i];
        if (note->pcm && note->instrument == kind && note->midi_note == pitch && note->centiseconds == centiseconds) {
            note->last_used = ++sfx->clock;
            return note;
        }
    }

    uint32_t     frames = 0u;
    float* const pcm    = note_alloc(kind, pitch, (float)centiseconds / 100.0f, mixer->sample_rate, &frames);
    if (!pcm)
        return nullptr;
    sfx->made += 1u;
    CachedNote* const full = oldest(sfx, false, MAX_NOTES);
    if (full)
        forget(sfx, mixer, full);
    make_room(sfx, mixer, frames * sizeof(float));
    CachedNote* slot = &sfx->notes[0];
    while (slot->pcm)
        ++slot;
    *slot = (CachedNote){
        .pcm          = pcm,
        .frames       = frames,
        .instrument   = kind,
        .midi_note    = pitch,
        .centiseconds = centiseconds,
        .last_used    = ++sfx->clock,
    };
    sfx->bytes += size_of(slot);
    return slot;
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
        uint32_t     frames = 0u;
        float* const pcm    = drum_alloc((Drum)i, mixer->sample_rate, &frames);
        sfx->drums[i]       = km_audio_create_pcm(mixer, pcm, frames, 1u, mixer->sample_rate);
        free(pcm);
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
    for (size_t i = 0u; i < MAX_NOTES; ++i)
        forget(sfx, mixer, &sfx->notes[i]);
    free(sfx);
}

void qb_sfx_prepare_note(QbSfx* sfx, KmAudioMixer* mixer, const char* instrument, int midi_note, double duration_sec) {
    if (sfx && mixer)
        (void)get_note(sfx, mixer, instrument, midi_note, duration_sec);
}

KmVoiceId qb_sfx_play_note(
    QbSfx* sfx, KmAudioMixer* mixer, const char* instrument, int midi_note, double duration_sec, float volume) {
    if (!sfx || !mixer)
        return 0u;
    CachedNote* const note = get_note(sfx, mixer, instrument, midi_note, duration_sec);
    if (!note)
        return 0u;
    if (note->sound == 0u) {
        CachedNote* const full = oldest(sfx, true, MAX_MIXER_NOTES);
        if (full)
            leave_mixer(sfx, mixer, full);
        /* `note` is the newest, and the limit holds many of the longest notes, so this never forgets it. */
        make_room(sfx, mixer, size_of(note));
        note->sound = km_audio_create_pcm(mixer, note->pcm, note->frames, 1u, mixer->sample_rate);
        if (note->sound == 0u)
            return 0u;
        sfx->bytes += size_of(note);
    }
    return km_audio_play_sound(mixer, note->sound, clamp_volume(volume), 0.0f, 1.0f, false);
}

KmVoiceId qb_sfx_play_drum(QbSfx* sfx, KmAudioMixer* mixer, const char* drum_name, float volume) {
    if (!sfx || !mixer)
        return 0u;
    return km_audio_play_sound(mixer, sfx->drums[find_drum(drum_name)], clamp_volume(volume), 0.0f, 1.0f, false);
}

size_t qb_sfx_cached_bytes(const QbSfx* sfx) {
    return sfx ? sfx->bytes : 0u;
}

uint64_t qb_sfx_notes_made(const QbSfx* sfx) {
    return sfx ? sfx->made : 0u;
}
