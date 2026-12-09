#import "WatchSynth.h"
#import <mach/mach_time.h>
#import <stdatomic.h>
#import <math.h>
#include "../../fedac/native/src/gm_synth.h"  // AC OS's General MIDI voices, as Menuband plays them
#include "../../fedac/native/src/scratch_voice.h"  // the drum head rubbed, as AC OS and Menuband rub it

enum { voices = 6, commands = 64, readings = 64, tableSize = 2048 };
// Key 0 is the solo line (songs, taps): its notes cut every voice. Any other
// key is one notepat pad, so pads ring together and each lifts on its own.
// A held voice sustains until its key lifts; a song voice is a triangle. A
// pad plays the chosen instrument: AC's sine, or a General MIDI program.
typedef struct { int note, key; bool held, song; double touch; } Command;
typedef struct {
    float phase, step, level, coefficient, gain;
    unsigned age;
    int key, note, program;  // program -1 is the sine
    bool attack, held, song, released;
} Voice;
// TrackDrum's one-shot voices, as AC OS's audio.c plays a `sound.synth` hit:
// a sine, triangle, square or low-passed noise, ramped in over `attack` and
// out over the last `decay` of `duration`, all linear.
enum { drums = 96, drumCommands = 512 };
typedef enum { DrumHit, DrumRub, DrumStill } DrumKind;
typedef struct {
    DrumKind kind;
    int wave;  // ACDrumWave
    float tone, duration, volume, attack, decay;
    ScratchParams rub;
} DrumCommand;
typedef struct {
    int wave;
    float phase, step, volume;
    unsigned elapsed, length, attack, decay;
    float b0, b1, b2, a1, a2, x1, x2, y1, y2;  // the noise's low-pass
} Drum;

typedef struct {
    Command queue[commands];
    _Atomic unsigned write, read;
    Voice voice[voices];
    float pitch[128], sine[tableSize], attackStep, pluck, decay, release, crossfade;
    GMVoice *core;  // one per voice, apart from it: each is about 80 KB
    double rate;
    float gmRelease;
    _Atomic int program;
    _Atomic float programGain;  // brings the program to the sine's loudness
    uint32_t seed;
    unsigned minGate;
    float *room[3];
    unsigned delay[3], position[3];
    double secondsPerTick;
    _Atomic unsigned timingCount, timing[readings];
    // The master chain, after Menuband's (slab/menuband): predictive
    // headroom, then a glue compressor, then a peak limiter.
    float preGain, headroom, duck, recover;
    float squeeze, squeezeAttack, squeezeRelease, makeup;  // compressor, dB
    float limit, limitAttack, limitRelease;
    float *ahead, hold;  // the limiter's 2 ms lookahead, and its loudest level in it
    unsigned aheadLength, aheadPosition, holdLeft;
    // The drum bus: no headroom or compressor, so overlapping hits simply add
    // and a later hit never pulls an earlier one's tail down (AC OS's drum
    // bus); it meets the notes at the limiter.
    DrumCommand drumQueue[drumCommands];
    _Atomic unsigned drumWrite, drumRead;
    Drum drum[drums];
    ScratchVoice rub;
    uint32_t noiseSeed;
    float drumGain;
} Synth;

static void enqueue(Synth *s, Command command) {
    unsigned w = atomic_load_explicit(&s->write, memory_order_relaxed);
    if (w - atomic_load_explicit(&s->read, memory_order_acquire) >= commands) return;
    s->queue[w % commands] = command;
    atomic_store_explicit(&s->write, w + 1, memory_order_release);
}

static void enqueueDrum(Synth *s, DrumCommand command) {
    unsigned w = atomic_load_explicit(&s->drumWrite, memory_order_relaxed);
    if (w - atomic_load_explicit(&s->drumRead, memory_order_acquire) >= drumCommands) return;
    s->drumQueue[w % drumCommands] = command;
    atomic_store_explicit(&s->drumWrite, w + 1, memory_order_release);
}

static void startDrum(Synth *s, DrumCommand command) {
    // An idle voice, or else the one furthest through its life.
    Drum *taken = &s->drum[0];
    float furthest = -1;
    for (int i = 0; i < drums; i++) {
        Drum *d = &s->drum[i];
        if (d->length == 0) { taken = d; break; }
        float through = (float)d->elapsed / d->length;
        if (through > furthest) { taken = d; furthest = through; }
    }
    float rate = (float)s->rate;
    *taken = (Drum){ .wave = command.wave, .step = command.tone / rate, .volume = command.volume,
                     .length = (unsigned)fmaxf(1, command.duration * rate),
                     .attack = (unsigned)(command.attack * rate), .decay = (unsigned)(command.decay * rate) };
    if (command.wave == ACDrumNoise) {  // audio.c's setup_noise_filter: a Q 1 biquad low-pass at the tone
        double w0 = 2 * M_PI * fmin(fmax(command.tone, 20), s->rate / 2) / s->rate;
        double alpha = sin(w0) / 2, a0 = 1 + alpha;
        taken->b0 = taken->b2 = (float)((1 - cos(w0)) / 2 / a0);
        taken->b1 = (float)((1 - cos(w0)) / a0);
        taken->a1 = (float)(-2 * cos(w0) / a0);
        taken->a2 = (float)((1 - alpha) / a0);
    }
}

// The watch speaker plays almost nothing under 400 Hz, where the kick, the
// tom and the head's lower modes live; left alone, every ring sounds like the
// one contact tick they share. So a pitched layer down there also sounds an
// octave copy (or two, or three) up where the speaker reaches, the way small
// speakers fake bass: the ear fills in the fundamental.
static const float speakerFloor = 400;

static void applyDrum(Synth *s, DrumCommand command) {
    if (command.kind == DrumRub) { scratch_voice_set(&s->rub, &command.rub); return; }
    if (command.kind == DrumStill) { scratch_voice_stop(&s->rub); return; }
    startDrum(s, command);
    if (command.wave == ACDrumNoise || command.tone >= speakerFloor) return;
    DrumCommand octave = command;
    while (octave.tone < speakerFloor && octave.tone < command.tone * 8) octave.tone *= 2;
    octave.volume *= 0.8f;
    startDrum(s, octave);
}

static float renderDrums(Synth *s) {
    float sum = 0;
    for (int i = 0; i < drums; i++) {
        Drum *d = &s->drum[i];
        if (d->length == 0) continue;
        float env = d->attack > 0 && d->elapsed < d->attack ? (float)d->elapsed / d->attack : 1;
        unsigned fall = d->length > d->decay ? d->length - d->decay : 0;
        if (d->decay > 0 && d->elapsed > fall) env *= 1 - fminf(1, (float)(d->elapsed - fall) / d->decay);
        float x;
        switch (d->wave) {
        case ACDrumSine: x = s->sine[(unsigned)(d->phase * (float)tableSize) % tableSize]; break;
        case ACDrumSquare: x = d->phase < 0.5f ? 1 : -1; break;
        case ACDrumTriangle: {
            float t = d->phase + 0.25f;
            if (t >= 1) t -= 1;
            x = 4 * fabsf(t - 0.5f) - 1;
            break;
        }
        default: {
            s->noiseSeed ^= s->noiseSeed << 13, s->noiseSeed ^= s->noiseSeed >> 17, s->noiseSeed ^= s->noiseSeed << 5;
            float white = (float)s->noiseSeed / (float)UINT32_MAX * 2 - 1;
            x = d->b0 * white + d->b1 * d->x1 + d->b2 * d->x2 - d->a1 * d->y1 - d->a2 * d->y2;
            d->x2 = d->x1, d->x1 = white, d->y2 = d->y1, d->y1 = x;
        }
        }
        sum += x * env * d->volume;
        d->phase += d->step;
        d->phase -= floorf(d->phase);
        if (++d->elapsed >= d->length) d->length = 0;
    }
    sum *= s->drumGain;
    if (scratch_voice_active(&s->rub)) {
        double l = 0, r = 0;
        scratch_voice_render(&s->rub, s->rate, &l, &r);
        sum += 3 * (float)((l + r) * M_SQRT1_2);  // centred, so back to the mono sample
    }
    // As loud as the speaker goes: the bus driven hard into a soft clip, so
    // every ring and the rub land near full scale and the kick's clipped
    // edges add the harmonics a small speaker can play.
    return tanhf(3 * sum);
}

static void apply(Synth *s, Command command) {
    if (command.note < 0) {
        for (int i = 0; i < voices; i++) {
            Voice *v = &s->voice[i];
            if (v->held && v->key == command.key && !v->released) {
                v->released = true;
                v->coefficient = v->program >= 0 ? s->gmRelease : s->release;
            }
        }
        return;
    }
    if (command.touch > 0) {
        double seconds = mach_absolute_time() * s->secondsPerTick - command.touch;
        if (seconds >= 0 && seconds < 2) {
            unsigned n = atomic_load_explicit(&s->timingCount, memory_order_relaxed);
            atomic_store(&s->timing[n % readings], (unsigned)lrint(seconds * 1000000));
            atomic_store(&s->timingCount, n + 1);
        }
    }
    // Take an idle voice first, then the quietest; never one still attacking.
    Voice *taken = &s->voice[0];
    float takenRank = INFINITY;
    for (int i = 0; i < voices; i++) {
        Voice *v = &s->voice[i];
        if (command.key == 0 || v->key == command.key) {
            v->released = true;
            v->coefficient = s->crossfade;
        }
        float rank = v->attack ? 3 : v->level == 0 ? 0 : v->level + (v->released ? 0 : 1);
        if (rank < takenRank) { taken = v; takenRank = rank; }
    }
    float step = s->pitch[command.note];
    int program = command.song ? -1 : atomic_load_explicit(&s->program, memory_order_relaxed);
    GMVoice *core = &s->core[taken - s->voice];
    if (program >= 0 && gm_voice_init(core, program, step * s->rate, s->rate, ++s->seed) != 0) program = -1;
    *taken = (Voice){ .step = step, .attack = true, .key = command.key, .note = command.note,
                      .program = program, .gain = atomic_load_explicit(&s->programGain, memory_order_relaxed),
                      .held = command.held, .song = command.song,
                      .coefficient = program >= 0 ? s->gmRelease : s->release };
}

// Menuband's MelodicHeadroom: voices on one pitch add coherently, different
// pitches share a power budget, and the gain only reserves headroom (-1.5 dB
// for a four-note chord) since the compressor controls the measured level.
// A held voice counts as one; a fading voice as what is left of it.
static float headroomTarget(const Synth *s) {
    float amount[voices], power = 0;
    for (int i = 0; i < voices; i++) {
        const Voice *v = &s->voice[i];
        bool sounding = v->attack || v->level > 0;
        amount[i] = !sounding ? 0 : v->held && !v->released ? 1 : fminf(1, v->level / 0.68f);
    }
    for (int i = 0; i < voices; i++)
        for (int j = 0; j < voices; j++)
            if (amount[i] > 0 && amount[j] > 0 && s->voice[i].note == s->voice[j].note)
                power += amount[i] * amount[j];
    return power > 1 ? fmaxf(0.5f, powf(power, -0.125f)) : 1;
}

// Menuband's glue compressor (AUDynamicsProcessor): 8 dB soft knee and its
// 18-over-8 ratio, 8 ms attack so note fronts punch through, 180 ms release so
// held chords do not pump. The threshold sits at -12 dB and makeup lifts one
// held note to about -4 dBFS, since the watch speaker has no system boost.
static const float kneeDb = 8, thresholdDb = -12, ratio = 18.0f / 8.0f;

static float compress(Synth *s, float x) {
    float level = fabsf(x);
    float over = (level > 1e-6f ? 20 * log10f(level) : -120) - thresholdDb;
    float reduction = 0;  // dB, at most 0
    if (2 * over >= kneeDb) reduction = (1 / ratio - 1) * over;
    else if (2 * over > -kneeDb) {
        float into = over + kneeDb / 2.0f;
        reduction = (1 / ratio - 1) * into * into / (2 * kneeDb);
    }
    float coefficient = reduction < s->squeeze ? s->squeezeAttack : s->squeezeRelease;
    s->squeeze = reduction + (s->squeeze - reduction) * coefficient;
    return x * expf((s->squeeze + s->makeup) * 0.11512925f);  // dB to gain
}

// Menuband's peak limiter (AUPeakLimiter): a 50 ms decay under a -0.3 dBFS
// ceiling. It hears each sample 2 ms before playing it, so the gain is down
// before a note front or a chord's crest arrives instead of clipping it after;
// the clamp only catches what is left.
static float limit(Synth *s, float x) {
    const float ceiling = 0.966f;  // -0.3 dBFS
    // Hold the loudest level for the whole lookahead, so the gain has time to reach it.
    float level = fabsf(x);
    if (level >= s->hold) s->hold = level, s->holdLeft = s->aheadLength;
    else if (s->holdLeft > 0) s->holdLeft--;
    else s->hold = level;
    float need = s->hold > ceiling ? ceiling / s->hold : 1;
    float coefficient = need < s->limit ? s->limitAttack : s->limitRelease;
    s->limit = need + (s->limit - need) * coefficient;
    float due = s->ahead[s->aheadPosition];
    s->ahead[s->aheadPosition] = x;
    s->aheadPosition = s->aheadPosition + 1 == s->aheadLength ? 0 : s->aheadPosition + 1;
    return fmaxf(-0.99f, fminf(0.99f, due * s->limit));
}

// The keys are driven into tanh after the compressor, as the drums are, so a
// note plays as loud as the speaker goes. Offline, in the speaker's band (400
// Hz up), a held C4 rose 5 to 9 dB (piano -14.6 to -7.4 dBFS, flute -14.9 to
// -6.0, bass -16.4 to -8.1); a drive past 4 adds about a decibel, mostly fuzz.
static const float keyDrive = 4;

static void render(Synth *s, float *out, unsigned frames) {
    unsigned r = atomic_load_explicit(&s->read, memory_order_relaxed);
    unsigned w = atomic_load_explicit(&s->write, memory_order_acquire);
    while (r != w) apply(s, s->queue[r++ % commands]);
    atomic_store_explicit(&s->read, r, memory_order_release);
    unsigned dr = atomic_load_explicit(&s->drumRead, memory_order_relaxed);
    unsigned dw = atomic_load_explicit(&s->drumWrite, memory_order_acquire);
    while (dr != dw) applyDrum(s, s->drumQueue[dr++ % drumCommands]);
    atomic_store_explicit(&s->drumRead, dr, memory_order_release);
    float headroom = headroomTarget(s);
    for (unsigned i = 0; i < frames; i++) {
        float dry = 0, send = 0;
        for (unsigned j = 0; j < voices; j++) {
            Voice *v = &s->voice[j];
            if (!v->attack && v->level == 0) continue;
            v->age++;
            if (v->released && v->age > s->minGate) {
                v->attack = false;
                v->level *= v->coefficient;
            } else if (v->attack) {
                v->level = fminf(1, v->level + s->attackStep);
                v->attack = v->level < 1;
            } else if (v->held) {
                v->level = 0.68f + (v->level - 0.68f) * s->decay;
            } else { v->level *= s->pluck; }
            if (v->level < 0.0001f) { v->level = 0; continue; }
            float sample;
            if (v->program >= 0) {
                // The GM voice shapes itself by the envelope (breath, bow,
                // brightness), so it gets the held level as full and returns
                // the sound already enveloped.
                double env = fmin(1, v->level / 0.68f);
                double gm = gm_voice_render(&s->core[j], s->rate, env, v->step * s->rate);
                if (!isfinite(gm)) { v->level = 0, v->attack = false; continue; }
                sample = 0.34f * 0.68f * v->gain * (float)gm;
            } else {
                float wave = v->song ? 1 - 4 * fabsf(v->phase - 0.5f)
                                     : s->sine[(unsigned)(v->phase * (float)tableSize) % tableSize];
                sample = 0.34f * wave * v->level;
            }
            v->phase += v->step;
            v->phase -= floorf(v->phase);
            dry += sample;
            if (v->song) send += sample;
        }
        float wet = 0;
        for (unsigned j = 0; j < 3; j++) {
            unsigned p = s->position[j];
            float echo = s->room[j][p];
            float next = send + echo * 0.36f;
            s->room[j][p] = fabsf(next) > 0.00001f ? next : 0;
            s->position[j] = p + 1 == s->delay[j] ? 0 : p + 1;
            wet += echo;
        }
        // Ducks fast as a voice starts; recovers over 250 ms, as Menuband's.
        s->headroom += (headroom - s->headroom) * (headroom < s->headroom ? s->duck : s->recover);
        float mix = (dry + wet * 0.046f) * s->preGain * s->headroom;
        out[i] = limit(s, tanhf(keyDrive * compress(s, mix)) + renderDrums(s));
    }
}

@implementation ACWatchSynth {
    Synth _state;
}
- (instancetype)initWithFormat:(AVAudioFormat *)format {
    if (!(self = [super init])) return nil;
    Synth *s = &_state;
    double rate = format.sampleRate;
    mach_timebase_info_data_t base;
    mach_timebase_info(&base);
    s->secondsPerTick = (double)base.numer / base.denom * 1e-9;
    for (int i = 0; i < 128; i++) s->pitch[i] = 440 * exp2((i - 69) / 12.0) / rate;
    for (int i = 0; i < tableSize; i++) s->sine[i] = sin(2 * M_PI * i / (double)tableSize);
    s->attackStep = 1 / (rate * 0.0015);
    s->minGate = (unsigned)(rate * 0.006);
    s->decay = exp(-1 / (rate * 0.045));
    s->pluck = exp(-1 / (rate * 0.075));
    s->release = exp(-1 / (rate * 0.017));
    s->crossfade = exp(-1 / (rate * 0.002));
    s->gmRelease = exp(-1 / (rate * 0.06));  // a plucked or blown note rings off, not cut
    s->rate = rate;
    atomic_store(&s->program, -1);
    atomic_store(&s->programGain, 1);
    gm_synth_init();
    s->core = calloc(voices, sizeof(GMVoice));
    if (!s->core) return nil;
    scratch_voice_init(&s->rub);
    s->noiseSeed = 0x9e3779b9u;
    s->drumGain = 0.34f * 0.90f * 2;  // AC OS's DRUM_BUS_GAIN, doubled for the watch speaker
    s->preGain = 0.5f / (0.34f * 0.68f);  // one held voice peaks at -6 dBFS into the chain
    s->headroom = 1;
    s->duck = 1 - exp(-1 / (rate * 0.001));
    s->recover = 1 - exp(-1 / (rate * 0.25));
    s->squeezeAttack = exp(-1 / (rate * 0.008));
    s->squeezeRelease = exp(-1 / (rate * 0.18));
    s->makeup = 5.3f;
    s->limit = 1;
    s->limitAttack = exp(-1 / (rate * 0.0005));  // settled well inside the lookahead
    s->aheadLength = (unsigned)(rate * 0.002);
    s->ahead = calloc(s->aheadLength, sizeof(float));
    if (!s->ahead) return nil;
    s->limitRelease = exp(-1 / (rate * 0.05));
    const double roomTimes[] = {0.019, 0.0297, 0.0411};
    for (int j = 0; j < 3; j++) {
        s->delay[j] = (unsigned)(rate * roomTimes[j]);
        s->room[j] = calloc(s->delay[j], sizeof(float));
        if (!s->room[j]) return nil;
    }
    _node = [[AVAudioSourceNode alloc] initWithFormat:format renderBlock:^OSStatus(
        BOOL *silence, const AudioTimeStamp *time, AVAudioFrameCount count, AudioBufferList *buffers) {
        render(s, buffers->mBuffers[0].mData, count);
        *silence = NO;
        return noErr;
    }];
    return self;
}
- (void)dealloc {
    for (int j = 0; j < 3; j++) free(_state.room[j]);
    free(_state.core);
    free(_state.ahead);
}
- (void)note:(NSInteger)midi held:(BOOL)held touchTime:(double)touchTime {
    if (midi >= 0 && midi < 128)
        enqueue(&_state, (Command){ .note = (int)midi, .held = held, .song = held, .touch = touchTime });
}
- (void)press:(NSInteger)midi key:(NSInteger)key touchTime:(double)touchTime {
    if (midi >= 0 && midi < 128 && key > 0)
        enqueue(&_state, (Command){ .note = (int)midi, .key = (int)key, .held = true, .touch = touchTime });
}
// A program's gain: bring the body of its C4 to a full sine's loudness. The
// body is the third loudest of the first twelve 50 ms stretches, so a pluck
// is heard by its strike and a flute by its breath after the chiff (the AC OS
// pipes sustain near -49 dB under a -22 dB puff). Within +36 and -18 dB; the
// limiter takes what the boost puts over. Runs on the caller's thread.
static float loudnessGain(int program, double rate) {
    GMVoice *v = calloc(1, sizeof(GMVoice));
    if (!v || gm_voice_init(v, program, 261.63, rate, 7) != 0) { free(v); return 1; }
    enum { stretches = 12 };
    double power[stretches];
    unsigned frames = (unsigned)(rate * 0.05);
    for (int w = 0; w < stretches; w++) {
        double sum = 0;
        for (unsigned i = 0; i < frames; i++) {
            double x = gm_voice_render(v, rate, fmin(1, (w * frames + i) / (rate * 0.0015)), 261.63);
            if (isfinite(x)) sum += x * x;
        }
        power[w] = sum / frames;
    }
    free(v);
    for (int i = 0; i < 3; i++)  // the three loudest to the front
        for (int j = i + 1; j < stretches; j++)
            if (power[j] > power[i]) { double t = power[i]; power[i] = power[j]; power[j] = t; }
    double rms = sqrt(power[2]);
    return rms > 0 ? (float)fmin(64, fmax(0.125, M_SQRT1_2 / rms)) : 1;
}
- (void)setProgram:(NSInteger)program {
    Synth *s = &_state;
    int chosen = program >= 0 && program < 128 && gm_program_implemented((int)program) ? (int)program : -1;
    atomic_store(&s->programGain, chosen >= 0 ? loudnessGain(chosen, s->rate) : 1);
    atomic_store(&s->program, chosen);
}
- (void)hit:(ACDrumWave)wave tone:(double)tone duration:(double)duration volume:(double)volume
     attack:(double)attack decay:(double)decay {
    if (!(volume > 0.001) || !(tone > 0) || !(duration > 0)) return;
    enqueueDrum(&_state, (DrumCommand){ .kind = DrumHit, .wave = (int)wave, .tone = (float)tone,
        .duration = (float)duration, .volume = (float)volume, .attack = (float)attack, .decay = (float)decay });
}
- (void)rubLevel:(double)level cutoff:(double)cutoff resonance:(double)resonance
       roughness:(double)roughness release:(double)release {
    enqueueDrum(&_state, (DrumCommand){ .kind = DrumRub, .rub = { .target = level, .cutoff = cutoff,
        .resonance = resonance, .roughness = roughness, .release = release } });
}
- (void)stillRub { enqueueDrum(&_state, (DrumCommand){ .kind = DrumStill }); }
- (void)lift { enqueue(&_state, (Command){ .note = -1 }); }
- (void)liftKey:(NSInteger)key { enqueue(&_state, (Command){ .note = -1, .key = (int)key }); }
- (void)resetAfterStoppingEngine {
    Synth *s = &_state;
    memset(s->voice, 0, sizeof(s->voice));
    for (int j = 0; j < 3; j++) memset(s->room[j], 0, sizeof(float) * s->delay[j]);
    s->headroom = 1, s->squeeze = 0, s->limit = 1, s->hold = 0, s->holdLeft = 0;
    memset(s->drum, 0, sizeof(s->drum));
    scratch_voice_init(&s->rub);
    atomic_store(&s->drumRead, atomic_load(&s->drumWrite));
    memset(s->ahead, 0, sizeof(float) * s->aheadLength);
    atomic_store(&s->read, atomic_load(&s->write));
}
- (NSArray<NSNumber *> *)renderDelays {
    unsigned n = atomic_load(&_state.timingCount), count = MIN(n, readings);
    NSMutableArray *ms = [NSMutableArray arrayWithCapacity:count];
    for (unsigned i = 0; i < count; i++)
        [ms addObject:@(atomic_load(&_state.timing[(n - i - 1) % readings]) / 1000.0)];
    return ms;
}
@end
