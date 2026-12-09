#import "WatchSynth.h"
#import <mach/mach_time.h>
#import <stdatomic.h>
#import <math.h>

enum { voices = 6, commands = 64, readings = 64, tableSize = 2048 };
// Key 0 is the solo line (songs, taps): its notes cut every voice. Any other
// key is one notepat pad, so pads ring together and each lifts on its own.
// A held voice sustains until its key lifts; a song voice is a triangle. A
// glide note bends its key's held voice to the new pitch instead of striking.
typedef struct { int note, key; bool held, song, glide; double touch; } Command;
typedef struct {
    float phase, step, target, level, coefficient;
    unsigned age;
    int key, note;
    bool attack, held, song, released;
} Voice;
typedef struct {
    Command queue[commands];
    _Atomic unsigned write, read;
    Voice voice[voices];
    float pitch[128], sine[tableSize], attackStep, pluck, decay, release, crossfade, glide;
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
} Synth;

static void enqueue(Synth *s, Command command) {
    unsigned w = atomic_load_explicit(&s->write, memory_order_relaxed);
    if (w - atomic_load_explicit(&s->read, memory_order_acquire) >= commands) return;
    s->queue[w % commands] = command;
    atomic_store_explicit(&s->write, w + 1, memory_order_release);
}

static void apply(Synth *s, Command command) {
    if (command.note < 0) {
        for (int i = 0; i < voices; i++) {
            Voice *v = &s->voice[i];
            if (v->held && v->key == command.key && !v->released) {
                v->released = true;
                v->coefficient = s->release;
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
    if (command.glide) {
        for (int i = 0; i < voices; i++) {
            Voice *v = &s->voice[i];
            if (v->held && v->key == command.key && !v->released) {
                v->target = s->pitch[command.note];
                v->note = command.note;
                return;
            }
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
    *taken = (Voice){ .step = step, .target = step, .attack = true, .key = command.key, .note = command.note,
                      .held = command.held, .song = command.song, .coefficient = s->release };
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
enum { kneeDb = 8 };
static const float thresholdDb = -12, ratio = 18.0f / 8.0f;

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

// Menuband's peak limiter (AUPeakLimiter): a 50 ms decay under a -1 dBFS
// ceiling. It hears each sample 2 ms before playing it, so the gain is down
// before a note front or a chord's crest arrives instead of clipping it after;
// the clamp only catches what is left.
static float limit(Synth *s, float x) {
    const float ceiling = 0.891f;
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
    return fmaxf(-0.98f, fminf(0.98f, due * s->limit));
}

static void render(Synth *s, float *out, unsigned frames) {
    unsigned r = atomic_load_explicit(&s->read, memory_order_relaxed);
    unsigned w = atomic_load_explicit(&s->write, memory_order_acquire);
    while (r != w) apply(s, s->queue[r++ % commands]);
    atomic_store_explicit(&s->read, r, memory_order_release);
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
            float wave = v->song ? 1 - 4 * fabsf(v->phase - 0.5f)
                                 : s->sine[(unsigned)(v->phase * (float)tableSize) % tableSize];
            float sample = 0.34f * wave * v->level;
            v->step += (v->target - v->step) * s->glide;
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
        out[i] = limit(s, compress(s, mix));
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
    s->glide = 1 - exp(-1 / (rate * 0.03));  // ~0.1 s to land, as notepat's slide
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
- (void)glide:(NSInteger)midi key:(NSInteger)key touchTime:(double)touchTime {
    if (midi >= 0 && midi < 128 && key > 0)
        enqueue(&_state, (Command){ .note = (int)midi, .key = (int)key, .held = true, .glide = true, .touch = touchTime });
}
- (void)lift { enqueue(&_state, (Command){ .note = -1 }); }
- (void)liftKey:(NSInteger)key { enqueue(&_state, (Command){ .note = -1, .key = (int)key }); }
- (void)resetAfterStoppingEngine {
    Synth *s = &_state;
    memset(s->voice, 0, sizeof(s->voice));
    for (int j = 0; j < 3; j++) memset(s->room[j], 0, sizeof(float) * s->delay[j]);
    s->headroom = 1, s->squeeze = 0, s->limit = 1, s->hold = 0, s->holdLeft = 0;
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
