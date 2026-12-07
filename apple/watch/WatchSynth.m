#import "WatchSynth.h"
#import <mach/mach_time.h>
#import <stdatomic.h>
#import <math.h>

enum { voices = 6, commands = 64, readings = 64, tableSize = 2048 };
typedef struct { int note; bool held; double touch; } Command;
typedef struct {
    float phase, step, level, coefficient;
    unsigned age;
    bool attack, song, released;
} Voice;
typedef struct {
    Command queue[commands];
    _Atomic unsigned write, read;
    Voice voice[voices];
    float pitch[128], sine[tableSize], attackStep, pluck, decay, release, crossfade;
    unsigned minGate;
    float *room[3];
    unsigned delay[3], position[3];
    double secondsPerTick;
    _Atomic unsigned timingCount, timing[readings];
} Synth;

static void enqueue(Synth *s, Command command) {
    unsigned w = atomic_load_explicit(&s->write, memory_order_relaxed);
    if (w - atomic_load_explicit(&s->read, memory_order_acquire) >= commands) return;
    s->queue[w % commands] = command;
    atomic_store_explicit(&s->write, w + 1, memory_order_release);
}

static void apply(Synth *s, Command command) {
    Voice *quietest = &s->voice[0];
    for (int i = 0; i < voices; i++) {
        Voice *v = &s->voice[i];
        if (command.note < 0) {
            if (v->song && !v->released) v->released = true;
        } else {
            v->released = true;
            v->coefficient = s->crossfade;
        }
        if (v->level < quietest->level) quietest = v;
    }
    if (command.note < 0) return;
    *quietest = (Voice){ .step = s->pitch[command.note], .attack = true,
                         .song = command.held, .coefficient = s->release };
    if (command.touch > 0) {
        double seconds = mach_absolute_time() * s->secondsPerTick - command.touch;
        if (seconds >= 0 && seconds < 2) {
            unsigned n = atomic_load_explicit(&s->timingCount, memory_order_relaxed);
            atomic_store(&s->timing[n % readings], (unsigned)lrint(seconds * 1000000));
            atomic_store(&s->timingCount, n + 1);
        }
    }
}

static void render(Synth *s, float *out, unsigned frames) {
    unsigned r = atomic_load_explicit(&s->read, memory_order_relaxed);
    unsigned w = atomic_load_explicit(&s->write, memory_order_acquire);
    while (r != w) apply(s, s->queue[r++ % commands]);
    atomic_store_explicit(&s->read, r, memory_order_release);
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
            } else if (v->song) {
                v->level = 0.68f + (v->level - 0.68f) * s->decay;
            } else { v->level *= s->pluck; }
            if (v->level < 0.0001f) { v->level = 0; continue; }
            float wave = v->song ? 1 - 4 * fabsf(v->phase - 0.5f)
                                 : s->sine[(unsigned)(v->phase * (float)tableSize) % tableSize];
            float sample = 0.34f * wave * v->level;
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
        out[i] = fmaxf(-1, fminf(1, dry + wet * 0.046f));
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
- (void)dealloc { for (int j = 0; j < 3; j++) free(_state.room[j]); }
- (void)note:(NSInteger)midi held:(BOOL)held touchTime:(double)touchTime {
    if (midi >= 0 && midi < 128) enqueue(&_state, (Command){(int)midi, held, touchTime});
}
- (void)lift { enqueue(&_state, (Command){.note = -1}); }
- (void)resetAfterStoppingEngine {
    Synth *s = &_state;
    memset(s->voice, 0, sizeof(s->voice));
    for (int j = 0; j < 3; j++) memset(s->room[j], 0, sizeof(float) * s->delay[j]);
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
