#import <AVFAudio/AVFAudio.h>

NS_ASSUME_NONNULL_BEGIN
typedef NS_ENUM(NSInteger, ACDrumWave) { ACDrumSine, ACDrumTriangle, ACDrumSquare, ACDrumNoise };

@interface ACWatchSynth : NSObject
@property(nonatomic, readonly) AVAudioSourceNode *node;
- (instancetype)initWithFormat:(AVAudioFormat *)format;
- (void)note:(NSInteger)midi held:(BOOL)held touchTime:(double)touchTime;
/// A pad held by one finger: a voice that sustains beside other keys until liftKey.
- (void)press:(NSInteger)midi key:(NSInteger)key touchTime:(double)touchTime;
/// What the pads play from their next note: -1 is the sine, 0–127 a General MIDI program.
- (void)setProgram:(NSInteger)program;
/// One TrackDrum layer, as AC OS's sound.synth plays it: `tone` is the
/// pitch in Hz, or the noise's low-pass corner; linear attack, then a linear
/// decay over the last `decay` of `duration` seconds.
- (void)hit:(ACDrumWave)wave tone:(double)tone duration:(double)duration volume:(double)volume
     attack:(double)attack decay:(double)decay;
/// The head rubbed: one continuous friction voice, re-stated while a finger
/// slides (fedac/native/src/scratch_voice.h). `stillRub` lets it fall away.
- (void)rubLevel:(double)level cutoff:(double)cutoff resonance:(double)resonance
       roughness:(double)roughness release:(double)release;
- (void)stillRub;
- (void)lift;
- (void)liftKey:(NSInteger)key;
- (void)resetAfterStoppingEngine;
- (NSArray<NSNumber *> *)renderDelays;
@end
NS_ASSUME_NONNULL_END
