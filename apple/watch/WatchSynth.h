#import <AVFAudio/AVFAudio.h>

NS_ASSUME_NONNULL_BEGIN
@interface ACWatchSynth : NSObject
@property(nonatomic, readonly) AVAudioSourceNode *node;
- (instancetype)initWithFormat:(AVAudioFormat *)format;
- (void)note:(NSInteger)midi held:(BOOL)held touchTime:(double)touchTime;
/// A pad held by one finger: a voice that sustains beside other keys until liftKey.
- (void)press:(NSInteger)midi key:(NSInteger)key touchTime:(double)touchTime;
/// What the pads play from their next note: -1 is the sine, 0–127 a General MIDI program.
- (void)setProgram:(NSInteger)program;
- (void)lift;
- (void)liftKey:(NSInteger)key;
- (void)resetAfterStoppingEngine;
- (NSArray<NSNumber *> *)renderDelays;
@end
NS_ASSUME_NONNULL_END
