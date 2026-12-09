#import <AVFAudio/AVFAudio.h>

NS_ASSUME_NONNULL_BEGIN
@interface ACWatchSynth : NSObject
@property(nonatomic, readonly) AVAudioSourceNode *node;
- (instancetype)initWithFormat:(AVAudioFormat *)format;
- (void)note:(NSInteger)midi held:(BOOL)held touchTime:(double)touchTime;
/// A pad held by one finger: a sine that sustains beside other keys until liftKey.
- (void)press:(NSInteger)midi key:(NSInteger)key touchTime:(double)touchTime;
/// Bends the key's held sine to a new pitch, or strikes one if none is held.
- (void)glide:(NSInteger)midi key:(NSInteger)key touchTime:(double)touchTime;
/// Output level, 0–1, after the soft clip.
- (void)setVolume:(float)volume;
- (void)lift;
- (void)liftKey:(NSInteger)key;
- (void)resetAfterStoppingEngine;
- (NSArray<NSNumber *> *)renderDelays;
@end
NS_ASSUME_NONNULL_END
