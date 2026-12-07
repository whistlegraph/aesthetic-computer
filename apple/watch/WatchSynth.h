#import <AVFAudio/AVFAudio.h>

NS_ASSUME_NONNULL_BEGIN
@interface ACWatchSynth : NSObject
@property(nonatomic, readonly) AVAudioSourceNode *node;
- (instancetype)initWithFormat:(AVAudioFormat *)format;
- (void)note:(NSInteger)midi held:(BOOL)held touchTime:(double)touchTime;
- (void)lift;
- (void)resetAfterStoppingEngine;
- (NSArray<NSNumber *> *)renderDelays;
@end
NS_ASSUME_NONNULL_END
