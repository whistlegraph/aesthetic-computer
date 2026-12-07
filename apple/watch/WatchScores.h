#import <Foundation/Foundation.h>

/// Evaluate one of the two bundled score readers. Input is passed as a JS string.
NSData * _Nullable ACReadScore(NSString * _Nonnull reader, NSString * _Nonnull input, NSError * _Nullable * _Nullable error);

#import "WatchSynth.h"
