// Synthetic ScreenCaptureKit samples. No display, microphone or TCC access.
import ScreenCaptureKit
import Foundation

@available(macOS 14.0, *)
@main struct FrameLiveTest {
    static func sample(_ stamp: UInt64, status: SCFrameStatus = .complete, width: Int = 64) -> CMSampleBuffer {
        var buffer: CVPixelBuffer?
        precondition(CVPixelBufferCreate(nil, width, 32, kCVPixelFormatType_32BGRA,
                                       nil, &buffer) == kCVReturnSuccess)
        var format: CMVideoFormatDescription?
        precondition(CMVideoFormatDescriptionCreateForImageBuffer(allocator: nil, imageBuffer: buffer!,
                     formatDescriptionOut: &format) == noErr)
        var timing = CMSampleTimingInfo(duration: .invalid, presentationTimeStamp: .zero, decodeTimeStamp: .invalid)
        var sample: CMSampleBuffer?
        precondition(CMSampleBufferCreateReadyWithImageBuffer(allocator: nil, imageBuffer: buffer!,
                     formatDescription: format!, sampleTiming: &timing, sampleBufferOut: &sample) == noErr)
        let attachments = CMSampleBufferGetSampleAttachmentsArray(sample!, createIfNecessary: true)!
        let info = unsafeBitCast(CFArrayGetValueAtIndex(attachments, 0), to: NSMutableDictionary.self)
        info[SCStreamFrameInfo.status.rawValue] = status.rawValue
        info[SCStreamFrameInfo.displayTime.rawValue] = stamp
        return sample!
    }

    static func main() {
        let target = FrameNativeTarget(windowID: 5, pid: 12, bounds: CGRect(x: 50, y: 20, width: 64, height: 32))
        let live = FrameLive(session: "fixture", observation: "first", target: target)
        live.accept(sample(1, status: .idle))
        precondition(live.read(after: 0, wait: 0) == nil)
        live.accept(sample(2))
        live.accept(sample(4))
        live.accept(sample(3))
        let latest = live.read(after: 0, wait: 0)
        precondition(latest?.1 == 4 && latest?.0.width == 64)
        precondition(live.read(after: 4, wait: 0.01) == nil)
        live.accept(sample(5, width: 80))
        precondition(live.read(after: 4, wait: 0) == nil && live.stopped)
        live.accept(sample(6))
        precondition(live.read(after: 0, wait: 0) == nil)
        print("Live sample ordering, conversion, expiry and size guard passed")
    }
}
