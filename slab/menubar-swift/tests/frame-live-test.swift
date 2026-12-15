// Synthetic ScreenCaptureKit samples. No display, microphone or TCC access.
import ScreenCaptureKit
import Foundation

@available(macOS 14.0, *)
@main struct FrameLiveTest {
    static func sample(_ stamp: UInt64, status: SCFrameStatus = .complete, width: Int = 64, marks: [(Int, Int)] = []) -> CMSampleBuffer {
        var buffer: CVPixelBuffer?
        precondition(CVPixelBufferCreate(nil, width, 32, kCVPixelFormatType_32BGRA,
                                       nil, &buffer) == kCVReturnSuccess)
        let pixels = buffer!
        CVPixelBufferLockBaseAddress(pixels, [])
        let data = CVPixelBufferGetBaseAddress(pixels)!
        let stride = CVPixelBufferGetBytesPerRow(pixels)
        memset(data, 0, stride * 32)
        for (x, y) in marks { data.storeBytes(of: UInt32.max, toByteOffset: y * stride + x * 4, as: UInt32.self) }
        CVPixelBufferUnlockBaseAddress(pixels, [])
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
        precondition(latest?.stamp == 4 && latest?.image()?.width == 64 && latest?.sequence == 2)
        precondition(live.read(after: 4, wait: 0.01) == nil)
        live.accept(sample(5, width: 80))
        precondition(live.read(after: 4, wait: 0) == nil && live.stopped)
        live.accept(sample(6))
        precondition(live.read(after: 0, wait: 0) == nil)
        let fast = FrameLive(session: "fixture", observation: "second", target: target, fps: 60)
        fast.accept(sample(10))
        let first = fast.read(after: 0, wait: 0)!
        fast.previous = first
        let cursor = fast.cursor(first)
        precondition(fast.acknowledged(cursor)?.stamp == 10)
        fast.accept(sample(11, marks: [(3, 0)]))
        fast.accept(sample(12, marks: [(3, 0), (60, 31)]))
        let second = fast.read(after: 10, wait: 0)!
        precondition(second.sequence == 3)
        precondition(second.changedRect(since: first) == CGRect(x: 3, y: 0, width: 58, height: 32))
        fast.previous = second
        precondition(fast.acknowledged(cursor) == nil && fast.acknowledged(nil) == nil)
        fast.accept(sample(13, marks: [(3, 0), (60, 31)]))
        precondition(fast.read(after: 12, wait: 0)!.changedRect(since: second).isNull)
        fast.accept(sample(14, marks: [(63, 31)]))
        precondition(fast.read(after: 13, wait: 0)!.changedRect(since: first) == CGRect(x: 63, y: 31, width: 1, height: 1))
        fast.stop()
        print("Live ordering, conversion, bounds, skipped edits and cursor recovery passed")
    }
}
