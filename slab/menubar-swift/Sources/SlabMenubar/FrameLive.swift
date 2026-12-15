import AppKit
import ScreenCaptureKit
import VideoToolbox

/// A single window, no audio. The output queue retains just the newest complete
/// sample. Conversion, comparison and JPEG encoding run only on a reader's pull.
@available(macOS 14.0, *)
final class FrameLive: NSObject, SCStreamOutput, SCStreamDelegate {
    let session: String
    let target: FrameNativeTarget
    let observation: String
    let fps: Int
    let streamID = UUID().uuidString
    func cursor(_ sample: Sample) -> String { "\(streamID):\(sample.stamp)" }
    func acknowledged(_ value: String?) -> Sample? {
        guard let previous, value == cursor(previous) else { return nil }
        return previous
    }
    private let samples = DispatchQueue(label: "computer.slab.frame.live")
    private let condition = NSCondition()
    private var stream: SCStream?
    private var ended = false
    struct Sample {
        let buffer: CVPixelBuffer
        let stamp: UInt64
        let sequence: UInt64

        var ageMs: Double? {
            let now = mach_absolute_time()
            var scale = mach_timebase_info_data_t()
            guard now >= stamp, mach_timebase_info(&scale) == KERN_SUCCESS else { return nil }
            return Double(now - stamp) * Double(scale.numer) / Double(scale.denom) / 1e6
        }

        func image() -> CGImage? {
            var image: CGImage?
            guard VTCreateCGImageFromCVPixelBuffer(buffer, options: nil, imageOut: &image) == noErr else { return nil }
            return image
        }

        // Compare the two actual pulls, even if the producer skipped frames
        // between them. Per-sample dirty rectangles would miss those edits.
        // Strides can differ and include padding, which is never a pixel.
        func changedRect(since old: Sample) -> CGRect {
            let a = old.buffer, b = buffer
            let width = CVPixelBufferGetWidth(b), height = CVPixelBufferGetHeight(b)
            let full = CGRect(x: 0, y: 0, width: width, height: height)
            guard CVPixelBufferGetWidth(a) == width, CVPixelBufferGetHeight(a) == height,
                  CVPixelBufferGetPixelFormatType(a) == kCVPixelFormatType_32BGRA,
                  CVPixelBufferGetPixelFormatType(b) == kCVPixelFormatType_32BGRA,
                  CVPixelBufferLockBaseAddress(a, .readOnly) == kCVReturnSuccess else { return full }
            defer { CVPixelBufferUnlockBaseAddress(a, .readOnly) }
            guard CVPixelBufferLockBaseAddress(b, .readOnly) == kCVReturnSuccess else { return full }
            defer { CVPixelBufferUnlockBaseAddress(b, .readOnly) }
            guard let ap = CVPixelBufferGetBaseAddress(a), let bp = CVPixelBufferGetBaseAddress(b) else { return full }
            let strideA = CVPixelBufferGetBytesPerRow(a), strideB = CVPixelBufferGetBytesPerRow(b)
            var left = width, right = 0, top = height, bottom = 0
            for y in 0..<height {
                let x1 = ap.advanced(by: y * strideA).assumingMemoryBound(to: UInt32.self)
                let x2 = bp.advanced(by: y * strideB).assumingMemoryBound(to: UInt32.self)
                if memcmp(x1, x2, width * 4) == 0 { continue }
                top = min(top, y)
                bottom = y + 1
                var x = 0
                while x < left && x1[x] == x2[x] { x += 1 }
                left = x
                x = width
                while x > right && x1[x - 1] == x2[x - 1] { x -= 1 }
                right = x
            }
            if top == height { return .null }
            return CGRect(x: left, y: top, width: right - left, height: bottom - top)
        }
    }
    private var latest: Sample?
    // Accessed only by FrameCapture's serial request queue.
    var previous: Sample?
    var lastRead = DispatchTime.now()

    init(session: String, observation: String, target: FrameNativeTarget, fps: Int = 12) {
        self.fps = fps
        self.session = session
        self.observation = observation
        self.target = target
    }

    func start() {
        Task {
            do {
                let content = try await SCShareableContent.excludingDesktopWindows(true, onScreenWindowsOnly: true)
                guard let window = content.windows.first(where: {
                    $0.windowID == target.windowID && $0.owningApplication?.processID == target.pid &&
                    $0.frame == target.bounds
                }), !stopped else { stop(); return }
                let cfg = SCStreamConfiguration()
                cfg.width = Int(target.bounds.width)
                cfg.height = Int(target.bounds.height)
                cfg.ignoreShadowsSingleWindow = true
                cfg.showsCursor = false
                cfg.capturesAudio = false
                cfg.queueDepth = 5 // outstanding sample, prior pull, and producer headroom
                cfg.pixelFormat = kCVPixelFormatType_32BGRA
                cfg.minimumFrameInterval = CMTime(value: 1, timescale: CMTimeScale(fps))
                let source = SCStream(filter: SCContentFilter(desktopIndependentWindow: window),
                                      configuration: cfg, delegate: self)
                try source.addStreamOutput(self, type: .screen, sampleHandlerQueue: samples)
                try await source.startCapture()
                if !attach(source) { try? await source.stopCapture() }
            } catch { stop() }
        }
    }

    private func attach(_ source: SCStream) -> Bool {
        condition.lock(); defer { condition.unlock() }
        guard !ended else { return false }
        stream = source
        return true
    }

    var stopped: Bool {
        condition.lock(); defer { condition.unlock() }
        return ended
    }

    func stop() {
        condition.lock()
        ended = true
        latest = nil
        let source = stream
        stream = nil
        condition.broadcast()
        condition.unlock()
        source?.stopCapture(completionHandler: { _ in })
    }

    func stream(_ stream: SCStream, didStopWithError error: Error) { stop() }

    func stream(_ stream: SCStream, didOutputSampleBuffer sample: CMSampleBuffer, of type: SCStreamOutputType) {
        if type == .screen { accept(sample) }
    }

    func accept(_ sample: CMSampleBuffer) {
        guard sample.isValid,
              let info = (CMSampleBufferGetSampleAttachmentsArray(sample, createIfNecessary: false)
                          as? [[SCStreamFrameInfo: Any]])?.first,
              let status = info[.status] as? Int, status == SCFrameStatus.complete.rawValue,
              let stamp = info[.displayTime] as? UInt64,
              let buffer = sample.imageBuffer else { return }
        condition.lock(); defer { condition.unlock() }
        guard !ended, stamp > (latest?.stamp ?? 0) else { return }
        latest = Sample(buffer: buffer, stamp: stamp, sequence: (latest?.sequence ?? 0) + 1)
        condition.signal()
    }

    func read(after stamp: UInt64, wait: TimeInterval) -> Sample? {
        let deadline = Date().addingTimeInterval(wait)
        condition.lock()
        while !ended && (latest?.stamp ?? 0) <= stamp {
            if !condition.wait(until: deadline) { break }
        }
        let sample = latest
        condition.unlock()
        guard let sample, sample.stamp > stamp else { return nil }
        guard CVPixelBufferGetWidth(sample.buffer) == Int(target.bounds.width),
              CVPixelBufferGetHeight(sample.buffer) == Int(target.bounds.height) else { stop(); return nil }
        return sample
    }
}

struct FrameLiveRequest: Codable {
    let requestID: String
    let observationId: String?
    let stop: Bool
    let cursor: String?
    let waitMs: Int
    let fps: Int?
}
