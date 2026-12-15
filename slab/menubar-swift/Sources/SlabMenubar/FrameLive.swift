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
    let streamID = UUID().uuidString
    private let samples = DispatchQueue(label: "computer.slab.frame.live")
    private let condition = NSCondition()
    private var stream: SCStream?
    private var ended = false
    private var latest: (CVPixelBuffer, UInt64)?
    // Accessed only by FrameCapture's serial request queue.
    var previous: (image: CGImage, stamp: UInt64)?
    var lastRead = DispatchTime.now()

    init(session: String, observation: String, target: FrameNativeTarget) {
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
                cfg.queueDepth = 3
                cfg.pixelFormat = kCVPixelFormatType_32BGRA
                cfg.minimumFrameInterval = CMTime(value: 1, timescale: 12)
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
        guard !ended, stamp > (latest?.1 ?? 0) else { return }
        latest = (buffer, stamp)
        condition.signal()
    }

    func read(after stamp: UInt64, wait: TimeInterval) -> (CGImage, UInt64)? {
        let deadline = Date().addingTimeInterval(wait)
        condition.lock()
        while !ended && (latest?.1 ?? 0) <= stamp {
            if !condition.wait(until: deadline) { break }
        }
        let sample = latest
        condition.unlock()
        guard let (buffer, time) = sample, time > stamp else { return nil }
        var image: CGImage?
        guard VTCreateCGImageFromCVPixelBuffer(buffer, options: nil, imageOut: &image) == noErr,
              let image, image.width == Int(target.bounds.width),
              image.height == Int(target.bounds.height) else { stop(); return nil }
        return (image, time)
    }
}

struct FrameLiveRequest: Codable {
    let requestID: String
    let observationId: String?
    let stop: Bool
    let cursor: String?
    let waitMs: Int
}
