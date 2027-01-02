// hear: one app's own sound, as f32le stereo 48 kHz on stdout. ScreenCaptureKit; no loopback driver.
// usage: hear com.roblox.RobloxPlayer
import Foundation
import ScreenCaptureKit
import CoreMedia
import AVFoundation

final class Out: NSObject, SCStreamOutput, SCStreamDelegate {
    var seen = [0, 0]
    func stream(_ stream: SCStream, didOutputSampleBuffer sb: CMSampleBuffer, of type: SCStreamOutputType) {
        seen[type == .audio ? 0 : 1] += 1
        if seen[0] + seen[1] == 1 || (seen[0] + seen[1]) % 200 == 0 { FileHandle.standardError.write("hear: audio \(seen[0]) screen \(seen[1])\n".data(using: .utf8)!) }
        guard type == .audio, sb.isValid else { return }
        do { try sb.withAudioBufferList { list, _ in
            let frames = Int(sb.numSamples)
            let n = list.count
            if n == 0 || frames == 0 { return }
            var mixed = [Float](repeating: 0, count: frames * 2)
            if n >= 2 {
                let l = list[0].mData!.assumingMemoryBound(to: Float.self), r = list[1].mData!.assumingMemoryBound(to: Float.self)
                for i in 0..<frames { mixed[2 * i] = l[i]; mixed[2 * i + 1] = r[i] }
            } else {
                let b = list[0]
                let p = b.mData!.assumingMemoryBound(to: Float.self)
                let ch = Int(b.mNumberChannels)
                for i in 0..<frames { mixed[2 * i] = p[i * ch]; mixed[2 * i + 1] = p[i * ch + (ch > 1 ? 1 : 0)] }
            }
            mixed.withUnsafeBytes { raw in
                let wrote = write(1, raw.baseAddress, raw.count)
                if wrote < 0 { exit(0) }
            }
        } } catch { FileHandle.standardError.write("hear: buffer: \(error)\n".data(using: .utf8)!) }
    }
    func stream(_ stream: SCStream, didStopWithError error: Error) {
        FileHandle.standardError.write("hear: stopped: \(error.localizedDescription)\n".data(using: .utf8)!)
        exit(2)
    }
}

let want = CommandLine.arguments.count > 1 ? CommandLine.arguments[1] : "com.roblox.RobloxPlayer"
signal(SIGPIPE, SIG_IGN)
let keep = Out()
nonisolated(unsafe) var held: SCStream? = nil
Task {
    do {
        let content = try await SCShareableContent.excludingDesktopWindows(false, onScreenWindowsOnly: false)
        guard let display = content.displays.first else { exit(3) }
        let filter: SCContentFilter
        if want == "all" {
            filter = SCContentFilter(display: display, excludingWindows: [])
        } else {
            guard let app = content.applications.first(where: { $0.bundleIdentifier == want }) else {
                FileHandle.standardError.write("hear: \(want) is not running\n".data(using: .utf8)!)
                exit(3)
            }
            filter = SCContentFilter(display: display, including: [app], exceptingWindows: [])
        }
        let config = SCStreamConfiguration()
        config.capturesAudio = true
        config.sampleRate = 48000
        config.channelCount = 2
        config.excludesCurrentProcessAudio = true
        config.width = 2
        config.height = 2
        config.minimumFrameInterval = CMTime(value: 1, timescale: 1)
        let stream = SCStream(filter: filter, configuration: config, delegate: keep)
        try stream.addStreamOutput(keep, type: .audio, sampleHandlerQueue: DispatchQueue(label: "hear.audio"))
        try stream.addStreamOutput(keep, type: .screen, sampleHandlerQueue: DispatchQueue(label: "hear.screen"))
        held = stream
        try await stream.startCapture()
        FileHandle.standardError.write("hear: on\n".data(using: .utf8)!)
    } catch {
        FileHandle.standardError.write("hear: \(error.localizedDescription)\n".data(using: .utf8)!)
        exit(4)
    }
}
RunLoop.main.run()
