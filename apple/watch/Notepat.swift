import AVFAudio
import SwiftUI

final class Notepat: ObservableObject {
    private let engine = AVAudioEngine()
    private let synth: ACWatchSynth

    init() {
        let rate = AVAudioSession.sharedInstance().sampleRate
        let format = AVAudioFormat(standardFormatWithSampleRate: rate > 0 ? rate : 48_000, channels: 1)!
        synth = ACWatchSynth(format: format)
        engine.attach(synth.node)
        engine.connect(synth.node, to: engine.mainMixerNode, format: format)
    }

    deinit { engine.stop(); engine.detach(synth.node) }

    static func noteName(_ midi: Int) -> String {
        let names = ["C", "C♯", "D", "D♯", "E", "F", "F♯", "G", "G♯", "A", "A♯", "B"]
        return names[midi % 12] + String(midi / 12 - 1)
    }

    func prepare() throws {
        guard !engine.isRunning else { return }
        let session = AVAudioSession.sharedInstance()
        try session.setCategory(.ambient)
        try session.setActive(true)
        engine.prepare()
        try engine.start()
    }

    func play(_ midi: Int, held: Bool = false, touchTime: Double = 0) throws {
        if !engine.isRunning { try prepare() }
        synth.note(midi, held: held, touchTime: touchTime)
    }

    func releaseHeld() { synth.lift() }
    var timing: [Double] { synth.renderDelays().map(\.doubleValue).sorted() }

    func stop() {
        guard engine.isRunning else { return }
        engine.stop()
        synth.resetAfterStoppingEngine()
        try? AVAudioSession.sharedInstance().setActive(false)
    }
}
