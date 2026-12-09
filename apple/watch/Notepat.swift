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

    /// A notepat pad: a sine that holds while its finger stays down, beside other pads.
    func press(_ midi: Int, key: Int, touchTime: Double = 0) throws {
        if !engine.isRunning { try prepare() }
        synth.press(midi, key: key, touchTime: touchTime)
    }

    /// Bends the finger's held voice to a new note, as notepat's slide does.
    func glide(_ midi: Int, key: Int, touchTime: Double = 0) throws {
        if !engine.isRunning { try prepare() }
        synth.glide(midi, key: key, touchTime: touchTime)
    }

    func lift(_ key: Int) { synth.liftKey(key) }
    func releaseHeld() { synth.lift() }
    var timing: [Double] { synth.renderDelays().map(\.doubleValue).sorted() }

    func stop() {
        guard engine.isRunning else { return }
        engine.stop()
        synth.resetAfterStoppingEngine()
        try? AVAudioSession.sharedInstance().setActive(false)
    }
}
