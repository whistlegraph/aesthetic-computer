import AVFAudio
import SwiftUI
import WatchKit

/// The watch's own speaker volume. WatchKit's control is the only way an app
/// can set it, and it hears the crown only while focused, so it asks for focus
/// when made and again whenever the screen wakes.
struct VolumeKnob: WKInterfaceObjectRepresentable {
    var awake: Bool

    func makeWKInterfaceObject(context: Context) -> WKInterfaceVolumeControl {
        let control = WKInterfaceVolumeControl(origin: .local)
        control.setTintColor(UIColor(red: 0.8, green: 1, blue: 0.16, alpha: 1))
        DispatchQueue.main.async { control.focus() }
        return control
    }

    func updateWKInterfaceObject(_ control: WKInterfaceVolumeControl, context: Context) {
        if awake { DispatchQueue.main.async { control.focus() } }
    }
}

final class Notepat: ObservableObject {
    private let engine = AVAudioEngine()
    private let synth: ACWatchSynth

    /// Slide mode, as in notepat on the web: one voice that glides to each new
    /// pad and, when the newest pad lifts, back to the pad held before it.
    @Published var slide = false { didSet { if slide != oldValue { endSlide() } } }
    private var held: [(key: Int, midi: Int)] = []  // pads under fingers, oldest first
    private let slideKey = 100  // pads are keys 1–8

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
        guard slide else { return synth.press(midi, key: key, touchTime: touchTime) }
        held.removeAll { $0.key == key }
        held.append((key, midi))
        synth.glide(midi, key: slideKey, touchTime: touchTime)
    }

    func lift(_ key: Int) {
        guard let i = held.firstIndex(where: { $0.key == key }) else { return synth.liftKey(key) }
        let wasNewest = i == held.count - 1
        held.remove(at: i)
        if let previous = held.last {
            if wasNewest { synth.glide(previous.midi, key: slideKey, touchTime: 0) }
        } else { synth.liftKey(slideKey) }
    }

    private func endSlide() {
        if !held.isEmpty { synth.liftKey(slideKey) }
        held.removeAll()
    }
    func releaseHeld() { synth.lift() }
    var timing: [Double] { synth.renderDelays().map(\.doubleValue).sorted() }

    func stop() {
        guard engine.isRunning else { return }
        engine.stop()
        held.removeAll()
        synth.resetAfterStoppingEngine()
        try? AVAudioSession.sharedInstance().setActive(false)
    }
}
