import AVFAudio
import SwiftUI

final class Notepat: ObservableObject {
    private let engine = AVAudioEngine()
    private let synth: ACWatchSynth
    private var program: Int?

    /// The 16 General MIDI families, eight programs each, as the settings name them.
    static let families = ["piano", "chromatic", "organ", "guitar", "bass", "strings", "ensemble", "brass",
                           "reed", "pipe", "lead", "pad", "fx", "ethnic", "percussive", "sound fx"]
    /// The 128 General MIDI programs, named short enough for a watch key.
    static let programs = [
        "grand", "bright", "e. grand", "honky-tonk", "e. piano", "fm piano", "harpsi", "clavi",
        "celesta", "glock", "music box", "vibes", "marimba", "xylo", "bells", "dulcimer",
        "drawbar", "perc organ", "rock organ", "church", "reed organ", "accordion", "harmonica", "tango",
        "nylon", "steel", "jazz", "clean", "muted", "overdrive", "distortion", "harmonics",
        "upright", "finger", "pick", "fretless", "slap 1", "slap 2", "synth 1", "synth 2",
        "violin", "viola", "cello", "contra", "tremolo", "pizzicato", "harp", "timpani",
        "strings 1", "strings 2", "synth str 1", "synth str 2", "aahs", "oohs", "synth choir", "orch hit",
        "trumpet", "trombone", "tuba", "mute trumpet", "horn", "section", "synth 1", "synth 2",
        "soprano", "alto", "tenor", "baritone", "oboe", "english horn", "bassoon", "clarinet",
        "piccolo", "flute", "recorder", "pan flute", "bottle", "shakuhachi", "whistle", "ocarina",
        "square", "saw", "calliope", "chiff", "charang", "voice", "fifths", "bass + lead",
        "new age", "warm", "polysynth", "choir", "bowed", "metallic", "halo", "sweep",
        "rain", "soundtrack", "crystal", "atmosphere", "brightness", "goblins", "echoes", "sci-fi",
        "sitar", "banjo", "shamisen", "koto", "kalimba", "bagpipe", "fiddle", "shanai",
        "tinkle bell", "agogo", "steel drum", "woodblock", "taiko", "tom", "synth drum", "rev cymbal",
        "fret noise", "breath", "seashore", "bird", "phone", "helicopter", "applause", "gunshot",
    ]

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

    /// A notepat pad: a voice that holds while its finger stays down, beside other pads.
    func press(_ midi: Int, key: Int, touchTime: Double = 0) throws {
        if !engine.isRunning { try prepare() }
        synth.press(midi, key: key, touchTime: touchTime)
    }

    /// What the pads play: -1 is AC's sine, 0–127 a General MIDI program
    /// from AC OS's voice core (fedac/native/src/gm_synth.c), as Menuband plays them.
    func setProgram(_ program: Int) {
        guard program != self.program else { return }
        self.program = program
        synth.setProgram(program)
    }

    func lift(_ key: Int) { synth.liftKey(key) }

    /// One TrackDrum layer on the drum bus (see TrackDrum.swift).
    func hit(_ wave: ACDrumWave, tone: Double, duration: Double, volume: Double, attack: Double, decay: Double) {
        if !engine.isRunning { try? prepare() }
        synth.hit(wave, tone: tone, duration: duration, volume: volume, attack: attack, decay: decay)
    }

    /// The head rubbed, re-stated while a finger slides; `stillRub` lets it go.
    func rub(level: Double, cutoff: Double, resonance: Double, roughness: Double, release: Double) {
        if !engine.isRunning { try? prepare() }
        synth.rubLevel(level, cutoff: cutoff, resonance: resonance, roughness: roughness, release: release)
    }

    func stillRub() { synth.stillRub() }
    func releaseHeld() { synth.lift() }
    var timing: [Double] { synth.renderDelays().map(\.doubleValue).sorted() }

    func stop() {
        guard engine.isRunning else { return }
        engine.stop()
        synth.resetAfterStoppingEngine()
        try? AVAudioSession.sharedInstance().setActive(false)
    }
}
