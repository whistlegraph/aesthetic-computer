import SwiftUI

struct Pad {
    let name: String
    let semitone: Int
    let color: Color

    // The base octave from lib/note-colors.mjs, plus the upper C.
    static let scale: [Pad] = [
        Pad("C", 0, 255, 50, 50), Pad("D", 2, 255, 160, 0),
        Pad("E", 4, 255, 230, 0), Pad("F", 5, 50, 200, 50),
        Pad("G", 7, 50, 120, 255), Pad("A", 9, 130, 50, 200),
        Pad("B", 11, 180, 80, 255), Pad("C", 12, 255, 40, 80)
    ]

    private init(_ name: String, _ semitone: Int, _ r: Double, _ g: Double, _ b: Double) {
        self.name = name
        self.semitone = semitone
        self.color = Color(red: r / 255, green: g / 255, blue: b / 255)
    }
}
