import AppKit

/// Small vector pictures of the two instruments for the Piano | Ocarina
/// switch, drawn to match what each puts in the menu bar: a keyboard with
/// green sharps over the rainbow edge, and the blue vessel flute with its
/// mouthpiece and five holes. Resolution-independent (drawn per backing
/// scale), so they stay sharp in the popover and in captures.
enum InstrumentGlyphs {
    static let size = NSSize(width: 38, height: 16)

    static func image(for instrument: MenuBandInstrument) -> NSImage {
        let img = NSImage(size: size, flipped: true) { rect in
            switch instrument {
            case .ocarina: drawOcarina(in: rect)
            default: drawPiano(in: rect)
            }
            return true
        }
        img.isTemplate = false
        img.accessibilityDescription = instrument.rawValue.capitalized
        return img
    }

    private static let rainbow: [NSColor] = [
        NSColor(srgbRed: 0.91, green: 0.27, blue: 0.23, alpha: 1),
        NSColor(srgbRed: 0.95, green: 0.60, blue: 0.17, alpha: 1),
        NSColor(srgbRed: 0.95, green: 0.81, blue: 0.18, alpha: 1),
        NSColor(srgbRed: 0.25, green: 0.73, blue: 0.31, alpha: 1),
        NSColor(srgbRed: 0.23, green: 0.51, blue: 0.96, alpha: 1),
        NSColor(srgbRed: 0.55, green: 0.36, blue: 0.96, alpha: 1),
        NSColor(srgbRed: 0.70, green: 0.40, blue: 0.95, alpha: 1),
    ]

    private static func drawPiano(in rect: NSRect) {
        let body = rect.insetBy(dx: 1, dy: 0.5)
        let frame = NSBezierPath(roundedRect: body, xRadius: 2, yRadius: 2)
        NSColor(srgbRed: 0.93, green: 0.94, blue: 0.96, alpha: 1).setFill()
        frame.fill()

        // Seven white keys, each with its rainbow foot.
        let whiteW = body.width / 7
        NSGraphicsContext.saveGraphicsState()
        frame.addClip()
        for i in 0..<7 {
            let x = body.minX + CGFloat(i) * whiteW
            rainbow[i].setFill()
            NSBezierPath(rect: NSRect(x: x, y: body.maxY - 1.6, width: whiteW, height: 1.6)).fill()
            if i > 0 {
                NSColor(white: 0.55, alpha: 1).setFill()
                NSBezierPath(rect: NSRect(x: x - 0.25, y: body.minY, width: 0.5, height: body.height)).fill()
            }
        }
        // Five sharps (C# D# · F# G# A#), green like the menu bar's.
        let sharp = NSColor(srgbRed: 0.18, green: 0.42, blue: 0.16, alpha: 1)
        sharp.setFill()
        let bw = whiteW * 0.62, bh = body.height * 0.58
        for i in [1, 2, 4, 5, 6] {
            let x = body.minX + CGFloat(i) * whiteW - bw / 2
            NSBezierPath(roundedRect: NSRect(x: x, y: body.minY, width: bw, height: bh),
                         xRadius: 0.8, yRadius: 0.8).fill()
        }
        NSGraphicsContext.restoreGraphicsState()

        NSColor(white: 0.35, alpha: 1).setStroke()
        frame.lineWidth = 0.75
        frame.stroke()
    }

    private static func drawOcarina(in rect: NSRect) {
        let deep = NSColor(srgbRed: 0.13, green: 0.25, blue: 0.62, alpha: 1)
        let mid = NSColor(srgbRed: 0.24, green: 0.42, blue: 0.86, alpha: 1)

        // Mouthpiece on the left, tucked under the body.
        let mouth = NSBezierPath(roundedRect: NSRect(x: rect.minX + 0.5, y: rect.midY - 2,
                                                     width: 7, height: 4),
                                 xRadius: 1.5, yRadius: 1.5)
        deep.setFill(); mouth.fill()

        // Body: a smooth lozenge, round tail on the right.
        let body = NSBezierPath(ovalIn: NSRect(x: rect.minX + 4.5, y: rect.minY + 1,
                                               width: rect.width - 5.5, height: rect.height - 2))
        NSGraphicsContext.saveGraphicsState()
        body.addClip()
        NSGradient(starting: mid, ending: deep)?.draw(in: body.bounds, angle: 90)
        // Glaze shine along the top.
        NSColor.white.withAlphaComponent(0.35).setFill()
        NSBezierPath(ovalIn: NSRect(x: body.bounds.minX + 4, y: body.bounds.minY + 1.2,
                                    width: body.bounds.width * 0.55, height: 2)).fill()
        NSGraphicsContext.restoreGraphicsState()
        deep.setStroke(); body.lineWidth = 0.6; body.stroke()

        // Five holes, growing from low to high like the menu-bar ocarina.
        let span = body.bounds.width - 9
        for i in 0..<5 {
            let d = 2.0 + CGFloat(i) * 0.2
            let cx = body.bounds.minX + 5 + span * CGFloat(i) / 4
            let hole = NSBezierPath(ovalIn: NSRect(x: cx - d / 2, y: rect.midY - d / 2 + 0.4,
                                                   width: d, height: d))
            NSColor(srgbRed: 0.05, green: 0.08, blue: 0.2, alpha: 1).setFill(); hole.fill()
        }
    }
}
