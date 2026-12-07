import SwiftUI
import CoreText
import ImageIO

struct ACDial: View {
    let date: Date
    var monochrome = false
    static let lettering: String = {
        guard let url = Bundle.main.url(forResource: "ywft-processing-bold", withExtension: "ttf") else { return "YWFT-Processing" }
        CTFontManagerRegisterFontsForURL(url as CFURL, .process, nil)
        return "YWFT-Processing"
    }()

    private static let guide: CGImage? = {
        guard let url = Bundle.main.url(forResource: "prompt-guide", withExtension: "png"),
              let source = CGImageSourceCreateWithURL(url as CFURL, nil) else { return nil }
        return CGImageSourceCreateImageAtIndex(source, 0, nil)
    }()
    static let promptPurple = Color(red: 68 / 255, green: 54 / 255, blue: 83 / 255)

    var body: some View {
        GeometryReader { geometry in
            let h = min(geometry.size.height, geometry.size.width * 0.43)
            let acid: Color = !monochrome ? Color(red: 0.80, green: 1, blue: 0.16) : .white
            let pink: Color = !monochrome ? Color(red: 1, green: 0.28, blue: 0.64) : .white
            HStack(spacing: h * 0.11) {
                Canvas { context, size in
                    let center = CGPoint(x: size.width / 2, y: size.height / 2)
                    let radius = min(size.width, size.height) * 0.47
                    func point(_ turn: Double, _ distance: CGFloat) -> CGPoint {
                        CGPoint(x: center.x + sin(turn * 2 * .pi) * distance * radius,
                                y: center.y - cos(turn * 2 * .pi) * distance * radius)
                    }
                    func line(_ a: CGPoint, _ b: CGPoint, _ color: Color, _ width: CGFloat) {
                        var path = Path(); path.move(to: a); path.addLine(to: b)
                        context.stroke(path, with: .color(color), style: StrokeStyle(lineWidth: width, lineCap: .square))
                    }
                    for i in 0..<60 {
                        let major = i % 5 == 0
                        line(point(Double(i)/60, major ? 0.79 : 0.94), point(Double(i)/60, 1),
                             major && !monochrome ? Pad.scale[(i / 5) % 7].color : (major ? .white : .gray), major ? max(1.4, radius * 0.09) : 0.7)
                    }
                    let time = Calendar.current.dateComponents([.hour, .minute], from: date)
                    let minute = Double(time.minute ?? 0) / 60
                    let hour = (Double((time.hour ?? 0) % 12) + minute) / 12
                    line(point(hour, -0.13), point(hour, 0.52), .white, radius * 0.14)
                    line(point(minute, -0.18), point(minute, 0.77), pink, radius * 0.095)
                    context.fill(Path(ellipseIn: CGRect(x: center.x-2, y: center.y-2, width: 4, height: 4)), with: .color(acid))
                }
                .frame(width: h, height: h)
                VStack(alignment: .leading, spacing: 1) {
                    ACType(text: date.formatted(.dateTime.locale(Locale(identifier: "en_US")).hour(.defaultDigits(amPM: .omitted)).minute()))
                        .frame(height: h * 0.42)
                        .foregroundStyle(.white)
                    HStack(spacing: 3) {
                        if let guide = Self.guide {
                            Image(decorative: guide, scale: 1).resizable().interpolation(.none)
                                .scaledToFit().frame(width: h * 0.57)
                        }
                        VStack(alignment: .leading, spacing: 0) {
                            ACType(text: "aesthetic").frame(height: h * 0.14)
                            ACType(text: "computer").frame(height: h * 0.14)
                        }
                        .foregroundStyle(monochrome ? .white : Color(red: 0.72, green: 0.95, blue: 0.96))
                    }
                }
                .lineLimit(1).minimumScaleFactor(0.55)
            }
            .frame(maxWidth: .infinity, maxHeight: .infinity, alignment: .leading)
        }
        .background(monochrome ? Color.clear : Self.promptPurple)
        .accessibilityElement(children: .ignore)
        .accessibilityLabel("Aesthetic Computer, \(date.formatted(date: .omitted, time: .shortened))")
    }
}


// WidgetKit may substitute custom Text fonts when it archives a complication.
// Draw the contours from the bundled YWFT font in both the widget and the app.
struct ACType: View {
    private static let font: CTFont? = {
        guard let url = Bundle.main.url(forResource: "ywft-processing-bold", withExtension: "ttf"),
              let data = CGDataProvider(url: url as CFURL), let face = CGFont(data) else { return nil }
        return CTFontCreateWithGraphicsFont(face, 100, nil, nil)
    }()
    private static let outlines = NSCache<NSString, CGPath>()
    let text: String

    private var outline: CGPath {
        if let hit = Self.outlines.object(forKey: text as NSString) { return hit }
        let result = CGMutablePath()
        guard let font = Self.font else { return result }
        var x: CGFloat = 0
        for var character in text.utf16 {
            var glyph: CGGlyph = 0
            guard CTFontGetGlyphsForCharacters(font, &character, &glyph, 1) else { continue }
            if let path = CTFontCreatePathForGlyph(font, glyph, nil) {
                result.addPath(path, transform: CGAffineTransform(translationX: x, y: 0))
            }
            x += CTFontGetAdvancesForGlyphs(font, .horizontal, &glyph, nil, 1)
        }
        Self.outlines.countLimit = 128
        Self.outlines.setObject(result, forKey: text as NSString)
        return result
    }

    var body: some View {
        let path = outline
        let bounds = path.boundingBoxOfPath
        if !bounds.isEmpty && !bounds.isNull {
            Canvas { context, size in
                let scale = min(size.width / bounds.width, size.height / bounds.height)
                context.scaleBy(x: scale, y: -scale)
                context.translateBy(x: -bounds.minX, y: -bounds.maxY)
                context.fill(Path(path), with: .foreground)
            }
            .aspectRatio(bounds.width / bounds.height, contentMode: .fit)
        } else { Text(text) }
    }
}
