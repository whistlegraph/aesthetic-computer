import SwiftUI
import WidgetKit
import CoreText

private struct Minute: TimelineEntry {
    let date: Date
}

private struct ClockTimeline: TimelineProvider {
    func placeholder(in context: Context) -> Minute { Minute(date: .now) }
    func getSnapshot(in context: Context, completion: @escaping (Minute) -> Void) {
        completion(Minute(date: .now))
    }
    func getTimeline(in context: Context, completion: @escaping (Timeline<Minute>) -> Void) {
        let start = Calendar.current.dateInterval(of: .minute, for: .now)!.start
        let entries = (0..<60).map { Minute(date: start.addingTimeInterval(Double($0) * 60)) }
        completion(Timeline(entries: entries, policy: .after(start.addingTimeInterval(3600))))
    }
}

@main
struct AestheticComplications: WidgetBundle {
    var body: some Widget {
        ClockComplication()
        NotepatComplication()
        LauncherComplication()
        DualDial()
    }
}

private struct ClockComplication: Widget {
    var body: some WidgetConfiguration {
        StaticConfiguration(kind: "AestheticClock", provider: ClockTimeline()) { minute in
            ClockMark(date: minute.date)
                .widgetURL(URL(string: "aesthetic://clock"))
                .containerBackground(.black, for: .widget)
        }
        .configurationDisplayName("AC clock")
        .description("Play a top-ranked Aesthetic Computer clock.")
        .supportedFamilies([.accessoryCircular, .accessoryRectangular, .accessoryInline])
    }
}

private struct ClockMark: View {
    @Environment(\.widgetFamily) private var family
    let date: Date

    var body: some View {
        switch family {
        case .accessoryCircular:
            let parts = Calendar.current.dateComponents([.hour, .minute], from: date)
            VStack(spacing: -3) {
                Text(String(format: "%02d", parts.hour ?? 0))
                Text(String(format: "%02d", parts.minute ?? 0)).widgetAccentable()
            }
            .font(.system(.headline, design: .monospaced).bold())
            .accessibilityElement(children: .ignore)
            .accessibilityLabel(Text(date, style: .time))
        default:
            Label { Text(date, style: .time).monospacedDigit() } icon: { Image(systemName: "music.note") }
        }
    }
}

private struct PadTimeline: TimelineProvider {
    func placeholder(in context: Context) -> Minute { Minute(date: .now) }
    func getSnapshot(in context: Context, completion: @escaping (Minute) -> Void) {
        completion(Minute(date: .now))
    }
    func getTimeline(in context: Context, completion: @escaping (Timeline<Minute>) -> Void) {
        completion(Timeline(entries: [Minute(date: .now)], policy: .never))
    }
}

private struct NotepatComplication: Widget {
    var body: some WidgetConfiguration {
        StaticConfiguration(kind: "AestheticNotepat", provider: PadTimeline()) { _ in
            Grid(horizontalSpacing: 2, verticalSpacing: 2) {
                ForEach(0..<2) { row in
                    GridRow {
                        ForEach(0..<4) { column in
                            let pad = Pad.scale[row * 4 + column]
                            Rectangle().fill(pad.color)
                                .overlay {
                                    Text(pad.name)
                                        .font(.system(.caption, design: .monospaced).bold())
                                        .blendMode(.destinationOut)
                                }
                                .compositingGroup()
                        }
                    }
                }
            }
            .accessibilityElement(children: .ignore)
            .accessibilityLabel("Open Notepat")
            .widgetURL(URL(string: "aesthetic://notepat"))
            .containerBackground(.black, for: .widget)
        }
        .configurationDisplayName("Notepat")
        .description("Tap the eight pads to open the instrument.")
        .supportedFamilies([.accessoryRectangular])
    }
}

private struct LauncherComplication: Widget {
    var body: some WidgetConfiguration {
        StaticConfiguration(kind: "AestheticLauncher", provider: PadTimeline()) { _ in
            LauncherMark()
                .widgetURL(URL(string: "aesthetic://clock"))
                .containerBackground(.black, for: .widget)
                .accessibilityLabel("Open Aesthetic Computer")
        }
        .configurationDisplayName("Open Aesthetic")
        .description("Open the watch instrument.")
        .supportedFamilies([.accessoryInline, .accessoryCircular, .accessoryRectangular, .accessoryCorner])
    }
}

private struct LauncherMark: View {
    @Environment(\.widgetFamily) private var family

    var body: some View {
        switch family {
        case .accessoryInline:
            Label("AC", systemImage: "music.note")
        case .accessoryRectangular:
            Label("Open AC", systemImage: "music.note").font(.headline)
        case .accessoryCorner:
            Text("AC").font(.headline.bold()).widgetCurvesContent()
        default:
            ZStack {
                AccessoryWidgetBackground()
                Text("AC").font(.system(.headline, design: .monospaced).bold())
            }
        }
    }
}

private struct DualDial: Widget {
    var body: some WidgetConfiguration {
        StaticConfiguration(kind: "AestheticDualDial", provider: ClockTimeline()) { tick in
            DialEntry(date: tick.date)
                .widgetURL(URL(string: "aesthetic://notepat"))
                .containerBackground(.black, for: .widget)
        }
        .configurationDisplayName("AC Dual")
        .description("Analog hands and the Aesthetic Computer wordmark. Tap to play.")
        .supportedFamilies([.accessoryRectangular])
        .contentMarginsDisabled()
    }
}

private struct DialEntry: View {
    @Environment(\.widgetRenderingMode) private var mode
    let date: Date
    var body: some View { ACDial(date: date, monochrome: mode != .fullColor) }
}
