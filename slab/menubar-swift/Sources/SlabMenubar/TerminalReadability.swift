import AppKit

/// Keep app colors enabled. Slab owns the page, default ink and ANSI palette;
/// truecolor text remains app-owned (and must use the right light/dark theme).
enum TerminalReadability {
    typealias RGB = (Int, Int, Int)
    /// One profile per appearance. A window is born on it before Slab can
    /// send the tab its OSC 4 palette, so its stored swatches must already
    /// suit the page it opens on: a white-page palette on a black birth page
    /// set Claude Code's message bars and their words in the same grey.
    static let profileFamily = "Slab-Rainbow"
    static func profileName(dark: Bool) -> String { "\(profileFamily)-v3-\(dark ? "dark" : "light")" }
    static func birthBackground(dark: Bool) -> RGB { dark ? (0, 0, 0) : (65535, 65535, 65535) }

    /// Codex caches its input/history backgrounds at startup. Keep the page
    /// and ink in that appearance as status hues change, even if the seat flips.
    static func darkAppearance(agentType: String, startupDark: Bool?, seatDark: Bool) -> Bool {
        agentType == "codex" ? (startupDark ?? seatDark) : seatDark
    }

    /// Codex never re-reads the terminal's colors, so a session started on the
    /// other appearance can only follow the seat by being relaunched.
    static func needsAppearanceRelaunch(agentType: String, startupDark: Bool?, seatDark: Bool) -> Bool {
        agentType == "codex" && startupDark != nil && startupDark != seatDark
    }

    // Conventional ANSI roles, with orange and indigo in the bright bank.
    // Preserve each hue when adjusting it against the actual status page.
    static let ansiNames = ["Black", "Red", "Green", "Yellow", "Blue", "Magenta", "Cyan", "White",
                            "BrightBlack", "BrightRed", "BrightGreen", "BrightYellow",
                            "BrightBlue", "BrightMagenta", "BrightCyan", "BrightWhite"]
    static let rainbow: [RGB] = [
        (48, 42, 58), (220, 40, 67), (21, 156, 69), (191, 147, 0),
        (33, 108, 230), (163, 53, 208), (0, 155, 170), (191, 195, 209),
        (122, 116, 137), (255, 88, 94), (74, 205, 86), (244, 122, 21),
        (108, 90, 239), (223, 73, 201), (26, 193, 177), (246, 243, 255),
    ].map { ($0.0 * 257, $0.1 * 257, $0.2 * 257) }

    /// Body-text contrast, not accent contrast: on its ANSI theme Claude Code
    /// sets inline code, secondary text and permission prompts in these
    /// swatches, and 5:1 left them hard to read on the tinted pages. The
    /// ink neutrals carry text and get 7:1; the hues keep 5:1, the most the
    /// amber pages allow before red and indigo go pastel. `ink` still caps at
    /// what a midtone page can give. Terminal rounds channels.
    static let ansiMinimumContrast = 7.0
    static let ansiHueMinimumContrast = 5.0
    static let ansiNeutrals: Set<Int> = [0, 7, 8, 15]

    /// Two of the four neutrals are not ink. Claude Code's ANSI themes fill
    /// the bars behind user and queued messages, shell lines and memory with
    /// the neutrals on the page's own side: White and BrightWhite on a light
    /// page, BrightBlack and Black on a dark one, with the default ink on
    /// top. Held to the 7:1 text floor those bars went as dark as the ink and
    /// the words in them vanished. They are tints of the page instead. On a
    /// dark page BrightBlack is also the dim text of fish and git, so it sits
    /// further out than the bar alone would need.
    static let ansiSurfaceContrast: [Bool: [Int: Double]] = [
        false: [7: 1.35, 15: 1.15],   // light page: bar, hover
        true: [8: 1.6, 0: 1.3],       // dark page: bar and dim text, hover
    ]

    static func darkPage(_ background: RGB) -> Bool {
        contrast((65535, 65535, 65535), background) > contrast((0, 0, 0), background)
    }

    static func ansiSurfaces(on background: RGB) -> [Int: Double] {
        ansiSurfaceContrast[darkPage(background)]!
    }

    /// The page moved toward its ink pole until it stands off by `ratio`.
    static func surface(on background: RGB, ratio: Double) -> RGB {
        let pole: RGB = darkPage(background) ? (65535, 65535, 65535) : (0, 0, 0)
        func blend(_ t: Double) -> RGB {
            func v(_ a: Int, _ b: Int) -> Int { Int((Double(a) + Double(b - a) * t).rounded()) }
            return (v(background.0, pole.0), v(background.1, pole.1), v(background.2, pole.2))
        }
        var low = 0.0, high = 1.0
        for _ in 0..<20 {
            let mid = (low + high) / 2
            if contrast(blend(mid), background) >= ratio { high = mid } else { low = mid }
        }
        return blend(high)
    }

    static func ansi(on background: RGB) -> [RGB] {
        let surfaces = ansiSurfaces(on: background)
        return rainbow.enumerated().map { index, color in
            if let ratio = surfaces[index] { return surface(on: background, ratio: ratio) }
            return ink(color, on: background, minimum: ansiNeutrals.contains(index) ? ansiMinimumContrast : ansiHueMinimumContrast)
        }
    }

    /// OSC 4 changes only this tab's ANSI swatches, including already-painted
    /// cells. Leave the extended cube and RGB colors to the application's theme.
    static func paletteEscape(on background: RGB) -> String {
        ansi(on: background).enumerated().map { index, c in
            String(format: "\u{1b}]4;%d;rgb:%04x/%04x/%04x\u{7}", index, c.0, c.1, c.2)
        }.joined()
    }

    static func archive(_ rgb: RGB) throws -> Data {
        try NSKeyedArchiver.archivedData(withRootObject:
            NSColor(calibratedRed: CGFloat(rgb.0) / 65535, green: CGFloat(rgb.1) / 65535,
                    blue: CGFloat(rgb.2) / 65535, alpha: 1), requiringSecureCoding: true)
    }

    static func luminance(_ rgb: RGB) -> Double {
        // Terminal's AppleScript triples are calibrated Generic RGB. Using
        // device/sRGB here overstates contrast on light pages (render-tested).
        let c = NSColor(calibratedRed: CGFloat(rgb.0) / 65535,
                        green: CGFloat(rgb.1) / 65535,
                        blue: CGFloat(rgb.2) / 65535, alpha: 1)
            .usingColorSpace(.sRGB)!
        func linear(_ v: CGFloat) -> Double {
            let x = Double(v)
            return x <= 0.04045 ? x / 12.92 : pow((x + 0.055) / 1.055, 2.4)
        }
        return 0.2126 * linear(c.redComponent) + 0.7152 * linear(c.greenComponent)
            + 0.0722 * linear(c.blueComponent)
    }

    static func contrast(_ a: RGB, _ b: RGB) -> Double {
        let x = luminance(a), y = luminance(b)
        return (max(x, y) + 0.05) / (min(x, y) + 0.05)
    }

    /// Preserve the hue, moving only as far toward black/white as necessary.
    /// A midtone page may not permit 7:1; use its maximum achievable contrast.
    static func ink(_ color: RGB, on background: RGB, minimum: Double = 7) -> RGB {
        let black: RGB = (0, 0, 0), white: RGB = (65535, 65535, 65535)
        let pole = contrast(black, background) >= contrast(white, background) ? black : white
        let target = min(minimum, contrast(pole, background))
        if contrast(color, background) >= target { return color }
        var start = color, end = pole
        if pole == white {
            // Raise brightness before adding white. This retains saturated
            // rainbow ink on dark pages instead of prematurely making pastels.
            let peak = max(color.0, color.1, color.2)
            if peak > 0 {
                func boost(_ v: Int) -> Int { Int((Double(v) * 65535 / Double(peak)).rounded()) }
                let vivid = (boost(color.0), boost(color.1), boost(color.2))
                if contrast(vivid, background) >= target { end = vivid } else { start = vivid }
            }
        }
        func blend(_ t: Double) -> RGB {
            func v(_ a: Int, _ b: Int) -> Int { Int((Double(a) + Double(b - a) * t).rounded()) }
            return (v(start.0, end.0), v(start.1, end.1), v(start.2, end.2))
        }
        var low = 0.0, high = 1.0
        for _ in 0..<20 {
            let mid = (low + high) / 2
            if contrast(blend(mid), background) >= target { high = mid } else { low = mid }
        }
        return blend(high)
    }

    static func writeProfile(in directory: URL, dark: Bool = false) throws -> URL {
        try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
        let name = profileName(dark: dark), page = birthBackground(dark: dark)
        let url = directory.appendingPathComponent("\(name).terminal")
        var profile: [String: Any] = [
            "name": name, "type": "Window Settings", "ProfileCurrentVersion": 2.09,
            "DisableANSIColor": false, "UseBoldFonts": true, "UseBrightBold": false,
            "FontAntialias": true, "CursorType": 2, "warnOnShellCloseAction": 2,
            "ShowActiveProcessInTitle": false, "ShowRepresentedURLInTitle": false,
            "ShowDimensionsInTitle": false, "ShowShellCommandInTitle": false,
            "ShowTTYNameInTitle": false, "ShowWindowSettingsNameInTitle": false,
        ]
        profile["BackgroundColor"] = try archive(page)
        profile["TextColor"] = try archive(birthBackground(dark: !dark))
        for (name, color) in zip(ansiNames, ansi(on: page)) {
            profile["ANSI\(name)Color"] = try archive(color)
        }
        let data = try PropertyListSerialization.data(fromPropertyList: profile, format: .xml, options: 0)
        if (try? Data(contentsOf: url)) != data { try data.write(to: url, options: .atomic) }
        return url
    }

    /// Import once, without quitting Terminal or touching existing sessions.
    /// Terminal opens a shell when importing; close only that owned window.
    /// Each real tab then gets its own color overrides, independent of its peers.
    static func bootstrapScript(profileURL: URL) -> String {
        let profileName = profileURL.deletingPathExtension().lastPathComponent
        let path = profileURL.path.replacingOccurrences(of: "\\", with: "\\\\")
            .replacingOccurrences(of: "\"", with: "\\\"")
        return """
        if not (exists settings set "\(profileName)") then
          set _slabBeforeImport to {}
          repeat with _slabExistingWindow in windows
            try
              set end of _slabBeforeImport to id of _slabExistingWindow
            end try
          end repeat
          open POSIX file "\(path)"
          repeat 50 times
            set _slabImportClosed to false
            repeat with _slabImportWindow in windows
              try
              if id of _slabImportWindow is not in _slabBeforeImport then
                if (count tabs of _slabImportWindow) is 1 then
                  set _slabImportTab to tab 1 of _slabImportWindow
                  if name of current settings of _slabImportTab is "\(profileName)" then
                    close _slabImportWindow
                    set _slabImportClosed to true
                  end if
                end if
              end if
              end try
            end repeat
            if _slabImportClosed then exit repeat
            delay 0.1
          end repeat
        end if
        set slabSS to settings set "\(profileName)"
        set font name of slabSS to font name of default settings
        """
    }

    private static func quoted(_ v: String) -> String {
        "\"" + v.replacingOccurrences(of: "\\", with: "\\\\")
            .replacingOccurrences(of: "\"", with: "\\\"") + "\""
    }

    /// A window is born on Terminal's default profile and Slab can only paint
    /// it once its session registers, so a black default flashes on a light
    /// seat. Give Slab's profile the blank page for the seat's appearance and
    /// make it the profile windows are born on. Returns the names it replaced
    /// (default, startup; one per line) or nothing when it already held both.
    static func birthScript(profileURL: URL, bg: RGB, text: RGB, bold: RGB, cursor: RGB) -> String {
        func rgb(_ c: RGB) -> String { "{\(c.0), \(c.1), \(c.2)}" }
        let profileName = profileURL.deletingPathExtension().lastPathComponent
        return """
        if application "Terminal" is not running then return "absent"
        tell application "Terminal"
        \(bootstrapScript(profileURL: profileURL))
        set background color of slabSS to \(rgb(bg))
        set normal text color of slabSS to \(rgb(text))
        set bold text color of slabSS to \(rgb(bold))
        set cursor color of slabSS to \(rgb(cursor))
        set _slabWasDefault to name of default settings
        set _slabWasStartup to name of startup settings
        if _slabWasDefault is not "\(profileName)" then set default settings to slabSS
        if _slabWasStartup is not "\(profileName)" then set startup settings to slabSS
        if _slabWasDefault is "\(profileName)" and _slabWasStartup is "\(profileName)" then return "held"
        return _slabWasDefault & linefeed & _slabWasStartup
        end tell
        """
    }

    /// Hand Terminal back the profiles it was born on before Slab took over.
    static func restoreScript(defaultName: String, startupName: String) -> String {
        """
        if application "Terminal" is not running then return "absent"
        tell application "Terminal"
        if exists settings set \(quoted(defaultName)) then set default settings to settings set \(quoted(defaultName))
        if exists settings set \(quoted(startupName)) then set startup settings to settings set \(quoted(startupName))
        end tell
        return "restored"
        """
    }
}

/// Claude Code paints its own colors in truecolor on the `auto`, `dark` and
/// `light` themes: hues chosen for a black or white page. Slab's pages are
/// tinted per status, so inline code, secondary text and permission prompts
/// drift toward the page and lose contrast, and OSC 4 cannot reach them. The
/// `dark-ansi` / `light-ansi` themes draw from the sixteen ANSI swatches that
/// `TerminalReadability` already corrects against each page. While theme-by-
/// status is on, keep Claude Code on the ANSI theme matching the seat's
/// appearance. Daltonized choices are the user's and are left alone.
enum ClaudeTheme {
    static var settingsPath: String { NSHomeDirectory() + "/.claude/settings.json" }
    static let managed: Set<String> = ["auto", "dark", "light", "dark-ansi", "light-ansi"]

    static func wanted(dark: Bool) -> String { dark ? "dark-ansi" : "light-ansi" }

    /// The settings text with its theme aligned, or nil when nothing should
    /// change. A textual edit, so the user's key order and comments survive.
    static func aligned(_ text: String, dark: Bool) -> String? {
        let want = wanted(dark: dark)
        let pattern = try! NSRegularExpression(pattern: #""theme"\s*:\s*"([^"]*)""#)
        if let m = pattern.firstMatch(in: text, range: NSRange(text.startIndex..., in: text)),
           let r = Range(m.range(at: 1), in: text) {
            let current = String(text[r])
            guard managed.contains(current), current != want else { return nil }
            return text.replacingCharacters(in: r, with: want)
        }
        // No theme key: Claude Code would default to dark. Add one up front.
        guard let brace = text.firstIndex(of: "{") else { return nil }
        let after = text.index(after: brace)
        let empty = text[after...].drop(while: { $0.isWhitespace }).first == "}"
        return String(text[...brace]) + "\n  \"theme\": \"\(want)\"" + (empty ? "\n" : ",") + String(text[after...])
    }

    /// Rewrite ~/.claude/settings.json in place when its theme is off. Keeps
    /// the file's permissions, and never writes anything that is not JSON.
    @discardableResult
    static func align(dark: Bool) -> Bool {
        let fm = FileManager.default
        guard let data = fm.contents(atPath: settingsPath),
              let text = String(data: data, encoding: .utf8),
              let out = aligned(text, dark: dark),
              let outData = out.data(using: .utf8),
              (try? JSONSerialization.jsonObject(with: outData)) != nil else { return false }
        let mode = (try? fm.attributesOfItem(atPath: settingsPath))?[.posixPermissions]
        guard (try? outData.write(to: URL(fileURLWithPath: settingsPath), options: .atomic)) != nil else { return false }
        if let mode { try? fm.setAttributes([.posixPermissions: mode], ofItemAtPath: settingsPath) }
        return true
    }
}
