// The stdio server calls the signed app so the log key and wiki session stay in NCCd.
import AppKit

extension App {
    func application(_ application: NSApplication, open urls: [URL]) {
        guard let url = urls.first, url.scheme == "nccd", url.host == "auth",
              ["/signal", "/authentik"].contains(url.path) else { return }
        DispatchQueue.main.async {
            self.showWindow()
            self.go(-4)
            if url.path == "/signal", self.account == nil { self.linkSignal() }
            if url.path == "/authentik", self.nccName == nil, self.login == nil { self.showLogin() }
        }
    }
}

func nccdMCPRead(_ args: [String]) {
    func emit(_ value: Any) {
        guard let data = try? JSONSerialization.data(withJSONObject: value) else { exit(1) }
        FileHandle.standardOutput.write(data)
    }
    let conf = Config.shared.conf
    switch args.first {
    case "status":
        emit(["signalLinked": SignalEngine.account() != nil, "wikiSessionStored": Wiki().token != nil,
              "reader": Bundle.main.infoDictionary?["CFBundleDisplayName"] as? String ?? "NCCd",
              "circles": conf.circles.map { $0.name } ] as [String: Any])
    case "wiki":
        guard args.count == 2 else { exit(1) }
        let wiki = Wiki()
        wiki.me { user in
            guard user != nil else { emit(["error": "NCC wiki session unavailable. Use auth authentik."]); exit(0) }
            wiki.search(args[1]) { rows in
                emit(rows.map { ["id": $0.id, "title": $0.title, "context": $0.context] })
                exit(0)
            }
        }
        RunLoop.main.run()
    case "transcript", "new", "local-new":
        guard args.count == 3, let since = Int64(args[2]), SignalEngine.account() != nil else {
            return emit(["error": "Signal link unavailable. Use auth signal."])
        }
        let local = args[0] == "local-new"
        let circles = conf.circles.filter { args[0] != "transcript" || $0.name == args[1] }
        guard args[0] != "transcript" || circles.count == 1 else { return emit(["error": "Use an exact circle name from status."]) }
        let now = Int64(Date().timeIntervalSince1970 * 1000)
        let result: [[String: Any]] = circles.map { circle in
            let log = CircleLog(groupId: circle.groupId, readOnly: true)
            let rows = log.msgs.filter { m in
                guard m.ts >= since, (m.expires ?? .max) > now else { return false }
                return !local || (m.expires == nil && m.kind == nil && !m.body.trimmingCharacters(in: .whitespacesAndNewlines).isEmpty)
            }
            let limit = args[0] == "transcript" ? 100 : 5
            return ["circle": circle.name, "count": rows.count, "partial": log.hasUnreadableRecords,
                    "messages": rows.suffix(limit).map { m -> [String: Any] in
                        var row: [String: Any] = ["timestampMs": m.ts, "text": String(m.body.prefix(limit == 5 ? 500 : 4000))]
                        if !local { row["sender"] = m.name ?? "" }
                        return row
                    }]
        }
        emit(result)
    default: exit(1)
    }
}
