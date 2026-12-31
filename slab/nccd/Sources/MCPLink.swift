// The app carries its stdio server. Aesel Pro can discover an opt-in
// registration. No daemon, listener or credentials in the registration.
import AppKit
import Darwin

enum NCCdMCP {
    struct Failure: Error {
        let message: String
        init(_ message: String) { self.message = message }
    }
    static let unavailable = Failure("nccd-mcp couldn’t reach this copy of NCCd. Check Node.js and reopen the app.")
    private static var server: URL? { Bundle.main.url(forResource: "server", withExtension: "mjs", subdirectory: "mcp") }
    private static var executable: String { Bundle.main.executableURL?.path ?? "" }
    private static var registration: URL {
        let dir = ProcessInfo.processInfo.environment["AESEL_CONFIG_DIR"].map { URL(fileURLWithPath: $0) }
            ?? Paths.home.appendingPathComponent(".config/aesel")
        // Earlier Aesel Pro clients can start here and read the same file
        // as a project registration, without changing any global settings.
        return dir.appendingPathComponent("nccd/.mcp.json")
    }

    static var registrationFolder: String { registration.deletingLastPathComponent().path }
    private struct Config: Encodable {
        struct Server: Encodable { let command: String; let args: [String] }
        let mcpServers: [String: Server]
    }
    private static var config: Config { Config(mcpServers: ["nccd-mcp": .init(command: executable, args: ["--mcp"])]) }
    static func configData() throws -> Data {
        let encoder = JSONEncoder()
        encoder.outputFormatting = [.prettyPrinted, .sortedKeys, .withoutEscapingSlashes]
        return try encoder.encode(config)
    }
    static var linked: Bool {
        // Don't delete a registration the user extended with credentials,
        // additional servers or options that Codable would silently ignore.
        guard let data = try? Data(contentsOf: registration),
              let ours = try? JSONSerialization.jsonObject(with: configData()) as? NSDictionary,
              let found = try? JSONSerialization.jsonObject(with: data) as? NSDictionary else { return false }
        return ours.isEqual(found)
    }
    static func link(_ on: Bool) throws {
        let file = registration, fm = FileManager.default
        if on {
            guard server != nil, executable.hasSuffix(".app/Contents/MacOS/NCCd") else { throw unavailable }
            if linked { return }
            let folder = file.deletingLastPathComponent()
            try fm.createDirectory(at: folder, withIntermediateDirectories: true, attributes: [.posixPermissions: 0o700])
            guard !fm.fileExists(atPath: file.path) else {
                throw Failure("Another link already exists at \(file.path). Unlink that copy before switching.")
            }
            try configData().write(to: file, options: .withoutOverwriting)
            try fm.setAttributes([.posixPermissions: 0o600], ofItemAtPath: file.path)
        } else if linked { try fm.removeItem(at: file) }
    }

    // Replace the process so the client owns the lifetime of the server.
    private static func serve() throws {
        guard let path = server?.path, let node = App.findNode() else { throw unavailable }
        setenv("NCCD_APP", Bundle.main.bundlePath, 1)
        let args = [strdup(node), strdup(path), nil]
        _ = args.withUnsafeBufferPointer { execv(node, $0.baseAddress!) }
        throw unavailable
    }

    static func handleCommand(_ args: [String]) -> Bool {
        do {
            switch args.first {
            case "--mcp-read": nccdMCPRead(Array(args.dropFirst()))
            case "--mcp": try serve()
            case "--mcp-config": FileHandle.standardOutput.write(try configData())
            case "--install-mcp", "--check-mcp":
                let result = try check(.status)
                if args[0] == "--install-mcp" { try link(true) }
                print("nccd-mcp · \(result.tools) tools · \(linked ? "linked to Aesel" : "available")")
            case "--uninstall-mcp": try link(false)
            default: return false
            }
            return true
        } catch {
            let why = (error as? Failure)?.message ?? "Couldn’t update the nccd-mcp link."
            FileHandle.standardError.write(Data((why + "\n").utf8))
            exit(1)
        }
    }

    // The in-app client has only these two fixed, local operations. No user
    // question, session secret, or general model-selected command enters it.
    enum Read {
        case status, recent(Int)
        var name: String { if case .status = self { return "status" }; return "new" }
    }
    struct Reply: Decodable {
        struct Status: Decodable { let signalLinked: Bool; let circles: [String]; let wikiSessionStored: Bool }
        struct Group: Decodable {
            struct Message: Decodable { let timestampMs: Int64; let text: String }
            let circle: String
            let partial: Bool
            let messages: [Message]
        }
        var tools: Int = 0
        let nccd: Status?
        let signal: [Group]?
        enum CodingKeys: String, CodingKey { case nccd, signal }
    }

    static func read(_ operation: Read) async throws -> Reply {
        try await withCheckedThrowingContinuation { continuation in
            DispatchQueue.global(qos: .userInitiated).async {
                continuation.resume(with: Result { try check(operation) })
            }
        }
    }

    // Use this bundle, never the user's project MCP config or a remote server.
    // Each subprocess gets one request and a deadline. Only protocol data can
    // reach stdout. File paths, raw errors and stderr stay out of Ask.
    private static func check(_ operation: Read) throws -> Reply {
        guard server != nil, !App.dev else { throw unavailable }
        let process = Process(), input = Pipe(), output = Pipe()
        process.executableURL = Bundle.main.executableURL
        process.arguments = ["--mcp"]
        let keep: Set<String> = ["HOME", "USER", "LANG", "TMPDIR", "PATH", "SHELL",
            "NCC_CIRCLES_HOME", "NCC_CIRCLES_CONFIG", "NCC_SIGNAL_CONFIG", "NCC_ENGINE", "NCC_LOGGED_OUT"]
        process.environment = ProcessInfo.processInfo.environment.filter { keep.contains($0.key) }
        process.standardInput = input
        process.standardOutput = output
        process.standardError = FileHandle.nullDevice
        try process.run()
        let writer = input.fileHandleForWriting, reader = output.fileHandleForReading
        _ = fcntl(writer.fileDescriptor, F_SETNOSIGPIPE, 1)
        let timeout = DispatchWorkItem { if process.isRunning { process.terminate() } }
        DispatchQueue.global().asyncAfter(deadline: .now() + 12, execute: timeout)
        defer {
            timeout.cancel()
            try? writer.close()
            try? reader.close()
            if process.isRunning { process.terminate() }
        }

        typealias Object = [String: Any]
        func send(_ method: String, _ params: Object = [:], id: Int? = nil) throws {
            var message: Object = ["jsonrpc": "2.0", "method": method, "params": params]
            if let id { message["id"] = id }
            var data = try JSONSerialization.data(withJSONObject: message)
            data.append(10)
            try writer.write(contentsOf: data)
        }
        func receive(_ id: Int) throws -> Object {
            var bytes = Data()
            while bytes.last != 10 {
                let chunk = reader.availableData
                guard !chunk.isEmpty, bytes.count + chunk.count <= 4_000_000 else { throw unavailable }
                bytes += chunk
            }
            guard let msg = try JSONSerialization.jsonObject(with: bytes) as? Object,
                  msg["jsonrpc"] as? String == "2.0", msg["id"] as? Int == id,
                  let result = msg["result"] as? Object, result["isError"] as? Bool != true else { throw unavailable }
            return result
        }
        try send("initialize", ["protocolVersion": "2025-06-18", "capabilities": Object(),
            "clientInfo": ["name": "NCCd", "version": "1"]], id: 1)
        let initReply = try receive(1)
        guard (initReply["serverInfo"] as? Object)?["name"] as? String == "nccd-mcp" else { throw unavailable }
        try send("notifications/initialized")
        try send("tools/list", id: 2)
        guard let tools = try receive(2)["tools"] as? [Object], tools.contains(where: {
            $0["name"] as? String == operation.name && ($0["annotations"] as? Object)?["readOnlyHint"] as? Bool == true
        }) else { throw unavailable }
        var args: Object = ["localOnly": true]
        if case let .recent(hours) = operation { args["hours"] = hours }
        try send("tools/call", ["name": operation.name, "arguments": args], id: 3)
        guard let content = try receive(3)["content"] as? [Object], let text = content.first?["text"] as? String else { throw unavailable }
        var reply = try JSONDecoder().decode(Reply.self, from: Data(text.utf8))
        reply.tools = tools.count
        guard operation.name == "status" ? reply.nccd != nil : reply.signal != nil else { throw unavailable }
        return reply
    }
}

extension App {
    @objc func showMCP() {
        Task { @MainActor [weak self] in
            let result = try? await NCCdMCP.read(.status)
            guard let self, !self.leaving else { return }
            let a = NSAlert()
            let linked = NCCdMCP.linked
            a.messageText = "nccd-mcp"
            var info = result.map { "\($0.tools) tools available · \($0.nccd?.circles.count ?? 0) chats" }
                ?? "Server unavailable. Install Node.js 18 or newer and reopen NCCd."
            info += linked ? "\nLinked to Aesel Pro." : "\nLink this copy for new Aesel Pro sessions."
            info += "\nOn older versions, start Aesel Pro in " + (NCCdMCP.registrationFolder as NSString).abbreviatingWithTildeInPath + "."
            info += "\n\nExternal clients can read club messages, search the wiki and use Forgejo, including changing your stars. Their history and sharing settings apply. Existing client registrations stay separate."
            a.informativeText = info
            let change = a.addButton(withTitle: linked ? "Unlink Aesel" : "Link Aesel Pro")
            change.isEnabled = linked || result != nil
            a.addButton(withTitle: "Copy MCP Config")
            let done = a.addButton(withTitle: "Close")
            change.keyEquivalent = ""
            done.keyEquivalent = "\r"
            a.beginSheetModal(for: self.window) { [weak self] choice in
                guard let self else { return }
                do {
                    if choice == .alertFirstButtonReturn {
                        try NCCdMCP.link(!linked)
                        self.main.setStatus(linked ? "Aesel link removed." : "Linked. Start a new Aesel Pro session to use nccd-mcp.")
                    } else if choice == .alertSecondButtonReturn {
                        let data = try NCCdMCP.configData()
                        NSPasteboard.general.clearContents()
                        NSPasteboard.general.setString(String(decoding: data, as: UTF8.self), forType: .string)
                        self.main.setStatus("Copied the nccd-mcp configuration.")
                    }
                } catch { self.main.setStatus((error as? NCCdMCP.Failure)?.message ?? "Couldn’t update the nccd-mcp link.") }
                self.drawAsk()
            }
        }
    }
}
