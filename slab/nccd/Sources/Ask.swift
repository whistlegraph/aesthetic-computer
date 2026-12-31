// Ask Aesel. A question has one review, one explicit send and no history
// on disk. Search and the Signal composer never receive the Ask draft.
import AppKit
import WebKit

final class AskState {
    var client = AeselClient()
    var login: ACSession?
    var signIn: ACSignIn?
    var resumed = false
    var allowance: Allowance?
    var accountNote = ""
    var balanceTask: Task<Void, Never>?
    var work: Task<Void, Never>?
    var checking = false
    var sending = false
    var review: AskReview?
    var answer = ""
    var charged: Int?
    var note = ""
    var local = false
    var mcpNote = ""
    var fromTop = true

    func reset() {
        work?.cancel()
        work = nil
        checking = false
        sending = false
        review = nil
        answer = ""
        charged = nil
        note = ""
        local = false
        mcpNote = ""
        fromTop = true
    }
    func stop() {
        reset()
        balanceTask?.cancel()
        balanceTask = nil
        signIn?.cancel()
        signIn = nil
    }
}

extension App {
    @objc func findInNCCd() { window.makeKeyAndOrderFront(nil); main.query.selectAsk(false) }
    @objc func askAesel() { window.makeKeyAndOrderFront(nil); main.query.selectAsk(true) }

    func configureQuery() {
        main.onQueryResize = { [weak self] in self?.drawAsk() }
        main.query.onMode = { [weak self] asking in
            guard let self else { return }
            self.main.fitQuery()
            self.searchWork?.cancel()
            if asking, self.main.query.draft.isEmpty, self.ask.work == nil {
                self.chooseSources(self.contextScope)
            }
            self.ask.fromTop = true
            self.buildRail()
            self.go(-3)
        }
        main.query.onChange = { [weak self] words in
            guard let self else { return }
            self.searchWork?.cancel()
            let asking = self.main.query.asking
            if asking, self.ask.work == nil { self.ask.reset() }
            if self.currentTab != -3, !words.isEmpty { self.go(-3) }
            if asking { return self.drawAsk() }
            let work = DispatchWorkItem { [weak self] in self?.search() }
            self.searchWork = work
            DispatchQueue.main.asyncAfter(deadline: .now() + 0.25, execute: work)
        }
        main.query.onScope = { [weak self] in
            guard let self, self.ask.work == nil else { return }
            self.ask.reset()
            if self.currentTab != -3 { self.go(-3) } else { self.drawAsk() }
            self.main.query.focus()
        }
        main.query.onSubmit = { [weak self] in
            guard let self else { return }
            self.searchWork?.cancel()
            if self.currentTab != -3 { self.go(-3) }
            if self.main.query.asking { self.prepareAsk() } else { self.search() }
        }
        main.query.onCancel = { [weak self] in self?.stopAsk() }
        main.onAskAction = { [weak self] url in self?.askAction(url) }
    }

    private var contextScope: AskScope {
        if currentTab == -2, let d = openDoc { return .wiki(d.id) }
        if currentTab == -5 { return .code }
        if circles.indices.contains(currentTab) { return .chat(circles[currentTab].conf.groupId) }
        return .question
    }

    func chooseSources(_ selected: AskScope? = nil) {
        var choices: [(AskScope, String)] = [(.question, "Question only"), (.recent, "Chats · 24 hours"),
            (.latest, "Chats · any date"), (.activity, "Club · 7 days"), (.code, "Code · latest")]
        if let d = openDoc, wikiReady { choices.append((.wiki(d.id), "Wiki · " + AskReview.clipped(d.title, 45))) }
        for c in circles { choices.append((.chat(c.conf.groupId), c.conf.title + " · 7 days")) }
        main.query.setSources(choices, selected: selected)
    }

    func enterAsk() {
        ask.fromTop = true
        chooseSources()
        if let review = ask.review, review.scope != main.query.scope {
            clearAsk()
            ask.note = "The selected source changed. Choose a source and review again."
        }
        invalidateRemovedSources()
        guard !ask.resumed else { return }
        ask.resumed = true
        guard !Self.snapshotRun, !Self.dev else { return }
        ask.balanceTask = Task { @MainActor [weak self] in
            let kept = await Task.detached(priority: .userInitiated) { ACLogin.resume(.ask) }.value
            guard let self, !Task.isCancelled else { return }
            self.ask.balanceTask = nil
            self.ask.login = kept
            if kept != nil { self.refreshAllowance() } else { self.drawAsk() }
        }
    }

    func connectAesel(browser: Bool = false) {
        guard ask.login == nil, ask.signIn == nil, ask.balanceTask == nil, !Self.snapshotRun, !Self.dev else { return }
        ask.accountNote = ""
        if !browser, let session = AeselClient.desktopLogin() {
            ask.login = session
            return refreshAllowance()
        }
        guard gateSignIn == nil else {
            ask.accountNote = "Finish the other AC login first."
            return drawAsk()
        }
        do {
            let s = try ACSignIn(role: .ask)
            ask.signIn = s
            s.start { [weak self, weak s] result in
                guard let self, let s, self.ask.signIn === s else { return }
                self.ask.signIn = nil
                switch result {
                case .success(let login):
                    self.ask.login = login
                    self.refreshAllowance()
                    NSApp.activate(ignoringOtherApps: true)
                case .failure(let error):
                    self.ask.accountNote = error.message
                    self.drawAsk()
                }
            }
            if !NSWorkspace.shared.open(s.url) { s.cancel() }
        } catch { ask.accountNote = "Couldn’t start the AC login. Close any other login and try again." }
        drawAsk()
    }

    func disconnectAesel() {
        ask.stop()
        ask.accountNote = ""
        main.query.clearQuestion()
        chooseSources(.question)
        forgetAeselLogin()
        drawAsk()
    }

    private func forgetAeselLogin() {
        let login = ask.login
        ask.login = nil
        ask.allowance = nil
        ask.balanceTask = Task { @MainActor [weak self] in
            await Task.detached { login?.signOut() }.value
            guard let self, !Task.isCancelled else { return }
            self.ask.balanceTask = nil
            self.drawAsk()
        }
    }

    private func accountFailure(_ error: Error) {
        let e = error as? AeselError
        let expired = e?.expired == true || (error as? GateError)?.ended == true
        ask.accountNote = expired ? "Your Aesel login expired. Sign in again." :
            (e?.message ?? "Can’t reach Aesel. Check the connection and refresh.")
        ask.allowance = nil
        if expired { forgetAeselLogin() }
    }

    func refreshAllowance() {
        guard let login = ask.login, !ask.sending else { return }
        ask.balanceTask?.cancel()
        ask.accountNote = ""
        let client = ask.client
        ask.balanceTask = Task { @MainActor [weak self] in
            let result: Result<Allowance, Error>
            do { result = .success(try await client.balance(login)) }
            catch { result = .failure(error) }
            guard let self, !Task.isCancelled, self.ask.login === login else { return }
            self.ask.balanceTask = nil
            switch result {
            case .success(let balance): self.ask.allowance = balance
            case .failure(let e): self.accountFailure(e)
            }
            self.drawAsk()
        }
        drawAsk()
    }

    var forgeBase: String { Config.shared.conf.forgeURL ?? "https://git.nela.computer" }
    private var question: String { main.query.draft.trimmingCharacters(in: .whitespacesAndNewlines) }

    func prepareAsk() {
        guard currentTab == -3, main.query.asking, ask.work == nil else { return }
        let q = question, scope = main.query.scope
        // Return on the review keeps any removals. Only the visible send action can submit.
        if let review = ask.review, review.question == q, review.scope == scope {
            return main.showAskActions()
        }
        ask.reset()
        guard !q.isEmpty else { main.query.focus(); return drawAsk() }
        guard q.utf8.count <= 8000 else { ask.note = "Shorten the question to 8,000 bytes or less."; return drawAsk() }
        let lower = q.lowercased().trimmingCharacters(in: .punctuationCharacters)
        if ["is signal working", "check signal", "signal status", "is signal linked"].contains(lower) {
            ask.local = true
            ask.mcpNote = "Checking nccd-mcp…"
            ask.work = Task { @MainActor [weak self] in
                let reply = try? await NCCdMCP.read(.status)
                guard let self, !Task.isCancelled else { return }
                if let reply, let status = reply.nccd {
                    let matches = status.signalLinked == (self.account != nil) && status.circles.count == self.circles.count
                    self.ask.mcpNote = matches ? "nccd-mcp confirmed the local profile · \(reply.tools) tools" :
                        "nccd-mcp sees a different Signal profile. Check the link."
                } else { self.ask.mcpNote = "nccd-mcp unavailable. Showing NCCd’s own status." }
                self.ask.work = nil
                self.drawAsk()
            }
            return drawAsk()
        }
        let recent = (scope == .recent || scope == .activity) && account != nil
        let page = wikiReady ? openDoc : nil
        if !scope.readsCode && !recent {
            ask.review = AskReview.local(question: q, scope: scope, circles: circles, page: page)
            return drawAsk()
        }
        let web = codeWeb, origin = forgeBase
        ask.checking = true
        ask.work = Task { @MainActor [weak self] in
            let brief = recent ? try? await NCCdMCP.read(.recent(scope == .recent ? 24 : 168)) : nil
            guard let self, !Task.isCancelled else { return }
            if recent {
                self.ask.mcpNote = brief == nil ? "nccd-mcp unavailable. Using the open chats on this Mac." : "Recent chats via nccd-mcp"
            }
            var complete = AskReview.local(question: q, scope: scope, circles: self.circles, page: page, brief: brief?.signal)
            await complete.addRepositories(from: web, base: origin)
            guard !Task.isCancelled else { return }
            self.ask.work = nil
            self.ask.checking = false
            self.ask.review = complete
            self.invalidateRemovedSources()
            self.drawAsk()
        }
        drawAsk()
    }

    // Check that the account, funding source and model still match the review.
    // Never retry inference. The server may already have counted a lost response.
    func sendAsk() {
        guard currentTab == -3, main.query.asking, let review = ask.review, review.ready,
              review.question == question, review.scope == main.query.scope, ask.work == nil,
              ask.answer.isEmpty, ask.balanceTask == nil, let login = ask.login,
              let shown = ask.allowance, shown.available else { return }
        guard review.sources.allSatisfy({ $0.stillAvailable(in: circles) }) else { return invalidateRemovedSources() }
        let client = ask.client
        ask.sending = true
        ask.note = ""
        ask.fromTop = true
        ask.work = Task { @MainActor [weak self] in
            let current: Allowance
            do { current = try await client.balance(login) }
            catch {
                guard let self, !Task.isCancelled else { return }
                self.ask.work = nil
                self.ask.sending = false
                self.accountFailure(error)
                return self.drawAsk()
            }
            guard let self, !Task.isCancelled, self.ask.login === login else { return }
            self.ask.allowance = current
            guard current.handle == shown.handle, current.model == shown.model, current.available,
                  (current.remaining > 0) == (shown.remaining > 0) else {
                self.ask.work = nil
                self.ask.sending = false
                self.ask.note = "Your allowance or model changed. Review before sending."
                return self.drawAsk()
            }
            guard review.sources.allSatisfy({ $0.stillAvailable(in: self.circles) }) else { return self.invalidateRemovedSources() }
            do {
                let (text, cost) = try await client.answer(review, allowance: current, login: login) { [weak self] words in
                    guard let self, !Task.isCancelled, self.ask.sending else { return }
                    self.ask.answer = words
                    self.drawAsk()
                }
                guard !Task.isCancelled else { return }
                self.ask.answer = text
                self.ask.charged = cost
            } catch {
                guard !Task.isCancelled else { return }
                if (error as? AeselError)?.expired == true { self.accountFailure(error) }
                else { self.ask.note = (error as? AeselError)?.message ?? "Connection interrupted. Check your allowance before trying again." }
            }
            self.ask.work = nil
            self.ask.sending = false
            self.refreshAllowance()
            self.drawAsk()
        }
        drawAsk()
    }

    func stopAsk() {
        guard ask.work != nil else { return }
        let sent = ask.sending
        ask.work?.cancel()
        ask.work = nil
        ask.sending = false
        ask.checking = false
        ask.note = sent ? "Stopped. Work already done may still count." : "Stopped before sending."
        if sent { refreshAllowance() }
        drawAsk()
    }

    func clearAsk() {
        let sent = ask.sending
        ask.reset()
        main.query.clearQuestion()
        chooseSources(.question)
        if sent { refreshAllowance() }
        drawAsk()
    }

    func invalidateRemovedSources() {
        guard let review = ask.review, !review.sources.allSatisfy({ $0.stillAvailable(in: circles) }) else { return }
        let sent = ask.sending
        ask.reset()
        ask.note = "A message was removed. Review the sources again."
        if sent { refreshAllowance() }
        drawAsk()
    }

    func askAction(_ url: URL) {
        guard currentTab == -3, main.query.asking, url.scheme == "ncc", url.host == "ask",
              let action = url.pathComponents.dropFirst().first else { return }
        switch action {
        case "connect": connectAesel()
        case "browser": connectAesel(browser: true)
        case "cancel-login": ask.signIn?.cancel()
        case "refresh": refreshAllowance()
        case "logout": disconnectAesel()
        case "stop": stopAsk()
        case "login": go(-4)
        case "mcp": showMCP()
        case "send": sendAsk()
        case "clear": clearAsk(); main.query.focus()
        case "edit" where ask.work == nil: ask.reset(); drawAsk(); main.query.focus()
        case "latest" where ask.work == nil:
            ask.reset()
            chooseSources(.latest)
            prepareAsk()
        case "recent", "projects", "signal":
            guard ask.work == nil else { return }
            ask.reset()
            chooseSources(action == "recent" ? .recent : action == "projects" ? .activity : .question)
            main.query.draft = action == "recent" ? "What did I miss?" :
                action == "projects" ? "What’s the club working on?" : "Is Signal working?"
            prepareAsk()
        case "remove", "source":
            guard let i = Int(url.lastPathComponent), let r = ask.review, r.sources.indices.contains(i) else { return }
            if action == "remove" {
                guard ask.work == nil, ask.answer.isEmpty else { return }
                ask.review?.sources.remove(at: i)
                drawAsk()
            } else { visit(r.sources[i]) }
        default: break
        }
    }

    private func visit(_ source: AskSource) {
        guard source.stillAvailable(in: circles) else { return invalidateRemovedSources() }
        switch source.target {
        case let .chat(id, ts, author):
            if let i = circles.firstIndex(where: { $0.conf.groupId == id }) {
                main.reveal = (ts, author)
                go(i)
            }
        case .wiki(let id):
            guard wikiReady else { return }
            go(-2)
            showDoc(id)
        case .repository(let name):
            guard let base = URL(string: forgeBase), base.scheme == "https", wikiReady else { return }
            go(-5)
            codeWeb?.load(URLRequest(url: base.appendingPathComponent(name)))
        }
    }
}
