// Mail lives only in the open panel. Neither letters nor drafts are chat entries.
const plain = value => String(value ?? "").replace(/\r\n?/g, "\n").replace(/\t/g, " ")
  .replace(/[\x00-\x09\x0b-\x1f\x7f-\x9f\u202a-\u202e\u2066-\u2069]/g, "");
const line = value => plain(value).replace(/[\n\u2028\u2029]/g, " ");
const fields = ["to", "subject", "text"];
const limits = { to: 254, subject: 80, text: 500 };
const uncertain = "Delivery uncertain. Check Sent before retrying.";

function letter(row, sent) {
  const email = sent ? row.toEmail : row.fromEmail;
  const address = email || (sent ? row.to : row.from);
  return {
    id: row.id, read: sent || row.read === true, when: line(row.when),
    address: line(address), subject: line(row.subject), text: plain(row.text),
    external: Boolean(email), verified: row.auth?.verified === true,
    files: (row.attachments || []).map(file => line(file.name)),
  };
}

export class Amail {
  constructor(session, redraw, close) {
    this.session = session;
    this.owner = session.read()?.user?.sub;
    this.redraw = redraw;
    this.close = close;
    this.mode = "list";
    this.folder = "inbox";
    this.index = this.scroll = this.unread = 0;
    this.inbox = [];
    this.sent = [];
    this.notice = "";
    this.controller = new AbortController();
  }

  get rows() { return this[this.folder]; }
  get current() { return this.rows[this.index]; }
  get field() { return fields[this.tab]; }
  listStart(height) { return Math.max(0, this.index - (height - 4) + 1); }

  dispose() {
    this.controller.abort();
    this.inbox = [];
    this.sent = [];
    this.draft = null;
  }

  async request(body) {
    const token = await this.session.token();
    const account = this.session.read();
    if (!this.owner || account?.user?.sub !== this.owner || account.access_token !== token) {
      throw Error("Account changed. Reopen /amail.");
    }
    const signal = AbortSignal.any([this.controller.signal, AbortSignal.timeout(12000)]);
    let response, result;
    try {
      signal.throwIfAborted();
      response = await this.session.fetch(`${this.session.site}/api/mail`, {
        method: body ? "POST" : "GET", redirect: "error", signal,
        headers: { Authorization: `Bearer ${token}`, "Content-Type": "application/json" },
        body: body ? JSON.stringify(body) : undefined,
      });
      if (response.ok) result = await response.json();
    } catch {
      throw Error(body?.to ? uncertain : "Amail unavailable. Try again.");
    }
    if (response.status === 401) throw Error("Sign in again with /login.");
    if (response.status === 404 && body?.to) throw Error("Recipient not found.");
    if (body?.to && response.status >= 500) throw Error(uncertain);
    if (!response.ok) throw Error(`Amail failed (HTTP ${response.status}).`);
    signal.throwIfAborted();
    if (this.session.read()?.user?.sub !== this.owner) throw Error("Account changed. Reopen /amail.");
    return result;
  }

  async refresh(notice = "") {
    if (this.pending) return;
    this.pending = "Loading…";
    this.notice = notice;
    this.redraw();
    try {
      const data = await this.request();
      const inbox = data.inbox.map(row => letter(row, false));
      this.sent = data.sent.map(row => letter(row, true));
      this.inbox = inbox;
      this.unread = Number(data.unread) || 0;
      this.index = Math.min(this.index, Math.max(0, this.rows.length - 1));
    } catch (error) {
      this.notice = [notice, line(error.message)].filter(Boolean).join(" · ");
    } finally {
      this.pending = "";
      if (!this.controller.signal.aborted) this.redraw();
    }
  }

  async read() {
    const row = this.current;
    if (!row) return;
    this.mode = "read";
    this.scroll = 0;
    this.notice = "";
    this.redraw();
    // Omitting id on the server would mark the entire mailbox read.
    if (row.read || typeof row.id !== "string" || !/^[0-9a-f]{24}$/i.test(row.id)) return;
    try {
      await this.request({ action: "read", id: row.id });
      if (this.inbox.includes(row) && !row.read) {
        row.read = true;
        this.unread = Math.max(0, this.unread - 1);
      }
    } catch {
      if (this.current === row && this.mode === "read") this.notice = "Could not mark as read.";
    }
    if (!this.controller.signal.aborted) this.redraw();
  }

  compose(reply) {
    const to = reply?.address || "";
    const title = reply?.subject || "";
    const subject = title && !/^re:/i.test(title) && title.length <= 76 ? "Re: " + title : title;
    this.draft = { to, subject, text: "" };
    this.tab = to ? 2 : 0;
    this.cursor = 0;
    this.notice = "";
    this.mode = "write";
  }

  edit(text, remove = 0) {
    if (this.mode !== "write" || this.pending) return;
    const key = this.field;
    const chars = Array.from(this.draft[key]);
    const insert = Array.from(key === "text" ? plain(text) : line(text));
    chars.splice(this.cursor, remove, ...insert);
    const next = chars.join("");
    if (next.length > limits[key]) {
      this.notice = `Limit ${limits[key]}. Edit not applied.`;
      return;
    }
    this.notice = "";
    this.draft[key] = next;
    this.cursor += insert.length;
  }

  async send() {
    this.pending = "Sending…";
    this.redraw();
    try {
      const result = await this.request(this.draft);
      if (result?.status !== "mailed") throw Error(uncertain);
    } catch (error) {
      this.pending = "";
      this.mode = "write";
      this.notice = line(error.message);
      if (!this.controller.signal.aborted) this.redraw();
      return;
    }
    this.pending = "";
    this.mode = "list";
    this.draft = null;
    this.folder = "sent";
    this.index = 0;
    return this.refresh("Sent.");
  }

  key(input) {
    const enter = input === "\r" || input === "\n";
    const back = input === "\x1b" || input === "\x03";
    if (this.pending) return back ? this.close() : undefined;
    if (this.mode === "write") {
      const length = Array.from(this.draft[this.field]).length;
      if (back) {
        this.draft = null;
        this.mode = "list";
        this.notice = "";
      } else if (enter && this.field === "text") {
        const { to, subject, text } = this.draft;
        if (!to.trim() || /\s/.test(to.trim())) this.notice = "Enter one @handle, code or email.";
        else if (!text.trim()) this.notice = "Write a message first.";
        else {
          this.draft = { to: to.trim(), subject: subject.trim(), text: text.trim() };
          this.cursor = Array.from(this.draft.text).length;
          this.mode = "review";
          this.scroll = 0;
          this.notice = "";
        }
      } else if (enter || input === "\t" || input === "\x1b[Z") {
        this.tab = (this.tab + (input === "\x1b[Z" ? 2 : 1)) % 3;
        this.cursor = Array.from(this.draft[this.field]).length;
        this.notice = "";
      } else if (input === "\x1b[D") this.cursor = Math.max(0, this.cursor - 1);
      else if (input === "\x1b[C") this.cursor = Math.min(length, this.cursor + 1);
      else if (input === "\x01" || input === "\x1b[H") this.cursor = 0;
      else if (input === "\x05" || input === "\x1b[F") this.cursor = length;
      else if ((input === "\x7f" || input === "\b") && this.cursor) { this.cursor--; this.edit("", 1); }
      else if (input === "\x1b[3~") this.edit("", 1);
      else if (input >= " " && input !== "\x7f") this.edit(input);
    } else if (back) {
      if (this.mode === "list") return this.close();
      this.mode = this.mode === "review" ? "write" : "list";
      this.notice = "";
    } else if (input === "\x1b[A" || input === "\x1b[B") {
      const delta = input === "\x1b[A" ? -1 : 1;
      if (this.mode === "list") this.index = Math.max(0, Math.min(this.rows.length - 1, this.index + delta));
      else this.scroll = Math.max(0, this.scroll + delta);
    } else if (this.mode === "review") {
      if (input === "y") return this.send();
    } else if (this.mode === "read") {
      if (input === "r") this.compose(this.current);
    } else if (input === "\t") {
      this.folder = this.folder === "inbox" ? "sent" : "inbox";
      this.index = 0;
      this.notice = "";
    } else if (enter) return this.read();
    else if (input === "c") this.compose();
    else if (input === "r") return this.refresh();
    this.redraw();
  }
}
