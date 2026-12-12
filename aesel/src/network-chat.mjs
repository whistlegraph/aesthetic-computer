import { ChatMedia } from "./chat-media.mjs";
import { HandleColorBook } from "./handle-colors.mjs";

// The connected frame contains this room's history and posting limit. Later
// frames update that same 500-message window (including edits and deletions).
export const chatRooms = { clock: "Laer Klokken", system: "Aesthetic Network" };

export class NetworkChat {
  // `media` draws the pictures messages name (chat-media.mjs); null shows none.
  // `colors` knows the colours people chose for their handles; null paints the palette.
  constructor({ session, redraw, connect = url => new WebSocket(url), media = new ChatMedia({ onchange: redraw }), colors = new HandleColorBook({ onchange: redraw }) }) {
    this.session = session;
    this.redraw = redraw;
    this.connect = connect;
    this.media = media;
    this.colors = colors;
    this.room = "clock";
    this.drafts = { clock: "", system: "" };
    this.open = false;
  }

  get draft() { return this.drafts[this.room]; }

  show(room = this.room) {
    this.close();
    this.room = room;
    this.open = true;
    this.messages = [];
    this.scroll = 0;
    this.cursor = Array.from(this.draft).length;
    this.listen();
  }

  close() {
    this.open = false;
    clearTimeout(this.retry);
    clearTimeout(this.handshake);
    clearTimeout(this.receipt);
    const socket = this.socket;
    this.socket = null;
    this.pending = null;
    socket?.close();
  }

  listen() {
    this.ready = false;
    this.notice = "Connecting…";
    const offline = () => {
      clearTimeout(this.handshake);
      clearTimeout(this.receipt);
      this.ready = false;
      this.notice = this.pending ? "Delivery unconfirmed · reconnecting…" : "Offline · reconnecting…";
      this.pending = null;
      const old = this.socket;
      this.socket = null;
      old?.close();
      this.retry = setTimeout(() => this.listen(), 5000);
      this.redraw();
    };
    try {
      const socket = this.connect(`wss://chat-${this.room}.aesthetic.computer`);
      this.socket = socket;
      socket.onmessage = event => {
        if (this.socket !== socket) return;
        let frame, content;
        try {
          frame = JSON.parse(event.data);
          content = typeof frame.content === "string" ? JSON.parse(frame.content) : frame.content;
        } catch { return; }
        if (content && this.receive(frame.type, content)) this.redraw();
      };
      socket.onerror = socket.onclose = () => { if (this.socket === socket) offline(); };
      this.handshake = setTimeout(offline, 15000);
    } catch { offline(); }
    this.redraw();
  }

  receive(type, data) {
    let received;
    switch (type) {
      case "connected":
        if (!Array.isArray(data.messages)) return false;
        clearTimeout(this.handshake);
        this.messages = data.messages.slice(-500);
        this.limit = data.capabilities?.maxChars;
        this.ready = true;
        this.notice = "";
        this.scroll = 0;
        break;
      case "message":
        received = data;
        this.messages.push(data);
        if (this.messages.length > 500) this.messages.shift();
        if (this.scroll) this.scrollBy(1);
        break;
      case "message:update":
        received = this.messages[data.index];
        if (received) received.count = data.count;
        break;
      case "message:edit":
      case "message:delete": {
        const message = this.messages.find(m => m.id === data.id);
        if (message) message.text = type === "message:delete" ? "[deleted]" : data.text;
        break;
      }
      case "chat-system:mute":
        for (const m of this.messages) {
          if (m.sub === data.user || m.users?.includes(data.user)) m.text = "[removed]";
        }
        break;
      case "unauthorized":
      case "too-long":
      case "muted":
      case "error":
        this.notice = type === "unauthorized" ? "Sign in with /login to post." : data.message || "Message declined.";
        this.pending = null;
        clearTimeout(this.receipt);
        break;
      default: return false;
    }
    // A duplicate uses a count update. Other sessions on the same account
    // can speak here too, so match the text as well as the sender.
    if (received && this.pending?.sub && received.sub === this.pending.sub && received.text === this.pending.text) {
      clearTimeout(this.receipt);
      this.pending = null;
      this.drafts[this.room] = "";
      this.cursor = 0;
      this.notice = "";
      this.scroll = 0;
    }
    return true;
  }

  scrollBy(amount) {
    this.scroll = Math.max(0, Math.min(this.messages.length - 1, this.scroll + amount));
  }

  edit(text, remove = 0) {
    if (this.pending) return;
    const chars = Array.from(this.draft);
    const added = Array.from(text);
    chars.splice(this.cursor, remove, ...added);
    this.drafts[this.room] = chars.join("");
    this.cursor += added.length;
    if (this.ready) this.notice = "";
  }

  async send() {
    const text = this.draft.trim();
    if (!this.ready || !text || this.pending) return;
    if (this.limit && text.length > this.limit) {
      this.notice = `Too long · ${text.length}/${this.limit}`;
      return this.redraw();
    }
    const pending = this.pending = { text };
    this.notice = "Sending…";
    this.redraw();
    try {
      const token = await this.session.token();
      if (this.pending !== pending) return;
      const account = this.session.read();
      if (!account?.user?.sub || account.access_token !== token) throw new Error("Sign in with /login to post.");
      pending.sub = account.user.sub;
      this.receipt = setTimeout(() => {
        this.pending = null;
        this.notice = "Delivery unconfirmed · check the room before retrying.";
        this.redraw();
      }, 15000);
      this.socket.send(JSON.stringify({ type: "chat:message", content: { text, sub: pending.sub, token } }));
    } catch (error) {
      if (this.pending !== pending) return;
      clearTimeout(this.receipt);
      this.notice = error.message;
      this.pending = null;
      this.redraw();
    }
  }
}
