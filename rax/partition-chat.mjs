// 💬 partition-chat: a partition's chat (partitions.mjs), joined to one of
// AC's chat rooms. While a page stands in a partition that has one:
//
//   in   what is said in the AC room is heard in the partition, in rax's own
//        chat buffer, as it is said (and the last few lines on coming in).
//   out  what this page's own body says in the partition (rax's `say`) is
//        also said in the AC room, with where the body stood in the lattice
//        on the end of it: `hej rax 63.5,1.7,-2.2`.
//
// 🔒 Whose word it is. Each page speaks for itself: it opens its own socket
// to AC's chat server and sends its own line with its own AC sign-in, as the
// `chat` and `laklok` pieces do. So the chat server alone says who may write
// (a handle, not muted, within its length), the line is under the writer's
// own handle, and rax's server takes no part and holds no secret. A page
// with no sign-in hears the room and says nothing into it. A line is sent
// on only once rax's own room has taken it (the page's own `said` come back).
//
// 🔁 No echo. A line that ends with rax's stamp came from a partition, and
// everyone standing there heard it from rax already: it is not heard twice.
//
// This file is the join and its sums; client.mjs gives it the page's parts.

export const PARTITION_CHAT_MAX = 128; // AC's cap (shared/chat-capabilities.mjs MAX_CHARS), counted as String.length
const RETRY_MS = 5000, RECENT = 3;

// 📍 Where a body stood, on the end of its line: lattice metres, a decimal each.
const tenth = (n) => (Math.round((Number(n) || 0) * 10) / 10 || 0).toFixed(1).replace(/\.0$/, '');
export const stamp = (at) => `rax ${tenth(at?.x)},${tenth(at?.y)},${tenth(at?.z)}`;
const STAMP = /(^|\s)rax -?\d+(\.\d)?,-?\d+(\.\d)?,-?\d+(\.\d)?$/;
export const isStamped = (text) => STAMP.test(String(text ?? ''));
// A line with its stamp, within AC's cap: the words give way, never the stamp.
export function stamped(text, at, max = PARTITION_CHAT_MAX) {
  const end = stamp(at), words = String(text ?? '').replace(/\s+/g, ' ').trim();
  if (!words) return '';
  return `${words.slice(0, Math.max(0, max - end.length - 1)).trimEnd()} ${end}`;
}

// 🔤 A line in rax's letters. The room's face is ASCII (server.mjs `say`), so
// Danish is written as it is where there are no such letters (æ ae, ø oe,
// å aa), an accent is dropped, and what is left over is one `*`.
const SPELLED = { æ: 'ae', ø: 'oe', å: 'aa', Æ: 'Ae', Ø: 'Oe', Å: 'Aa', ß: 'ss', ð: 'd', Ð: 'D', þ: 'th', Þ: 'Th', '‘': "'", '’': "'", '“': '"', '”': '"', '–': '-', '—': '-', '…': '...' };
export function plain(text) {
  return String(text ?? '')
    .replace(/[æøåÆØÅßðÐþÞ‘’“”–—…]/g, (ch) => SPELLED[ch])
    .normalize('NFD').replace(/[̀-ͯ]/g, '')
    .replace(/\s+/g, ' ')
    .replace(/[^\x20-\x7e]+/g, '*')
    .trim();
}

// 📥 One of the AC room's messages as a line of rax's buffer, or null: a
// deleted one, an empty one, and one that came from a partition are not heard.
export function heardLine(message) {
  if (!message || message.deleted || typeof message.text !== 'string' || isStamped(message.text)) return null;
  const text = plain(message.text), handle = plain(String(message.from || '')).replace(/^@/, '').replace(/[^A-Za-z0-9._-]/g, '').slice(0, 20);
  if (!text || text === '[deleted]') return null;
  return message.via || !handle ? { handle: null, name: handle || 'anon', text } : { handle, name: null, text };
}

// 🪪 The account a token is for (AC's chat asks for it beside the token): read off the token if it carries it, else asked of the sign-in service.
const USERINFO = 'https://aesthetic.us.auth0.com/userinfo';
export async function subOf(token, fetch = globalThis.fetch) {
  try {
    const part = String(token).split('.');
    if (part.length === 3) { const sub = JSON.parse(atob(part[1].replace(/-/g, '+').replace(/_/g, '/'))).sub; if (typeof sub === 'string' && sub) return sub; }
  } catch {}
  try {
    const res = await fetch(USERINFO, { headers: { Authorization: `Bearer ${token}` } });
    return res.ok ? (await res.json()).sub || null : null;
  } catch { return null; }
}

// 🔌 The join. `tick(chat)` each frame with the partition's chat ({ host })
// or null; `say(text, at)` when this page's own line has been said in the
// partition. `heard(line, live)` marks fresh messages for local speech.
// Each line is given to rax's buffer ({ handle,
// name, text }); `token()` → the page's AC token or null.
export function partitionChat({ heard, receive, token = async () => null, Socket = globalThis.WebSocket, fetch = globalThis.fetch, now = () => Date.now() }) {
  let ws = null, host = null, retryAt = 0, open = false, told = false;
  const subs = new Map();
  const note = (text) => heard({ handle: null, name: 'partition-chat', text });
  const drop = () => { const old = ws; ws = null; open = false; if (old) { old.onclose = old.onmessage = old.onerror = old.onopen = null; try { old.close(); } catch {} } };
  function connect() {
    const socket = (ws = new Socket(`wss://${host}`));
    socket.onopen = () => { if (ws === socket) open = true; };
    socket.onclose = socket.onerror = () => { if (ws === socket) { drop(); retryAt = now() + RETRY_MS; } };
    socket.onmessage = (e) => {
      if (ws !== socket) return;
      let packet; try { packet = JSON.parse(e.data); } catch { return; }
      if (!packet || typeof packet.type !== 'string') return;
      let content = packet.content; if (typeof content === 'string') { try { content = JSON.parse(content); } catch {} }
      // A read-only display handles edits and deletes as well as new lines.
      if (receive) return receive(packet.type, content);
      if (packet.type === 'connected') for (const line of (content?.messages || []).map(heardLine).filter(Boolean).slice(-RECENT)) heard(line);
      else if (packet.type === 'message') { const line = heardLine(content); if (line) heard(line, true); }
      else if (['unauthorized', 'muted', 'too-long'].includes(packet.type)) note(packet.type === 'muted' ? 'your line was not sent on: muted there' : packet.type === 'too-long' ? 'your line was too long to send on' : 'your line was not sent on: sign in with a handle');
    };
  }
  return {
    get open() { return open; },
    get host() { return host; },
    tick(chat) {
      const want = chat?.host || null;
      if (want !== host) { drop(); host = want; retryAt = 0; told = false; }
      if (host && !ws && Socket && now() >= retryAt) connect();
    },
    // → 'sent' | 'no-join' | 'no-sign-in' | 'empty'
    async say(text, at) {
      const line = stamped(text, at), socket = ws;
      if (!line) return 'empty';
      if (!socket || !open) return 'no-join';
      const t = await token();
      if (!subs.has(t) && t) subs.set(t, await subOf(t, fetch));
      const sub = t && subs.get(t);
      if (!t || !sub) { if (!told) { told = true; note('said here only: sign in to be heard in the chat too'); } return 'no-sign-in'; }
      if (ws !== socket || !open) return 'no-join';
      socket.send(JSON.stringify({ type: 'chat:message', content: { text: line, token: t, sub } }));
      return 'sent';
    },
    close: () => { drop(); host = null; },
  };
}
