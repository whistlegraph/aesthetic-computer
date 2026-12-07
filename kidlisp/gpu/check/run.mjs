// node run.mjs : opens the check as a new tab on Chrome :9333 (not brought to front), waits for window.result, closes its own tab
const t = await (await fetch('http://127.0.0.1:9333/json/new?' + encodeURIComponent('http://127.0.0.1:8795/index.html'), { method: 'PUT' })).json();
const ws = new WebSocket(t.webSocketDebuggerUrl); await new Promise(d => ws.onopen = d);
let seq = 0; const waits = new Map();
ws.onmessage = e => { const m = JSON.parse(e.data); if (m.id) waits.get(m.id)?.(m.result || m.error); };
const cdp = (method, params = {}) => new Promise(d => { const id = ++seq; waits.set(id, d); ws.send(JSON.stringify({ id, method, params })); });
let out = null;
for (let i = 0; i < 40 && !out; i++) { await new Promise(d => setTimeout(d, 500)); out = (await cdp('Runtime.evaluate', { expression: 'window.result ? JSON.stringify(window.result) : ""', returnByValue: true })).result?.value || null; }
await fetch('http://127.0.0.1:9333/json/close/' + t.id);
const r = out ? JSON.parse(out) : { ok: false, error: 'no result in 20 s' };
const { wgsl, ...rest } = r; console.log(JSON.stringify(rest, null, 1)); if (!r.ok) console.log(wgsl);
process.exit(0);
