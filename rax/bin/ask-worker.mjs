#!/usr/bin/env node
// A headless Aesel listener. No inbound port. Only the automatic deployment protocol
// can run this worker, even when talking to an older Rax server.
import { appendFileSync, mkdirSync } from 'node:fs';
import { homedir } from 'node:os';
import { join } from 'node:path';
import { hostname } from 'node:os';
import { setTimeout as delay } from 'node:timers/promises';
import { freshSession } from '../../shared/ac-token.mjs';
import { RAX_AGENT_URL } from '../../aesel/src/rax-link.mjs';
import { describeChange } from '../ask-settings.mjs';
import { askDetail } from '../ask-code.mjs';

const valid = s => typeof s === 'string' && /^[a-f0-9]{40}$/.test(s);
const jobID = s => typeof s === 'string' && /^[a-f0-9]{16}$/.test(s);

// Reuse work across a transient network loss. On process restart the
// adapter can recover the exact commit from its private Git ref.
export function askWorker({ machine = hostname().split('.')[0], token, adapter, model, codexAccount, code = false,
  connect = () => new WebSocket(RAX_AGENT_URL), log = () => {}, busyWait = 60000 }) {
  let socket, current, pulse, stopped = false, busy = false;
  const quit = new AbortController();
  let pending = Promise.resolve();
  const own = ws => ws === socket && ws.readyState === 1 && !stopped;
  const send = (ws, m) => { if (own(ws)) ws.send(JSON.stringify(m)); };
  async function run(ws,m) {
    if (!own(ws) || !jobID(m.id)) return;
    const id = m.id;
    const report = (phase, data) => {
      log(id.slice(0,6),phase);
      send(ws,{ type:'lane:report', id, phase, ...data });
    };
    if (m.type === 'lane:settled') {
      if (current?.id === id) current = null;
      return;
    }
    let reason = 'prepare', rev = m.rev;
    try {
      if (m.type === 'lane:job') {
        if (!['working','testing','deploying'].includes(m.phase)) return;
        if (m.phase !== 'working' && (!valid(m.rev) || !valid(m.base))) return;
        if (current?.id !== id) current = {id};
        if (m.phase === 'working') {
          if (typeof m.task !== 'string' || !/^[ -~]{1,140}$/.test(m.task)) return;
          const candidate = current.candidate = await adapter.prepare(id,m.task,code && m.code === true ?
            {code:true,reference:m.reference} : undefined);
          rev = candidate.rev;
          if (!valid(rev) || !valid(candidate.base) || candidate.base === rev ||
              !describeChange(candidate.change,candidate.files)) throw Error();
          if (!own(ws)) return;
          report('testing',{rev,base:candidate.base,files:candidate.files,change:candidate.change});
        } else {
          current.candidate = {rev,base:m.base};
        }
        if (m.phase !== 'deploying') {
          reason = 'tests';
          const checks = await adapter.test(id,current.candidate);
          if (!Number.isSafeInteger(checks) || checks < 1 || checks >= 100000) throw Error();
          current.tested = true;
          return report('tested',{rev,checks});
        }
      } else if (m.type === 'lane:deploy') {
        if (current?.id !== id || !current.tested || current.candidate.rev !== rev ||
            current.candidate.base !== m.base) return;
        current.tested = false;
        log(id.slice(0,6),'deploying',rev.slice(0,10));
        reason = 'release';
        await adapter.deploy(id,current.candidate);
      } else return;
      reason = 'verify';
      if (await adapter.verify(id,current.candidate) !== rev) throw Error();
      report('live',{rev});
    } catch (error) {
      if (['model','stale','scope','interrupted','login'].includes(error?.reason)) reason = error.reason;
      if (!own(ws)) return; // the new listener owns the checkpoint
      const detail = askDetail(reason,error?.detail);
      log(id.slice(0,6),reason,...(detail ? [detail] : []));
      report('failed',{reason,rev,...(detail && {detail})});
    }
  }

  async function listen() {
    const codex = codexAccount ? await codexAccount().catch(() => false) : undefined;
    if (stopped) return false;
    return new Promise(resolve => {
      const ws = socket = connect();
      let listening = false, alive = true, retry = true, login;
      pulse = setInterval(() => {
        if (!alive || !listening) { ws.close(); return; }
        alive = false;
        send(ws,{type:'lane:ping'});
      },20000);
      ws.onclose = () => {
        clearInterval(pulse);
        login?.abort();
        if (socket === ws) socket = null;
        resolve(!stopped && retry);
      };
      ws.onerror = () => ws.close();
      ws.onmessage = async ({data}) => {
        if (!own(ws)) return;
        let m;
        try { m = JSON.parse(data); } catch { return; }
        if (m?.type === 'lane:welcome' && !listening) {
          try {
            send(ws,{type:'lane:missions',autoDeploy:1,machine,model,codex,...(code && {code}),token:await token()});
          }
          catch { retry = false; ws.close(); }
        } else if (m?.type === 'lane:listening') {
          if (m.autoDeploy !== 1) { retry = false; ws.close(); return; }
          listening = true;
          log('listening',machine);
        } else if (m?.type === 'lane:pong') alive = true;
        else if (listening && m?.type === 'lane:login' && codexAccount && jobID(m.id)) {
          // Only respond on the requesting socket. Never log the device code.
          login?.abort();
          const attempt = login = new AbortController();
          const signal = AbortSignal.any([attempt.signal,AbortSignal.timeout(15*60000)]);
          const show = code => { if (!signal.aborted) send(ws,{type:'lane:login',id:m.id,code}); };
          const ready = await codexAccount({show,signal}).catch(() => false);
          if (login !== attempt) return;
          login = null;
          send(ws,{type:'lane:login',id:m.id,ready});
        }
        else if (m?.type === 'lane:ended') {
          // Another listener holds the slot: the keeper's Aesel terminal, or
          // our own last socket, which Rax drops only after its idle timeout.
          // Wait and try again. Any other end, such as aesel stop, is final.
          busy = m.reason === 'Another session is listening';
          retry = busy || m.reason === 'idle';
          if (m.reason !== 'idle') log('ended',m.reason);
          ws.close();
        } else if (listening && ['lane:job','lane:deploy','lane:settled'].includes(m?.type)) {
          pending = pending.then(() => run(ws,m)).catch(() => ws.close());
        }
      };
    });
  }
  return {
    async start() {
      while (!stopped && await listen()) {
        const wait = busy ? busyWait : 3000;
        busy = false;
        await delay(wait,undefined,{signal:quit.signal}).catch(() => {});
      }
      await pending;
    },
    close() { stopped = true; quit.abort(); socket?.close(); },
  };
}

if (import.meta.main) {
  if (process.argv.length !== 3 || process.argv[2] !== '--live') {
    console.error('Run ask-worker.mjs --live from a dedicated Rax worker checkout. See rax/README.md.');
    process.exitCode = 2;
  } else {
    const { candidateAdapter, aeselProposer } = await import('./ask-candidate.mjs');
    const token = async () => {
      const session = await freshSession();
      if (session?.user?.handle?.replace(/^@/,'').toLowerCase() !== 'jeffrey') throw Error('Keeper login required');
      return session.access_token;
    };
    const backend = process.env.RAX_ASK_BACKEND || 'ac';
    const model = process.env.RAX_ASK_MODEL || (backend === 'codex' ? 'gpt-6.3-astra' : undefined);
    const code = process.env.RAX_ASK_CODE === '1';
    if (code && backend !== 'codex') throw Error('Rax coding needs Codex');
    const coder = code ? (await import('../../aesel/src/libaesel.mjs')).raxCoder({
      model,turn:(await import('./ask-codex.mjs')).codexTurn,progress:console.log,
      // Why the reviewer said no, for the operator alone. It is model text, so
      // it stays in this host's private file and never reaches Rax or the journal.
      declined({task,reason,files}) {
        try {
          const dir = join(homedir(),'.local/share/rax-asks');
          mkdirSync(dir,{recursive:true});
          appendFileSync(join(dir,'reviews.jsonl'),JSON.stringify({at:new Date().toISOString(),task,files,reason})+'\n',{mode:0o600});
        } catch { console.error('Could not keep the review'); }
      },
    }) : undefined;
    const adapter = await candidateAdapter({live:true,coder,propose:model ? aeselProposer({backend,model,token}) : undefined});
    const codexAccount = backend === 'codex' ? (await import('./ask-codex.mjs')).codexAccount : undefined;
    const worker = askWorker({adapter,model,codexAccount,code,log:console.log,token});
    process.once('SIGINT',worker.close);
    process.once('SIGTERM',worker.close);
    await worker.start();
  }
}
